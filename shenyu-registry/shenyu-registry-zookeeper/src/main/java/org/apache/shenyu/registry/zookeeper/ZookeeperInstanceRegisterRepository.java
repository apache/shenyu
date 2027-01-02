/*
 * Licensed to the Apache Software Foundation (ASF) under one or more
 * contributor license agreements.  See the NOTICE file distributed with
 * this work for additional information regarding copyright ownership.
 * The ASF licenses this file to You under the Apache License, Version 2.0
 * (the "License"); you may not use this file except in compliance with
 * the License.  You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.apache.shenyu.registry.zookeeper;

import com.google.common.collect.ArrayListMultimap;
import com.google.common.collect.Multimap;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import org.apache.commons.lang3.StringUtils;
import org.apache.curator.framework.api.CuratorWatcher;
import org.apache.curator.framework.recipes.cache.ChildData;
import org.apache.curator.framework.recipes.cache.CuratorCache;
import org.apache.curator.framework.recipes.cache.CuratorCacheListener;
import org.apache.curator.framework.state.ConnectionState;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.infra.zookeeper.client.ZookeeperClient;
import org.apache.shenyu.infra.zookeeper.config.ZookeeperConfig;
import org.apache.shenyu.registry.api.ShenyuInstanceRegisterRepository;
import org.apache.shenyu.registry.api.config.RegisterConfig;
import org.apache.shenyu.registry.api.entity.InstanceEntity;
import org.apache.shenyu.registry.api.event.ChangedEventListener;
import org.apache.shenyu.registry.api.path.InstancePathConstants;
import org.apache.shenyu.spi.Join;
import org.apache.zookeeper.CreateMode;
import org.apache.zookeeper.KeeperException;
import org.apache.zookeeper.WatchedEvent;
import org.apache.zookeeper.data.Stat;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Properties;
import java.util.concurrent.ConcurrentHashMap;

/**
 * The type Zookeeper instance register repository.
 */
@Join(isSingleton = false)
public class ZookeeperInstanceRegisterRepository implements ShenyuInstanceRegisterRepository {

    private static final Logger LOGGER = LoggerFactory.getLogger(ZookeeperInstanceRegisterRepository.class);

    private ZookeeperClient client;

    private final Map<String, String> nodeDataMap = new ConcurrentHashMap<>();

    private final Multimap<String, CuratorCache> cacheMap = ArrayListMultimap.create();

    private final Map<String, List<InstanceEntity>> watcherInstanceRegisterMap = new ConcurrentHashMap<>();

    private boolean failOnIncompleteRead;

    @Override
    public void init(final RegisterConfig config) {
        Properties props = config.getProps();
        this.failOnIncompleteRead = Boolean.parseBoolean(props.getProperty(RegisterConfig.FAIL_ON_INCOMPLETE_READ));
        int sessionTimeout = Integer.parseInt(props.getProperty("sessionTimeout", "3000"));
        int connectionTimeout = Integer.parseInt(props.getProperty("connectionTimeout", "3000"));

        int baseSleepTime = Integer.parseInt(props.getProperty("baseSleepTime", "1000"));
        int maxRetries = Integer.parseInt(props.getProperty("maxRetries", "3"));
        int maxSleepTime = Integer.parseInt(props.getProperty("maxSleepTime", String.valueOf(Integer.MAX_VALUE)));
        ZookeeperConfig zkConfig = ZookeeperConfig.builder()
                .url(config.getServerLists())
                .baseSleepTimeMilliseconds(baseSleepTime)
                .maxRetries(maxRetries)
                .maxSleepTimeMilliseconds(maxSleepTime)
                .sessionTimeoutMilliseconds(sessionTimeout)
                .connectionTimeoutMilliseconds(connectionTimeout)
                .build();

        String digest = props.getProperty("digest");
        if (StringUtils.isNotEmpty(digest)) {
            zkConfig.setDigest(digest);
        }
        this.client = ZookeeperClient.builder().config(zkConfig).build();
        this.client.getClient().getConnectionStateListenable().addListener((c, newState) -> {
            if (newState == ConnectionState.RECONNECTED) {
                nodeDataMap.forEach((k, v) -> {
                    deleteNodeOfOldSession(k);
                    if (!client.isExist(k)) {
                        client.createOrUpdate(k, v, CreateMode.EPHEMERAL);
                        LOGGER.info("zookeeper registry client register instance success: {}", v);
                    }
                });
            }
        });

        LOGGER.info("zookeeper registry init...");
        client.start();
    }

    @Override
    public void persistInstance(final InstanceEntity instance) {
        String uriNodeName = buildInstanceNodeName(instance);
        String instancePath = InstancePathConstants.buildInstanceParentPath(instance.getAppName());
        if (!client.isExist(instancePath)) {
            client.createOrUpdate(instancePath, "", CreateMode.PERSISTENT);
        }
        String realNode = InstancePathConstants.buildRealNode(instancePath, uriNodeName);
        String nodeData = GsonUtils.getInstance().toJson(instance);
        nodeDataMap.put(realNode, nodeData);
        deleteNodeOfOldSession(realNode);
        client.createOrUpdate(realNode, nodeData, CreateMode.EPHEMERAL);
        LOGGER.info("zookeeper registry persistInstance success: {}", nodeData);
    }

    /**
     * ZooKeeper deletes an ephemeral node together with the session that created it. A node that is left from an old session
     * has to be created again, otherwise the instance disappears when that session expires.
     *
     * @param node the path of the instance node
     */
    private void deleteNodeOfOldSession(final String node) {
        if (!client.isExist(node)) {
            return;
        }
        try {
            final Stat stat = client.getClient().checkExists().forPath(node);
            if (Objects.nonNull(stat) && stat.getEphemeralOwner() != client.getClient().getZookeeperClient().getZooKeeper().getSessionId()) {
                client.delete(node);
            }
        } catch (Exception e) {
            throw new ShenyuException(e);
        }
    }

    @Override
    public List<InstanceEntity> selectInstances(final String selectKey) {
        try {
            final String watchKey = buildInstancePath(selectKey);
            final List<InstanceEntity> cachedInstances = watcherInstanceRegisterMap.get(selectKey);
            if (Objects.nonNull(cachedInstances)) {
                return cachedInstances;
            }

            List<String> childrenPathList = client.subscribeChildrenChanges(watchKey, new CuratorWatcher() {
                @Override
                public void process(final WatchedEvent event) {
                    try {
                        String path = Objects.isNull(event.getPath()) ? watchKey : event.getPath();
                        List<String> childrenList = StringUtils.isNotBlank(path) ? client.subscribeChildrenChanges(path, this)
                                : Collections.emptyList();
                        final SnapshotResult snapshot = buildSnapshot(watchKey, childrenList);
                        if (snapshot.complete) {
                            watcherInstanceRegisterMap.put(selectKey, snapshot.instances);
                        } else {
                            // Clear stale cache so the next lookup retries instead of pinning a partial list.
                            watcherInstanceRegisterMap.remove(selectKey);
                        }
                    } catch (Exception e) {
                        watcherInstanceRegisterMap.remove(selectKey);
                        LOGGER.error("zookeeper registry client subscribeChildrenChanges watch interrupt error:", e);
                    }
                }
            });

            final SnapshotResult snapshot = buildSnapshot(watchKey, childrenPathList);
            if (snapshot.complete) {
                watcherInstanceRegisterMap.put(selectKey, snapshot.instances);
            } else if (failOnIncompleteRead) {
                throw new ShenyuException("not every instance node could be read");
            }
            return snapshot.instances;
        } catch (Exception e) {
            // a missing path means that no instance is registered
            if (failOnIncompleteRead && !isNoNodeException(e)) {
                throw new ShenyuException("zookeeper registry failed to select instances of " + selectKey, e);
            }
            LOGGER.error("zookeeper registry client selectInstances error:", e);
            return Collections.emptyList();
        }
    }

    @Override
    public boolean serviceExists(final String key) {
        try {
            return client.isExist(buildInstancePath(key));
        } catch (Exception e) {
            throw new ShenyuException(e);
        }
    }

    @Override
    public void watchInstances(final String key, final ChangedEventListener listener) {
        try {
            CuratorCache treeCache = client.addCache(buildInstancePath(key), (type, oldData, data) -> {
                // Curator delivers NODE_DELETED with a null new ChildData and the deleted node in oldData
                ChildData changedNode = CuratorCacheListener.Type.NODE_DELETED == type ? oldData : data;
                if (!Objects.nonNull(changedNode) || !Objects.nonNull(changedNode.getData())) {
                    return;
                }
                String currentPath = changedNode.getPath();
                String currentData = new String(changedNode.getData(), StandardCharsets.UTF_8);
                LOGGER.info("zookeeper registry watch find resultData ={}", currentData);
                Stat stat = changedNode.getStat();
                boolean isEphemeral = Objects.nonNull(stat) && stat.getEphemeralOwner() > 0;
                if (!isEphemeral) {
                    LOGGER.info("zookeeper registry watch Ignore non-ephemeral node changes path {}", currentPath);
                    return;
                }
                if (currentPath.startsWith(InstancePathConstants.buildInstanceParentPath() + "/")) {
                    JsonObject instanceData = GsonUtils.getInstance().fromJson(currentData, JsonObject.class);
                    JsonElement host = instanceData.get("host");
                    String address = Objects.nonNull(host) && !host.isJsonNull() ? host.getAsString() : instanceData.get("address").getAsString();
                    instanceData.addProperty("url", address + Constants.COLONS + instanceData.get("port").getAsInt());
                    currentData = GsonUtils.getInstance().toJson(instanceData);
                }
                switch (type) {
                    case NODE_CREATED:
                        listener.onEvent(currentPath, currentData, ChangedEventListener.Event.ADDED);
                        break;
                    case NODE_CHANGED:
                        listener.onEvent(currentPath, currentData, ChangedEventListener.Event.UPDATED);
                        break;
                    case NODE_DELETED:
                        listener.onEvent(currentPath, currentData, ChangedEventListener.Event.DELETED);
                        break;
                    default:
                        listener.onEvent(currentPath, currentData, ChangedEventListener.Event.IGNORED);
                        break;
                }
            });
            cacheMap.put(key, treeCache);
            LOGGER.info("zookeeper registry subscribed to eureka updates for key: {}", key);
        } catch (Exception e) {
            LOGGER.error("zookeeper registry error watching key: {}", key, e);
            throw new ShenyuException(e);
        }
    }

    @Override
    public void unWatchInstances(final String key) {
        if (cacheMap.containsKey(key)) {
            cacheMap.get(key).forEach(CuratorCache::close);
            cacheMap.removeAll(key);
        }
    }

    private SnapshotResult buildSnapshot(final String watchKey, final List<String> childrenList) {
        if (Objects.isNull(childrenList) || childrenList.isEmpty()) {
            return new SnapshotResult(Collections.emptyList(), true);
        }
        final List<InstanceEntity> instances = new ArrayList<>(childrenList.size());
        boolean complete = true;
        for (String childPath : childrenList) {
            final String nodePath = InstancePathConstants.buildRealNode(watchKey, childPath);
            final String instanceRegisterJsonStr;
            try {
                instanceRegisterJsonStr = client.get(nodePath);
            } catch (Exception e) {
                if (isNoNodeException(e)) {
                    LOGGER.warn("zookeeper registry skipped vanished instance node {}", nodePath, e);
                } else {
                    complete = false;
                    LOGGER.warn("zookeeper registry failed to read instance node {}", nodePath, e);
                }
                continue;
            }
            final InstanceEntity instanceEntity = buildInstanceEntity(nodePath, instanceRegisterJsonStr);
            if (Objects.nonNull(instanceEntity)) {
                instances.add(instanceEntity);
            }
        }
        return new SnapshotResult(instances, complete);
    }

    private boolean isNoNodeException(final Throwable throwable) {
        Throwable current = throwable;
        while (Objects.nonNull(current)) {
            if (current instanceof KeeperException.NoNodeException) {
                return true;
            }
            current = current.getCause();
        }
        return false;
    }

    private InstanceEntity buildInstanceEntity(final String nodePath, final String instanceRegisterJsonStr) {
        if (StringUtils.isBlank(instanceRegisterJsonStr)) {
            LOGGER.warn("zookeeper registry ignored empty instance node {}", nodePath);
            return null;
        }
        final InstanceEntity instanceEntity = parseInstanceEntity(nodePath, instanceRegisterJsonStr);
        if (Objects.isNull(instanceEntity)) {
            return null;
        }
        URI uri = getURI(instanceRegisterJsonStr, instanceEntity.getPort(), instanceEntity.getHost());
        if (Objects.isNull(uri) && StringUtils.isBlank(instanceEntity.getHost())) {
            uri = resolveFallbackUri(instanceRegisterJsonStr);
        }
        if (Objects.isNull(uri)) {
            LOGGER.warn("zookeeper registry ignored incomplete or invalid instance node {}", nodePath);
            return null;
        }
        instanceEntity.setUri(uri);
        return instanceEntity;
    }

    private InstanceEntity parseInstanceEntity(final String nodePath, final String json) {
        try {
            final InstanceEntity entity = GsonUtils.getInstance().fromJson(json, InstanceEntity.class);
            if (Objects.isNull(entity)) {
                LOGGER.warn("zookeeper registry ignored null instance payload for node {}", nodePath);
            }
            return entity;
        } catch (Exception e) {
            LOGGER.warn("zookeeper registry ignored malformed instance payload for node {}", nodePath, e);
            return null;
        }
    }

    private URI resolveFallbackUri(final String json) {
        final JsonObject hashMap = GsonUtils.getInstance().fromJson(json, JsonObject.class);
        if (Objects.isNull(hashMap)) {
            return null;
        }
        final JsonElement addressElement = hashMap.get("address");
        final JsonElement portElement = hashMap.get("port");
        if (Objects.isNull(addressElement) || !addressElement.isJsonPrimitive()) {
            return null;
        }
        if (Objects.isNull(portElement) || !portElement.isJsonPrimitive()) {
            return null;
        }
        try {
            return getURI(json, portElement.getAsInt(), addressElement.getAsString());
        } catch (NumberFormatException e) {
            LOGGER.warn("zookeeper registry ignored non-numeric legacy port: {}", portElement, e);
            return null;
        }
    }

    private URI getURI(final String instanceRegisterJsonStr, final Integer port, final String host) {
        if (Objects.isNull(port) || StringUtils.isBlank(host)) {
            return null;
        }
        String scheme = (instanceRegisterJsonStr.contains("https") || instanceRegisterJsonStr.contains("HTTPS")) ? "https" : "http";
        String uri = String.format("%s://%s:%s", scheme, host, port);
        try {
            return URI.create(uri);
        } catch (IllegalArgumentException e) {
            LOGGER.warn("zookeeper registry ignored invalid instance uri: {}", uri, e);
            return null;
        }
    }

    @Override
    public void close() {
        try {
            watcherInstanceRegisterMap.clear();
            //close treeCache
            cacheMap.values().forEach(CuratorCache::close);
            this.client.close();
            this.client = null;
            LOGGER.info("zookeeper registry shutting down...");
        } catch (Exception e) {
            LOGGER.error("zookeeper registry shutting down error", e);
            throw new ShenyuException(e);
        }
    }

    private String buildInstancePath(final String key) {
        return key.startsWith("/") ? key : InstancePathConstants.buildInstanceParentPath(key);
    }

    private String buildInstanceNodeName(final InstanceEntity instance) {
        String host = instance.getHost();
        int port = instance.getPort();
        return String.join(Constants.COLONS, host, Integer.toString(port));
    }

    /**
     * Snapshot result distinguishing complete snapshots (including vanished NoNode entries)
     * from incomplete snapshots caused by transient read errors.
     */
    private static final class SnapshotResult {

        private final List<InstanceEntity> instances;

        private final boolean complete;

        private SnapshotResult(final List<InstanceEntity> instances, final boolean complete) {
            this.instances = instances;
            this.complete = complete;
        }
    }
}
