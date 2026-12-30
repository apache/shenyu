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

package org.apache.shenyu.registry.eureka;

import com.google.gson.JsonObject;
import com.netflix.appinfo.ApplicationInfoManager;
import com.netflix.appinfo.DataCenterInfo;
import com.netflix.appinfo.EurekaInstanceConfig;
import com.netflix.appinfo.InstanceInfo;
import com.netflix.appinfo.LeaseInfo;
import com.netflix.appinfo.MyDataCenterInstanceConfig;
import com.netflix.appinfo.RefreshableInstanceConfig;
import com.netflix.appinfo.UniqueIdentifier;
import com.netflix.appinfo.providers.Archaius1VipAddressResolver;
import com.netflix.appinfo.providers.EurekaConfigBasedInstanceInfoProvider;
import com.netflix.discovery.DefaultEurekaClientConfig;
import com.netflix.discovery.DiscoveryClient;
import com.netflix.discovery.EurekaClient;
import com.netflix.discovery.shared.transport.jersey3.Jersey3TransportClientFactories;
import org.apache.commons.lang.StringUtils;
import org.apache.shenyu.common.concurrent.ShenyuThreadFactory;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.registry.api.ShenyuInstanceRegisterRepository;
import org.apache.shenyu.registry.api.config.RegisterConfig;
import org.apache.shenyu.registry.api.entity.InstanceEntity;
import org.apache.shenyu.registry.api.event.ChangedEventListener;
import org.apache.shenyu.spi.Join;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.net.URI;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentMap;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.ScheduledFuture;
import java.util.concurrent.ScheduledThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.stream.Collectors;

@Join(isSingleton = false)
public class EurekaInstanceRegisterRepository implements ShenyuInstanceRegisterRepository {

    private static final Logger LOGGER = LoggerFactory.getLogger(EurekaInstanceRegisterRepository.class);

    private static final Set<String> HTTP_SCHEMES = Set.of("", "http", "https");

    private static final Set<String> WEB_SOCKET_SCHEMES = Set.of("ws", "wss");

    private static final Set<String> PLAIN_SCHEMES = Set.of("http", "ws");

    private EurekaClient eurekaClient;

    private EurekaClient registerDiscoveryClient;

    private DefaultEurekaClientConfig eurekaClientConfig;

    private EurekaInstanceConfig eurekaInstanceConfig;

    private final ScheduledExecutorService executorService = new ScheduledThreadPoolExecutor(10, ShenyuThreadFactory.create("scheduled-eureka-watcher", true));

    private final ConcurrentMap<String, ScheduledFuture<?>> listenerThreadsMap = new ConcurrentHashMap<>();

    private final ConcurrentMap<String, List<InstanceInfo>> instanceListMap = new ConcurrentHashMap<>();

    @Override
    public void init(final RegisterConfig config) {
        eurekaInstanceConfig = new MyDataCenterInstanceConfig();
        eurekaClientConfig = new DefaultEurekaClientConfig() {
            @Override
            public List<String> getEurekaServerServiceUrls(final String zone) {
                return Arrays.asList(config.getServerLists().split(","));
            }

            @Override
            public boolean shouldFetchRegistry() {
                return false;
            }
        };

        DefaultEurekaClientConfig eurekaClientNotRegisterEurekaConfig = new DefaultEurekaClientConfig() {
            @Override
            public List<String> getEurekaServerServiceUrls(final String zone) {
                return Arrays.asList(config.getServerLists().split(","));
            }

            @Override
            public boolean shouldRegisterWithEureka() {
                return false;
            }
        };
        LOGGER.info("eureka registry init...");
        eurekaClient = new DiscoveryClient(new ApplicationInfoManager(eurekaInstanceConfig,
                new EurekaConfigBasedInstanceInfoProvider(eurekaInstanceConfig).get()), eurekaClientNotRegisterEurekaConfig,
                new Jersey3TransportClientFactories());
    }

    @Override
    public void persistInstance(final InstanceEntity instance) {

        InstanceInfo.Builder instanceInfoBuilder = instanceInfoBuilder();
        InstanceInfo instanceInfo = instanceInfoBuilder
                .setAppName(instance.getAppName())
                .setIPAddr(instance.getHost())
                .setHostName(instance.getHost())
                .setPort(instance.getPort())
                .setLastDirtyTimestamp(System.currentTimeMillis())
                .setStatus(InstanceInfo.InstanceStatus.UP)
                .build();
        LeaseInfo.Builder leaseInfoBuilder = LeaseInfo.Builder.newBuilder()
                .setRenewalIntervalInSecs(eurekaInstanceConfig.getLeaseRenewalIntervalInSeconds())
                .setDurationInSecs(eurekaInstanceConfig.getLeaseExpirationDurationInSeconds());
        instanceInfo.setLeaseInfo(leaseInfoBuilder.build());
        ApplicationInfoManager applicationInfoManager = new ApplicationInfoManager(eurekaInstanceConfig, instanceInfo);
        registerDiscoveryClient = new DiscoveryClient(applicationInfoManager, eurekaClientConfig, new Jersey3TransportClientFactories());
        LOGGER.info("eureka registry persistInstance success: {}", instanceInfo);
    }

    @Override
    public List<InstanceEntity> selectInstances(final String selectKey) {
        return getInstances(selectKey);
    }

    @Override
    public boolean serviceExists(final String key) {
        try {
            List<InstanceInfo> instances = eurekaClient.getInstancesByVipAddressAndAppName(null, key, true);
            return !instances.isEmpty();
        } catch (Exception e) {
            throw new ShenyuException(e);
        }
    }

    @Override
    public void watchInstances(final String key, final ChangedEventListener listener) {
        try {
            List<InstanceInfo> initialInstances = eurekaClient.getInstancesByVipAddressAndAppName(null, key, true);
            instanceListMap.put(key, initialInstances);
            for (InstanceInfo instance : initialInstances) {
                listener.onEvent(key, buildUpstreamJsonFromInstance(instance), ChangedEventListener.Event.ADDED);
            }
            ScheduledFuture<?> scheduledFuture = executorService.scheduleAtFixedRate(() -> {
                try {
                    List<InstanceInfo> previousInstances = instanceListMap.get(key);
                    List<InstanceInfo> currentInstances = eurekaClient.getInstancesByVipAddressAndAppName(null, key, true);
                    compareInstances(new HashSet<>(previousInstances), new HashSet<>(currentInstances), listener);
                    instanceListMap.put(key, currentInstances);
                } catch (Exception e) {
                    // an exception escaping a fixed-rate task suppresses all later executions,
                    // so a single polling failure must only be logged to keep the watch alive
                    LOGGER.error("eureka registry eurekaDiscoveryService watch key: {} error", key, e);
                }
            }, 0, 1, TimeUnit.SECONDS);
            listenerThreadsMap.put(key, scheduledFuture);
            LOGGER.info("eureka registry subscribed to eureka updates for key: {}", key);
        } catch (Exception e) {
            LOGGER.error("eureka registry error watching key: {}", key, e);
            throw new ShenyuException(e);
        }
    }

    @Override
    public void unWatchInstances(final String key) {
        try {
            ScheduledFuture<?> scheduledFuture = listenerThreadsMap.get(key);
            if (Objects.nonNull(scheduledFuture)) {
                scheduledFuture.cancel(true);
                listenerThreadsMap.remove(key);
                LOGGER.info("eureka registry unwatch key {} successfully", key);
            }
        } catch (Exception e) {
            LOGGER.error("eureka registry error removing eureka watch task for key {} {}", key, e.getMessage(), e);
            throw new ShenyuException(e);
        }
    }

    private void compareInstances(final Set<InstanceInfo> previousInstances, final Set<InstanceInfo> currentInstances, final ChangedEventListener listener) {
        Map<String, InstanceInfo> previousById = new HashMap<>();
        previousInstances.forEach(instance -> previousById.putIfAbsent(instance.getId(), instance));
        Set<String> previousAddresses = previousInstances.stream().map(this::addressOf).collect(Collectors.toSet());
        Set<String> currentAddresses = currentInstances.stream().map(this::addressOf).collect(Collectors.toSet());
        List<InstanceInfo> removed = new ArrayList<>();
        for (InstanceInfo current : currentInstances) {
            InstanceInfo previous = previousById.remove(current.getId());
            if (Objects.isNull(previous)) {
                listener.onEvent(current.getAppName(), buildUpstreamJsonFromInstance(current), upsertEvent(previousAddresses, current));
            } else if (!addressOf(previous).equals(addressOf(current))) {
                listener.onEvent(current.getAppName(), buildUpstreamJsonFromInstance(current), upsertEvent(previousAddresses, current));
                removed.add(previous);
            } else if (!buildUpstreamJsonFromInstance(current).equals(buildUpstreamJsonFromInstance(previous))) {
                listener.onEvent(current.getAppName(), buildUpstreamJsonFromInstance(current), ChangedEventListener.Event.UPDATED);
            }
        }
        removed.addAll(previousById.values());
        for (InstanceInfo previous : removed) {
            if (currentAddresses.contains(addressOf(previous))) {
                // The address is still served by a current instance; deleting by url would drop it.
                continue;
            }
            previous.setStatus(InstanceInfo.InstanceStatus.DOWN);
            listener.onEvent(previous.getAppName(), buildUpstreamJsonFromInstance(previous), ChangedEventListener.Event.DELETED);
        }
    }

    private ChangedEventListener.Event upsertEvent(final Set<String> previousAddresses, final InstanceInfo current) {
        return previousAddresses.contains(addressOf(current))
                ? ChangedEventListener.Event.UPDATED
                : ChangedEventListener.Event.ADDED;
    }

    private String addressOf(final InstanceInfo instance) {
        return instance.getIPAddr() + ":" + portOf(instance);
    }

    /**
     * Decides which port of an instance is used. The port number, the protocol and the URI all follow from it.
     * It is the enabled port. If both are enabled, it is the secure one, unless the metadata names a plain protocol.
     */
    private boolean isSecure(final InstanceInfo instance) {
        return instance.isPortEnabled(InstanceInfo.PortType.SECURE)
                && !(instance.isPortEnabled(InstanceInfo.PortType.UNSECURE) && PLAIN_SCHEMES.contains(metadataScheme(instance)));
    }

    private int portOf(final InstanceInfo instance) {
        boolean secure = isSecure(instance);
        int port = secure ? instance.getSecurePort() : instance.getPort();
        if (port > 0) {
            return port;
        }
        return secure ? 443 : 80;
    }

    /**
     * The metadata chooses between HTTP and WebSocket, but it cannot name the protocol of a disabled port.
     * Any other protocol is passed on as it is.
     */
    private String protocolOf(final InstanceInfo instance) {
        String scheme = metadataScheme(instance);
        if (HTTP_SCHEMES.contains(scheme)) {
            return isSecure(instance) ? "https://" : "http://";
        }
        if (WEB_SOCKET_SCHEMES.contains(scheme)) {
            return isSecure(instance) ? "wss://" : "ws://";
        }
        return instance.getMetadata().get("protocol");
    }

    /**
     * The scheme of the protocol in the metadata, which may be written with or without "://", or an empty string.
     */
    private String metadataScheme(final InstanceInfo instance) {
        String protocol = Objects.toString(instance.getMetadata().get("protocol"), "").trim().toLowerCase(Locale.ROOT);
        return protocol.endsWith("://") ? protocol.substring(0, protocol.length() - 3) : protocol;
    }

    private String buildUpstreamJsonFromInstance(final InstanceInfo instanceInfo) {
        JsonObject upstreamJson = new JsonObject();
        upstreamJson.addProperty("url", addressOf(instanceInfo));
        upstreamJson.addProperty("weight", instanceInfo.getMetadata().get("weight"));
        upstreamJson.addProperty("protocol", protocolOf(instanceInfo));
        upstreamJson.addProperty("props", instanceInfo.getMetadata().get("props"));
        if (instanceInfo.getStatus() == InstanceInfo.InstanceStatus.UP) {
            upstreamJson.addProperty("status", 0);
        } else if (instanceInfo.getStatus() == InstanceInfo.InstanceStatus.DOWN) {
            upstreamJson.addProperty("status", 1);
        }
        return GsonUtils.getInstance().toJson(upstreamJson);
    }

    private List<InstanceEntity> getInstances(final String selectKey) {
        List<InstanceInfo> instances = eurekaClient.getInstancesByVipAddressAndAppName(null, selectKey, true);
        return instances.stream()
                .map(i -> InstanceEntity.builder()
                        .appName(i.getAppName()).host(i.getIPAddr()).port(portOf(i)).uri(getURI(i))
                        .build()
                ).collect(Collectors.toList());
    }

    private URI getURI(final InstanceInfo instance) {
        return URI.create((isSecure(instance) ? "https://" : "http://") + addressOf(instance));
    }

    @Override
    public void close() {
        try {
            for (ScheduledFuture<?> scheduledFuture : listenerThreadsMap.values()) {
                scheduledFuture.cancel(true);
            }
            listenerThreadsMap.clear();
            executorService.shutdownNow();
            instanceListMap.clear();
            if (Objects.nonNull(eurekaClient)) {
                eurekaClient.getApplicationInfoManager().setInstanceStatus(InstanceInfo.InstanceStatus.DOWN);
                eurekaClient.shutdown();
            }
            if (Objects.nonNull(registerDiscoveryClient)) {
                registerDiscoveryClient.getApplicationInfoManager().setInstanceStatus(InstanceInfo.InstanceStatus.DOWN);
                registerDiscoveryClient.shutdown();
            }
            LOGGER.info("eureka registry shutting down...");
        } catch (Exception e) {
            LOGGER.error("eureka registry shutting down error", e);
            throw new ShenyuException(e);
        }
    }

    /**
     * Gets the instance information from the config instance and returns it after setting the appropriate status.
     * ref: com.netflix.appinfo.providers.EurekaConfigBasedInstanceInfoProvider#get
     *
     * @return InstanceInfo instance to be registered with eureka server
     */
    public InstanceInfo.Builder instanceInfoBuilder() {
        // Builder the instance information to be registered with eureka server
        final InstanceInfo.Builder builder = InstanceInfo.Builder.newBuilder(new Archaius1VipAddressResolver());

        // set the appropriate id for the InstanceInfo, falling back to datacenter Id if applicable, else hostname
        String instanceId = eurekaInstanceConfig.getInstanceId();
        if (StringUtils.isEmpty(instanceId)) {
            DataCenterInfo dataCenterInfo = eurekaInstanceConfig.getDataCenterInfo();
            if (dataCenterInfo instanceof UniqueIdentifier) {
                instanceId = ((UniqueIdentifier) dataCenterInfo).getId();
            } else {
                instanceId = eurekaInstanceConfig.getHostName(false);
            }
        }

        String defaultAddress;
        if (eurekaInstanceConfig instanceof RefreshableInstanceConfig) {
            // Refresh AWS data center info, and return up to date address
            defaultAddress = ((RefreshableInstanceConfig) eurekaInstanceConfig).resolveDefaultAddress(false);
        } else {
            defaultAddress = eurekaInstanceConfig.getHostName(false);
        }

        // fail safe
        if (StringUtils.isEmpty(defaultAddress)) {
            defaultAddress = eurekaInstanceConfig.getIpAddress();
        }

        builder.setNamespace(eurekaInstanceConfig.getNamespace())
                .setInstanceId(instanceId)
                .setAppName(eurekaInstanceConfig.getAppname())
                .setAppGroupName(eurekaInstanceConfig.getAppGroupName())
                .setDataCenterInfo(eurekaInstanceConfig.getDataCenterInfo())
                .setIPAddr(eurekaInstanceConfig.getIpAddress())
                .setHostName(defaultAddress)
                .setPort(eurekaInstanceConfig.getNonSecurePort())
                .enablePort(InstanceInfo.PortType.UNSECURE, eurekaInstanceConfig.isNonSecurePortEnabled())
                .setSecurePort(eurekaInstanceConfig.getSecurePort())
                .enablePort(InstanceInfo.PortType.SECURE, eurekaInstanceConfig.getSecurePortEnabled())
                .setVIPAddress(eurekaInstanceConfig.getVirtualHostName())
                .setSecureVIPAddress(eurekaInstanceConfig.getSecureVirtualHostName())
                .setHomePageUrl(eurekaInstanceConfig.getHomePageUrlPath(), eurekaInstanceConfig.getHomePageUrl())
                .setStatusPageUrl(eurekaInstanceConfig.getStatusPageUrlPath(), eurekaInstanceConfig.getStatusPageUrl())
                .setASGName(eurekaInstanceConfig.getASGName())
                .setHealthCheckUrls(eurekaInstanceConfig.getHealthCheckUrlPath(),
                        eurekaInstanceConfig.getHealthCheckUrl(), eurekaInstanceConfig.getSecureHealthCheckUrl());

        // Start off with the STARTING state to avoid traffic
        if (!eurekaInstanceConfig.isInstanceEnabledOnit()) {
            InstanceInfo.InstanceStatus initialStatus = InstanceInfo.InstanceStatus.STARTING;
            LOGGER.info("Setting initial instance status as: {}", initialStatus);
            builder.setStatus(initialStatus);
        } else {
            LOGGER.info("Setting initial instance status as: {}. This may be too early for the instance to advertise "
                            + "itself as available. You would instead want to control this via a healthcheck handler.",
                    InstanceInfo.InstanceStatus.UP);
        }

        // Add any user-specific metadata information
        for (Map.Entry<String, String> mapEntry : eurekaInstanceConfig.getMetadataMap().entrySet()) {
            String key = mapEntry.getKey();
            String value = mapEntry.getValue();
            // only add the metadata if the value is present
            if (StringUtils.isNotEmpty(value)) {
                builder.add(key, value);
            }
        }
        return builder;
    }
}
