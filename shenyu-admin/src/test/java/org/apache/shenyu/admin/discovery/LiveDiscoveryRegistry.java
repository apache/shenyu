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

package org.apache.shenyu.admin.discovery;

import com.alibaba.nacos.api.naming.NamingFactory;
import com.alibaba.nacos.api.naming.NamingService;
import com.alibaba.nacos.api.naming.pojo.Instance;
import io.etcd.jetcd.ByteSequence;
import io.etcd.jetcd.Client;
import io.etcd.jetcd.options.GetOption;
import org.apache.curator.framework.CuratorFramework;
import org.apache.curator.framework.CuratorFrameworkFactory;
import org.apache.curator.retry.ExponentialBackoffRetry;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.registry.api.entity.InstanceEntity;
import org.apache.shenyu.registry.api.path.InstancePathConstants;
import org.apache.zookeeper.CreateMode;

import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.TimeUnit;

import static java.nio.charset.StandardCharsets.UTF_8;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Writes test data through native clients without using the Admin registry repository.
 */
record LiveDiscoveryRegistry(String address, String props, PortOperation add, PortOperation remove,
                             PortReader read, AutoCloseable client) implements AutoCloseable {

    private static final String HOST = "127.0.0.1";

    private static final String NACOS_PORT = System.getProperty("shenyu.discovery.nacos-port", "8848");

    private static final String ZOOKEEPER_PORT = System.getProperty("shenyu.discovery.zookeeper-port", "2181");

    private static final String ETCD_PORT = System.getProperty("shenyu.discovery.etcd-port", "2379");

    static LiveDiscoveryRegistry open(final String provider, final String service) throws Exception {
        return switch (provider) {
            case "nacos" -> nacos(service);
            case "zookeeper" -> zookeeper(service);
            case "etcd" -> etcd(service);
            default -> throw new IllegalArgumentException(provider);
        };
    }

    private static LiveDiscoveryRegistry nacos(final String service) throws Exception {
        String address = HOST + ":" + NACOS_PORT;
        String group = "SHENYU_9575_GROUP";
        // The Nacos client holds one ephemeral instance per service, so a second registration
        // on the same client replaces the first one. Every instance therefore gets its own
        // client, and the readers use a client of their own, because a client that
        // registered an instance reports it healthy even when the registry does not.
        Map<Integer, NamingService> clients = new ConcurrentHashMap<>();
        var reader = NamingFactory.createNamingService(address);
        return new LiveDiscoveryRegistry(address, "{\"groupName\":\"" + group + "\"}",
                port -> {
                    NamingService client = NamingFactory.createNamingService(address);
                    clients.put(port, client);
                    client.registerInstance(service, group, instance(service, port));
                },
                port -> {
                    NamingService client = clients.remove(port);
                    if (Objects.nonNull(client)) {
                        client.deregisterInstance(service, group, instance(service, port));
                        client.shutDown();
                    }
                },
                () -> reader.getAllInstances(service, group, false).stream().map(Instance::getPort).sorted().toList(),
                () -> {
                    try {
                        for (Instance instance : reader.getAllInstances(service, group, false)) {
                            reader.deregisterInstance(service, group, instance);
                        }
                    } finally {
                        reader.shutDown();
                        for (NamingService client : clients.values()) {
                            client.shutDown();
                        }
                        clients.clear();
                    }
                });
    }

    private static Instance instance(final String service, final int port) {
        Instance instance = new Instance();
        instance.setIp(HOST);
        instance.setPort(port);
        instance.setServiceName(service);
        // The instance is ephemeral, so the client heartbeats it and the registry marks it
        // healthy. A persistent instance is not heartbeaten, so the registry reports it as
        // unhealthy to every client but the one that registered it, and the Admin, which
        // reads the registry with its own client, would never see it.
        instance.setEphemeral(true);
        return instance;
    }

    private static LiveDiscoveryRegistry zookeeper(final String service) throws Exception {
        String address = HOST + ":" + ZOOKEEPER_PORT;
        CuratorFramework curator = CuratorFrameworkFactory.newClient(address, new ExponentialBackoffRetry(200, 3));
        curator.start();
        try {
            assertTrue(curator.blockUntilConnected(10, TimeUnit.SECONDS), "ZooKeeper must connect");
        } catch (Exception | AssertionError ex) {
            curator.close();
            throw ex;
        }
        String parent = InstancePathConstants.buildInstanceParentPath(service);
        return new LiveDiscoveryRegistry(address, "{}",
                port -> curator.create().creatingParentsIfNeeded().withMode(CreateMode.EPHEMERAL)
                        .forPath(instancePath(service, port), instanceJson(service, port).getBytes(UTF_8)),
                port -> curator.delete().forPath(instancePath(service, port)),
                () -> curator.getChildren().forPath(parent).stream().map(LiveDiscoveryRegistry::port).sorted().toList(),
                curator);
    }

    private static LiveDiscoveryRegistry etcd(final String service) {
        String address = "http://" + HOST + ":" + ETCD_PORT;
        Client etcd = Client.builder().endpoints(address).build();
        var kv = etcd.getKVClient();
        var prefix = bytes(InstancePathConstants.buildInstanceParentPath(service) + "/");
        return new LiveDiscoveryRegistry(address, "{}",
                port -> kv.put(bytes(instancePath(service, port)), bytes(instanceJson(service, port))).get(5, TimeUnit.SECONDS),
                port -> kv.delete(bytes(instancePath(service, port))).get(5, TimeUnit.SECONDS),
                () -> kv.get(prefix, GetOption.newBuilder().isPrefix(true).build()).get(5, TimeUnit.SECONDS).getKvs().stream()
                        .map(entry -> port(entry.getKey().toString(UTF_8))).sorted().toList(),
                () -> {
                    try {
                        for (var entry : kv.get(prefix, GetOption.newBuilder().isPrefix(true).build()).get(5, TimeUnit.SECONDS).getKvs()) {
                            kv.delete(entry.getKey()).get(5, TimeUnit.SECONDS);
                        }
                    } finally {
                        etcd.close();
                    }
                });
    }

    private static String instancePath(final String service, final int port) {
        return InstancePathConstants.buildRealNode(InstancePathConstants.buildInstanceParentPath(service), HOST + ":" + port);
    }

    private static String instanceJson(final String service, final int port) {
        return GsonUtils.getInstance().toJson(new InstanceEntity(service, HOST, port));
    }

    private static int port(final String key) {
        return Integer.parseInt(key.substring(key.lastIndexOf(':') + 1));
    }

    private static ByteSequence bytes(final String value) {
        return ByteSequence.from(value, UTF_8);
    }

    @Override
    public void close() throws Exception {
        client.close();
    }

    @FunctionalInterface
    interface PortOperation {

        void run(int port) throws Exception;
    }

    @FunctionalInterface
    interface PortReader {

        List<Integer> get() throws Exception;
    }
}
