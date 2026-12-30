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
import java.util.concurrent.TimeUnit;

import static java.nio.charset.StandardCharsets.UTF_8;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Writes test data through native clients without using the Admin registry repository.
 */
record LiveDiscoveryRegistry(String address, String props, PortOperation add, PortOperation remove,
                             PortReader read, AutoCloseable client) implements AutoCloseable {

    private static final String HOST = "127.0.0.1";

    static LiveDiscoveryRegistry open(final String provider, final String service) throws Exception {
        return switch (provider) {
            case "nacos" -> nacos(service);
            case "zookeeper" -> zookeeper(service);
            case "etcd" -> etcd(service);
            default -> throw new IllegalArgumentException(provider);
        };
    }

    private static LiveDiscoveryRegistry nacos(final String service) throws Exception {
        String address = HOST + ":18848";
        String group = "SHENYU_9575_GROUP";
        var naming = NamingFactory.createNamingService(address);
        return new LiveDiscoveryRegistry(address, "{\"groupName\":\"" + group + "\"}",
                port -> naming.registerInstance(service, group, instance(service, port)),
                port -> naming.deregisterInstance(service, group, instance(service, port)),
                () -> naming.getAllInstances(service, group, false).stream().map(Instance::getPort).sorted().toList(),
                () -> {
                    try {
                        for (Instance instance : naming.getAllInstances(service, group, false)) {
                            naming.deregisterInstance(service, group, instance);
                        }
                    } finally {
                        naming.shutDown();
                    }
                });
    }

    private static Instance instance(final String service, final int port) {
        Instance instance = new Instance();
        instance.setIp(HOST);
        instance.setPort(port);
        instance.setServiceName(service);
        instance.setEphemeral(false);
        return instance;
    }

    private static LiveDiscoveryRegistry zookeeper(final String service) throws Exception {
        String address = HOST + ":12181";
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
        String address = "http://" + HOST + ":12379";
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
