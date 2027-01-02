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

import org.apache.curator.framework.CuratorFramework;
import org.apache.curator.framework.CuratorFrameworkFactory;
import org.apache.curator.framework.api.CuratorWatcher;
import org.apache.curator.framework.recipes.cache.ChildData;
import org.apache.curator.framework.recipes.cache.CuratorCacheListener;
import org.apache.curator.framework.listen.Listenable;
import org.apache.curator.framework.state.ConnectionState;
import org.apache.curator.framework.state.ConnectionStateListener;
import org.apache.curator.retry.ExponentialBackoffRetry;
import org.apache.curator.test.TestingServer;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.registry.api.event.ChangedEventListener;
import org.apache.shenyu.infra.zookeeper.client.ZookeeperClient;
import org.apache.shenyu.registry.api.config.RegisterConfig;
import org.apache.shenyu.registry.api.entity.InstanceEntity;
import org.apache.shenyu.registry.api.path.InstancePathConstants;
import org.apache.zookeeper.CreateMode;
import org.apache.zookeeper.KeeperException;
import org.apache.zookeeper.WatchedEvent;
import org.apache.zookeeper.data.Stat;
import org.junit.jupiter.api.Test;
import org.mockito.MockedConstruction;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Properties;
import java.util.concurrent.BlockingQueue;
import java.util.concurrent.LinkedBlockingQueue;
import java.util.concurrent.TimeUnit;
import java.util.function.Consumer;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockConstruction;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

public final class ZookeeperInstanceRegisterRepositoryTest {

    @Test
    public void testSelectAndWatchNativeInstances() throws Exception {
        try (TestingServer server = new TestingServer();
                CuratorFramework writer = CuratorFrameworkFactory.newClient(server.getConnectString(), new ExponentialBackoffRetry(100, 3))) {
            writer.start();
            assertTrue(writer.blockUntilConnected(5, TimeUnit.SECONDS));
            InstanceEntity instance = new InstanceEntity("native-test", "127.0.0.1", 9195);
            instance.setWeight(50);
            String parent = InstancePathConstants.buildInstanceParentPath(instance.getAppName());
            String path = parent + "/127.0.0.1:9195";
            String json = GsonUtils.getInstance().toJson(instance);
            writer.create().creatingParentsIfNeeded().withMode(CreateMode.EPHEMERAL).forPath(path, json.getBytes(StandardCharsets.UTF_8));
            ZookeeperInstanceRegisterRepository repository = new ZookeeperInstanceRegisterRepository();
            try {
                repository.init(new RegisterConfig("zookeeper", server.getConnectString(), new Properties()));
                List<InstanceEntity> instances = repository.selectInstances(parent);
                assertEquals(1, instances.size());
                assertEquals("http://127.0.0.1:9195", instances.get(0).getUri().toString());
                BlockingQueue<Map.Entry<ChangedEventListener.Event, String>> events = new LinkedBlockingQueue<>();
                repository.watchInstances(parent, (key, value, event) -> events.add(Map.entry(event, value)));
                assertInstanceEvent(events, ChangedEventListener.Event.ADDED, 50);
                instance.setWeight(80);
                writer.setData().forPath(path, GsonUtils.getInstance().toJson(instance).getBytes(StandardCharsets.UTF_8));
                assertInstanceEvent(events, ChangedEventListener.Event.UPDATED, 80);
                writer.delete().forPath(path);
                assertInstanceEvent(events, ChangedEventListener.Event.DELETED, 80);
            } finally {
                repository.close();
            }
        }
    }

    @Test
    public void testInstanceNodeBelongsToTheCurrentSession() throws Exception {
        try (TestingServer server = new TestingServer();
                CuratorFramework oldSession = CuratorFrameworkFactory.newClient(server.getConnectString(), new ExponentialBackoffRetry(100, 3))) {
            oldSession.start();
            InstanceEntity instance = new InstanceEntity("session-test", "127.0.0.1", 9195);
            String path = InstancePathConstants.buildInstanceParentPath(instance.getAppName()) + "/127.0.0.1:9195";
            oldSession.create().creatingParentsIfNeeded().withMode(CreateMode.EPHEMERAL).forPath(path);
            ZookeeperInstanceRegisterRepository repository = new ZookeeperInstanceRegisterRepository();
            try {
                repository.init(new RegisterConfig("zookeeper", server.getConnectString(), new Properties()));
                repository.persistInstance(instance);
                long session = oldSession.getZookeeperClient().getZooKeeper().getSessionId();
                assertNotEquals(session, oldSession.checkExists().forPath(path).getEphemeralOwner());

                // the node is again one of the other session when this client reconnects
                oldSession.delete().forPath(path);
                oldSession.create().withMode(CreateMode.EPHEMERAL).forPath(path);
                server.restart();

                assertTrue(oldSession.blockUntilConnected(10, TimeUnit.SECONDS));
                for (int i = 0; i < 100 && isOwnedBy(oldSession, path, session); i++) {
                    TimeUnit.MILLISECONDS.sleep(100);
                }
                assertFalse(isOwnedBy(oldSession, path, session));
                oldSession.close();
                assertEquals(1, repository.selectInstances(InstancePathConstants.buildInstanceParentPath(instance.getAppName())).size());
            } finally {
                repository.close();
            }
        }
    }

    private boolean isOwnedBy(final CuratorFramework client, final String path, final long session) throws Exception {
        Stat stat = client.checkExists().forPath(path);
        return Objects.isNull(stat) || stat.getEphemeralOwner() == session;
    }

    private void assertInstanceEvent(final BlockingQueue<Map.Entry<ChangedEventListener.Event, String>> events,
                                     final ChangedEventListener.Event expected, final int weight) throws InterruptedException {
        Map.Entry<ChangedEventListener.Event, String> event = events.poll(5, TimeUnit.SECONDS);
        assertNotNull(event);
        assertEquals(expected, event.getKey());
        DiscoveryUpstreamData upstream = GsonUtils.getInstance().fromJson(event.getValue(), DiscoveryUpstreamData.class);
        assertEquals("127.0.0.1:9195", upstream.getUrl());
        assertEquals(weight, upstream.getWeight());
    }

    @Test
    public void testZookeeperInstanceRegisterRepository() {
        final Listenable listenable = mock(Listenable.class);
        try (MockedConstruction<ZookeeperClient> construction = mockConstruction(ZookeeperClient.class, (mock, context) -> {
            final CuratorFramework curatorFramework = mock(CuratorFramework.class);
            when(mock.getClient()).thenReturn(curatorFramework);
            when(curatorFramework.getConnectionStateListenable()).thenReturn(listenable);
        })) {
            final ZookeeperInstanceRegisterRepository repository = new ZookeeperInstanceRegisterRepository();
            RegisterConfig config = new RegisterConfig();
            repository.init(config);
            final Properties configProps = config.getProps();
            configProps.setProperty("digest", "digest");
            List<ConnectionStateListener> connectionStateListeners = new ArrayList<>();
            doAnswer(invocationOnMock -> {
                connectionStateListeners.add(invocationOnMock.getArgument(0));
                return null;
            }).when(listenable).addListener(any());
            repository.init(config);
            repository.persistInstance(mock(InstanceEntity.class));
            connectionStateListeners.forEach(connectionStateListener -> connectionStateListener.stateChanged(null, ConnectionState.RECONNECTED));
            repository.close();
        }
    }

    @Test
    public void testSelectInstancesAndWatcher() throws Exception {
        InstanceEntity data = InstanceEntity.builder()
                .appName("shenyu-test")
                .host("shenyu-host")
                .port(9195)
                .build();
        final Listenable listenable = mock(Listenable.class);
        final CuratorWatcher[] watcherArr = new CuratorWatcher[1];
        final boolean[] hasInstance = {true};

        try (MockedConstruction<ZookeeperClient> construction = mockConstruction(ZookeeperClient.class, (mock, context) -> {
            final CuratorFramework curatorFramework = mock(CuratorFramework.class);
            when(mock.getClient()).thenReturn(curatorFramework);
            when(mock.subscribeChildrenChanges(anyString(), any(CuratorWatcher.class))).thenAnswer(invocation -> {
                Object[] args = invocation.getArguments();
                watcherArr[0] = (CuratorWatcher) args[1];
                return hasInstance[0] ? Collections.singletonList("shenyu-test") : Collections.emptyList();
            });
            when(mock.get(anyString())).thenReturn(GsonUtils.getInstance().toJson(data));
            when(curatorFramework.getConnectionStateListenable()).thenReturn(listenable);
        })) {
            final ZookeeperInstanceRegisterRepository repository = new ZookeeperInstanceRegisterRepository();
            RegisterConfig config = new RegisterConfig();
            repository.init(config);
            final Properties configProps = config.getProps();
            configProps.setProperty("digest", "digest");
            repository.init(config);
            String selectKey = data.getAppName();
            assertEquals(1, repository.selectInstances(selectKey).size());
            WatchedEvent mockEvent = mock(WatchedEvent.class);
            when(mockEvent.getPath()).thenReturn(null);
            hasInstance[0] = false;
            watcherArr[0].process(mockEvent);
            assertTrue(repository.selectInstances(selectKey).isEmpty());
            hasInstance[0] = true;
            watcherArr[0].process(mockEvent);
            assertEquals(1, repository.selectInstances(selectKey).size());
            repository.close();
        }
    }

    @Test
    public void testWatchInstancesEmitsDeletedEventForEphemeralNode() {
        final Listenable listenable = mock(Listenable.class);
        try (MockedConstruction<ZookeeperClient> construction = mockConstruction(ZookeeperClient.class, (mock, context) -> {
            final CuratorFramework curatorFramework = mock(CuratorFramework.class);
            when(mock.getClient()).thenReturn(curatorFramework);
            when(curatorFramework.getConnectionStateListenable()).thenReturn(listenable);
        })) {
            final ZookeeperInstanceRegisterRepository repository = new ZookeeperInstanceRegisterRepository();
            RegisterConfig config = new RegisterConfig();
            repository.init(config);
            ZookeeperClient client = construction.constructed().get(0);
            org.mockito.ArgumentCaptor<CuratorCacheListener> captor = org.mockito.ArgumentCaptor.forClass(CuratorCacheListener.class);
            ChangedEventListener changedEventListener = mock(ChangedEventListener.class);
            repository.watchInstances("/shenyu/register/instance", changedEventListener);
            org.mockito.Mockito.verify(client).addCache(org.mockito.ArgumentMatchers.eq("/shenyu/register/instance"), captor.capture());
            org.apache.zookeeper.data.Stat stat = new org.apache.zookeeper.data.Stat();
            stat.setEphemeralOwner(1L);
            String path = InstancePathConstants.buildInstanceParentPath("app") + "/host:9195";
            String instanceData = "{\"appName\":\"app\",\"host\":\"host\",\"port\":9195,\"status\":0,\"weight\":50}";
            ChildData deletedNode = new ChildData(path, stat, instanceData.getBytes(java.nio.charset.StandardCharsets.UTF_8));
            // Curator delivers NODE_DELETED with a null new ChildData and the node in oldData
            captor.getValue().event(CuratorCacheListener.Type.NODE_DELETED, deletedNode, null);
            org.mockito.ArgumentCaptor<String> value = org.mockito.ArgumentCaptor.forClass(String.class);
            org.mockito.Mockito.verify(changedEventListener).onEvent(org.mockito.ArgumentMatchers.eq(path), value.capture(), org.mockito.ArgumentMatchers.eq(ChangedEventListener.Event.DELETED));
            org.apache.shenyu.common.dto.DiscoveryUpstreamData upstream = GsonUtils.getInstance().fromJson(value.getValue(), org.apache.shenyu.common.dto.DiscoveryUpstreamData.class);
            assertEquals("host:9195", upstream.getUrl());
            assertEquals(50, upstream.getWeight());
            assertEquals(0, upstream.getStatus());
        }
    }

    @Test
    public void testSelectInstancesSkipsNullBlankAndMissingChildren() {
        InstanceEntity healthyOne = InstanceEntity.builder()
                .appName("app")
                .host("10.0.0.1")
                .port(8080)
                .build();
        InstanceEntity healthyTwo = InstanceEntity.builder()
                .appName("app")
                .host("10.0.0.2")
                .port(8081)
                .build();
        final Listenable listenable = mock(Listenable.class);
        try (MockedConstruction<ZookeeperClient> construction = mockConstruction(ZookeeperClient.class, (mock, context) -> {
            final CuratorFramework curatorFramework = mock(CuratorFramework.class);
            when(mock.getClient()).thenReturn(curatorFramework);
            when(curatorFramework.getConnectionStateListenable()).thenReturn(listenable);
            when(mock.subscribeChildrenChanges(anyString(), any(CuratorWatcher.class)))
                    .thenReturn(Arrays.asList("healthy-1", "null-node", "blank-node", "json-null-node", "malformed-node", "vanished-node", "healthy-2"));
            String parent = InstancePathConstants.buildInstanceParentPath("app");
            when(mock.get(parent + "/healthy-1")).thenReturn(GsonUtils.getInstance().toJson(healthyOne));
            when(mock.get(parent + "/null-node")).thenReturn(null);
            when(mock.get(parent + "/blank-node")).thenReturn("   ");
            when(mock.get(parent + "/json-null-node")).thenReturn("null");
            when(mock.get(parent + "/malformed-node")).thenReturn("{bad");
            when(mock.get(parent + "/vanished-node")).thenThrow(new ShenyuException(new KeeperException.NoNodeException()));
            when(mock.get(parent + "/healthy-2")).thenReturn(GsonUtils.getInstance().toJson(healthyTwo));
        })) {
            final ZookeeperInstanceRegisterRepository repository = new ZookeeperInstanceRegisterRepository();
            repository.init(new RegisterConfig());
            List<InstanceEntity> instances = repository.selectInstances("app");
            assertEquals(2, instances.size());
            assertEquals("http://10.0.0.1:8080", instances.get(0).getUri().toString());
            assertEquals("http://10.0.0.2:8081", instances.get(1).getUri().toString());
            List<InstanceEntity> cachedInstances = repository.selectInstances("app");
            assertEquals(2, cachedInstances.size());
            verify(construction.constructed().get(0), times(1)).subscribeChildrenChanges(anyString(), any(CuratorWatcher.class));
            repository.close();
        }
    }

    @Test
    public void testSelectInstancesSkipsIncompleteJsonAndPreservesLegacyAddressFallback() {
        InstanceEntity healthy = InstanceEntity.builder()
                .appName("app")
                .host("10.0.0.1")
                .port(8080)
                .build();
        final Listenable listenable = mock(Listenable.class);
        try (MockedConstruction<ZookeeperClient> construction = mockConstruction(ZookeeperClient.class, (mock, context) -> {
            final CuratorFramework curatorFramework = mock(CuratorFramework.class);
            when(mock.getClient()).thenReturn(curatorFramework);
            when(curatorFramework.getConnectionStateListenable()).thenReturn(listenable);
            when(mock.subscribeChildrenChanges(anyString(), any(CuratorWatcher.class)))
                    .thenReturn(Arrays.asList("incomplete", "legacy", "healthy"));
            String parent = InstancePathConstants.buildInstanceParentPath("app");
            when(mock.get(parent + "/incomplete")).thenReturn("{}");
            when(mock.get(parent + "/legacy")).thenReturn("{\"address\":\"10.0.0.3\",\"port\":9090}");
            when(mock.get(parent + "/healthy")).thenReturn(GsonUtils.getInstance().toJson(healthy));
        })) {
            final ZookeeperInstanceRegisterRepository repository = new ZookeeperInstanceRegisterRepository();
            repository.init(new RegisterConfig());
            List<InstanceEntity> instances = repository.selectInstances("app");
            assertEquals(2, instances.size());
            assertEquals("http://10.0.0.3:9090", instances.get(0).getUri().toString());
            assertEquals("http://10.0.0.1:8080", instances.get(1).getUri().toString());
            repository.close();
        }
    }

    @Test
    public void testSelectInstancesSkipsInvalidHostAndLegacyAddress() {
        InstanceEntity healthy = InstanceEntity.builder()
                .appName("app")
                .host("10.0.0.1")
                .port(8080)
                .build();
        final Listenable listenable = mock(Listenable.class);
        try (MockedConstruction<ZookeeperClient> construction = mockConstruction(ZookeeperClient.class, (mock, context) -> {
            final CuratorFramework curatorFramework = mock(CuratorFramework.class);
            when(mock.getClient()).thenReturn(curatorFramework);
            when(curatorFramework.getConnectionStateListenable()).thenReturn(listenable);
            when(mock.subscribeChildrenChanges(anyString(), any(CuratorWatcher.class)))
                    .thenReturn(Arrays.asList("bad-host", "bad-legacy", "healthy", "healthy-legacy"));
            String parent = InstancePathConstants.buildInstanceParentPath("app");
            when(mock.get(parent + "/bad-host")).thenReturn("{\"appName\":\"app\",\"host\":\"bad host\",\"port\":8080}");
            when(mock.get(parent + "/bad-legacy")).thenReturn("{\"address\":\"bad host\",\"port\":9090}");
            when(mock.get(parent + "/healthy")).thenReturn(GsonUtils.getInstance().toJson(healthy));
            when(mock.get(parent + "/healthy-legacy")).thenReturn("{\"address\":\"10.0.0.2\",\"port\":9091}");
        })) {
            final ZookeeperInstanceRegisterRepository repository = new ZookeeperInstanceRegisterRepository();
            repository.init(new RegisterConfig());
            List<InstanceEntity> instances = repository.selectInstances("app");
            assertEquals(2, instances.size());
            assertEquals("http://10.0.0.1:8080", instances.get(0).getUri().toString());
            assertEquals("http://10.0.0.2:9091", instances.get(1).getUri().toString());
            repository.close();
        }
    }

    @Test
    public void testSelectInstancesReportsAFailedReadOnlyWhenConfigured() {
        final KeeperException failure = new KeeperException.ConnectionLossException();
        assertThrows(ShenyuException.class, () -> selectInstancesFailingWith(failure, failOnIncompleteRead()));
        assertTrue(selectInstancesFailingWith(failure, new RegisterConfig()).isEmpty());
    }

    @Test
    public void testSelectInstancesOfMissingPathIsEmpty() {
        final KeeperException failure = new KeeperException.NoNodeException();
        assertTrue(selectInstancesFailingWith(failure, failOnIncompleteRead()).isEmpty());
        assertTrue(selectInstancesFailingWith(failure, new RegisterConfig()).isEmpty());
    }

    private List<InstanceEntity> selectInstancesFailingWith(final KeeperException failure, final RegisterConfig config) {
        return createRepository(config, client -> when(client.subscribeChildrenChanges(anyString(), any(CuratorWatcher.class)))
                .thenThrow(new ShenyuException(failure))).selectInstances("app");
    }

    @Test
    public void testSelectInstancesReportsAnIncompleteReadOnlyWhenConfigured() {
        final ZookeeperInstanceRegisterRepository lenient = createRepository(new RegisterConfig(), this::failFirstReadOfOneInstance);
        assertEquals(1, lenient.selectInstances("app").size());
        assertEquals(2, lenient.selectInstances("app").size());

        final ZookeeperInstanceRegisterRepository strict = createRepository(failOnIncompleteRead(), this::failFirstReadOfOneInstance);
        assertThrows(ShenyuException.class, () -> strict.selectInstances("app"));
        assertEquals(2, strict.selectInstances("app").size());
    }

    private void failFirstReadOfOneInstance(final ZookeeperClient client) {
        final String healthy = GsonUtils.getInstance().toJson(InstanceEntity.builder().appName("app").host("10.0.0.1").port(8080).build());
        final String recovered = GsonUtils.getInstance().toJson(InstanceEntity.builder().appName("app").host("10.0.0.2").port(8081).build());
        final String parent = InstancePathConstants.buildInstanceParentPath("app");
        when(client.subscribeChildrenChanges(anyString(), any(CuratorWatcher.class))).thenReturn(Arrays.asList("healthy", "transient"));
        when(client.get(parent + "/healthy")).thenReturn(healthy);
        when(client.get(parent + "/transient")).thenThrow(new ShenyuException(new KeeperException.OperationTimeoutException())).thenReturn(recovered);
    }

    private RegisterConfig failOnIncompleteRead() {
        final RegisterConfig config = new RegisterConfig();
        config.getProps().setProperty(RegisterConfig.FAIL_ON_INCOMPLETE_READ, "true");
        return config;
    }

    private ZookeeperInstanceRegisterRepository createRepository(final RegisterConfig config, final Consumer<ZookeeperClient> behavior) {
        final Listenable listenable = mock(Listenable.class);
        try (MockedConstruction<ZookeeperClient> construction = mockConstruction(ZookeeperClient.class, (mock, context) -> {
            final CuratorFramework curatorFramework = mock(CuratorFramework.class);
            when(mock.getClient()).thenReturn(curatorFramework);
            when(curatorFramework.getConnectionStateListenable()).thenReturn(listenable);
            behavior.accept(mock);
        })) {
            final ZookeeperInstanceRegisterRepository repository = new ZookeeperInstanceRegisterRepository();
            repository.init(config);
            assertEquals(1, construction.constructed().size());
            return repository;
        }
    }

    @Test
    public void testSelectInstancesRetriesIncompleteSnapshotAfterTransientFailure() {
        InstanceEntity healthy = InstanceEntity.builder()
                .appName("app")
                .host("10.0.0.1")
                .port(8080)
                .build();
        InstanceEntity recovered = InstanceEntity.builder()
                .appName("app")
                .host("10.0.0.2")
                .port(8081)
                .build();
        final Listenable listenable = mock(Listenable.class);
        try (MockedConstruction<ZookeeperClient> construction = mockConstruction(ZookeeperClient.class, (mock, context) -> {
            final CuratorFramework curatorFramework = mock(CuratorFramework.class);
            when(mock.getClient()).thenReturn(curatorFramework);
            when(curatorFramework.getConnectionStateListenable()).thenReturn(listenable);
            when(mock.subscribeChildrenChanges(anyString(), any(CuratorWatcher.class)))
                    .thenReturn(Arrays.asList("healthy", "transient"));
            String parent = InstancePathConstants.buildInstanceParentPath("app");
            when(mock.get(parent + "/healthy")).thenReturn(GsonUtils.getInstance().toJson(healthy));
            when(mock.get(parent + "/transient"))
                    .thenThrow(new ShenyuException(new KeeperException.OperationTimeoutException()))
                    .thenReturn(GsonUtils.getInstance().toJson(recovered));
        })) {
            final ZookeeperInstanceRegisterRepository repository = new ZookeeperInstanceRegisterRepository();
            repository.init(new RegisterConfig());
            List<InstanceEntity> firstLookup = repository.selectInstances("app");
            assertEquals(1, firstLookup.size());
            assertEquals("http://10.0.0.1:8080", firstLookup.get(0).getUri().toString());
            List<InstanceEntity> secondLookup = repository.selectInstances("app");
            assertEquals(2, secondLookup.size());
            assertEquals("http://10.0.0.1:8080", secondLookup.get(0).getUri().toString());
            assertEquals("http://10.0.0.2:8081", secondLookup.get(1).getUri().toString());
            List<InstanceEntity> thirdLookup = repository.selectInstances("app");
            assertEquals(2, thirdLookup.size());
            verify(construction.constructed().get(0), times(2)).subscribeChildrenChanges(anyString(), any(CuratorWatcher.class));
            repository.close();
        }
    }

    @Test
    public void testWatcherRefreshTransientFailureClearsCacheForRetry() throws Exception {
        InstanceEntity healthy = InstanceEntity.builder()
                .appName("app")
                .host("10.0.0.1")
                .port(8080)
                .build();
        InstanceEntity joined = InstanceEntity.builder()
                .appName("app")
                .host("10.0.0.2")
                .port(8081)
                .build();
        final Listenable listenable = mock(Listenable.class);
        try (MockedConstruction<ZookeeperClient> construction = mockConstruction(ZookeeperClient.class, (mock, context) -> {
            final CuratorFramework curatorFramework = mock(CuratorFramework.class);
            when(mock.getClient()).thenReturn(curatorFramework);
            when(curatorFramework.getConnectionStateListenable()).thenReturn(listenable);
            when(mock.subscribeChildrenChanges(anyString(), any(CuratorWatcher.class)))
                    .thenReturn(Collections.singletonList("healthy"))
                    .thenReturn(Arrays.asList("healthy", "joined"));
            String parent = InstancePathConstants.buildInstanceParentPath("app");
            when(mock.get(parent + "/healthy")).thenReturn(GsonUtils.getInstance().toJson(healthy));
            when(mock.get(parent + "/joined"))
                    .thenThrow(new ShenyuException(new KeeperException.OperationTimeoutException()))
                    .thenReturn(GsonUtils.getInstance().toJson(joined));
        })) {
            final ZookeeperInstanceRegisterRepository repository = new ZookeeperInstanceRegisterRepository();
            repository.init(new RegisterConfig());
            assertEquals(1, repository.selectInstances("app").size());
            org.mockito.ArgumentCaptor<CuratorWatcher> watcherCaptor = org.mockito.ArgumentCaptor.forClass(CuratorWatcher.class);
            verify(construction.constructed().get(0)).subscribeChildrenChanges(anyString(), watcherCaptor.capture());
            watcherCaptor.getValue().process(mock(WatchedEvent.class));
            List<InstanceEntity> retried = repository.selectInstances("app");
            assertEquals(2, retried.size());
            assertEquals("http://10.0.0.1:8080", retried.get(0).getUri().toString());
            assertEquals("http://10.0.0.2:8081", retried.get(1).getUri().toString());
            repository.close();
        }
    }

}
