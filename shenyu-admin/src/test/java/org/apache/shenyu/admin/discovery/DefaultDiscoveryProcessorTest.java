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

import org.apache.curator.framework.CuratorFramework;
import org.apache.curator.framework.api.CuratorWatcher;
import org.apache.curator.framework.listen.Listenable;
import org.apache.shenyu.admin.exception.ShenyuAdminException;
import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.mapper.DiscoveryUpstreamMapper;
import org.apache.shenyu.admin.model.dto.DiscoveryHandlerDTO;
import org.apache.shenyu.admin.model.dto.ProxySelectorDTO;
import org.apache.shenyu.admin.model.entity.DiscoveryDO;
import org.apache.shenyu.admin.model.entity.DiscoveryUpstreamDO;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.dto.ProxySelectorData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.infra.zookeeper.client.ZookeeperClient;
import org.apache.shenyu.registry.api.ShenyuInstanceRegisterRepository;
import org.apache.shenyu.registry.api.config.RegisterConfig;
import org.apache.shenyu.registry.api.entity.InstanceEntity;
import org.apache.shenyu.registry.api.event.ChangedEventListener;
import org.apache.shenyu.registry.zookeeper.ZookeeperInstanceRegisterRepository;
import org.apache.shenyu.spi.ExtensionLoader;
import org.apache.zookeeper.KeeperException;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.api.extension.RegisterExtension;
import org.mockito.InjectMocks;
import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.Mockito;
import org.mockito.MockedConstruction;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;
import org.springframework.context.ApplicationEvent;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.transaction.PlatformTransactionManager;
import org.springframework.transaction.TransactionDefinition;
import org.springframework.transaction.support.TransactionSynchronization;
import org.springframework.transaction.support.TransactionSynchronizationManager;
import org.springframework.transaction.support.TransactionSynchronizationUtils;

import java.lang.reflect.Field;
import java.net.URI;
import java.sql.Timestamp;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Properties;
import java.util.Set;
import java.util.function.Supplier;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.atLeastOnce;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockConstruction;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public class DefaultDiscoveryProcessorTest {

    @RegisterExtension
    private final DiscoveryRepositoryLoaderExtension repositoryLoader = new DiscoveryRepositoryLoaderExtension();

    @InjectMocks
    private DefaultDiscoveryProcessor defaultDiscoveryProcessor;

    @Mock
    private DiscoveryUpstreamMapper discoveryUpstreamMapper;

    @Mock
    private ShenyuInstanceRegisterRepository shenyuDiscoveryService;

    @Mock
    private ApplicationEventPublisher eventPublisher;

    @Mock
    private PlatformTransactionManager transactionManager;

    @BeforeEach
    public void testCreateDiscovery() {
        defaultDiscoveryProcessor.setApplicationEventPublisher(eventPublisher);
        DiscoveryDO discoveryDO = new DiscoveryDO();
        final String id = "id";
        final String type = "zookeeper";
        final String props = "{\"serverList\":\"localhost:2181\"}";
        Map<String, String> map = new HashMap<>();
        map.put("serverList", "localhost:2181");
        Properties properties = new Properties();
        properties.putAll(map);
        discoveryDO.setId(id);
        discoveryDO.setDiscoveryType(type);
        discoveryDO.setProps(props);
        discoveryDO.setServerList("localhost:2181");
        ExtensionLoader<ShenyuInstanceRegisterRepository> extensionLoader =
                repositoryLoader.stubRepositories(type, shenyuDiscoveryService);
        doNothing().when(shenyuDiscoveryService).init(any(RegisterConfig.class));
        defaultDiscoveryProcessor.createDiscovery(discoveryDO);
        verify(extensionLoader, times(1)).getJoin(type);
        try {
            final Field field = defaultDiscoveryProcessor.getClass().getSuperclass().getDeclaredField(
                    "discoveryServiceCache");
            field.setAccessible(true);
            Map<String, ShenyuInstanceRegisterRepository> actual = (Map<String, ShenyuInstanceRegisterRepository>) field.get(defaultDiscoveryProcessor);
            Map<String, ShenyuInstanceRegisterRepository> expected = new HashMap<>();
            expected.put(id, shenyuDiscoveryService);
            assertEquals(expected, actual);

        } catch (NoSuchFieldException | IllegalAccessException e) {
            throw new RuntimeException(e);
        }
        try {
            final Field field = defaultDiscoveryProcessor.getClass().getSuperclass().getDeclaredField(
                    "dataChangedEventListenerCache");
            field.setAccessible(true);
            Map<String, Set> actual = (Map<String, Set>) field.get(defaultDiscoveryProcessor);
            Map<String, Set> expected = new HashMap<>();
            expected.put(id, new HashSet<>());
            assertEquals(expected, actual);

        } catch (NoSuchFieldException | IllegalAccessException e) {
            throw new RuntimeException(e);
        }
    }

    @Test
    public void testCreateSeparateDiscoveriesOfSameType() throws Exception {
        ShenyuInstanceRegisterRepository first = mock(ShenyuInstanceRegisterRepository.class);
        ShenyuInstanceRegisterRepository second = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("zookeeper", first, second);
        DiscoveryDO firstDiscovery = new DiscoveryDO();
        firstDiscovery.setId("first-discovery");
        firstDiscovery.setDiscoveryType("zookeeper");
        firstDiscovery.setProps("{}");
        firstDiscovery.setServerList("first:2181");
        DiscoveryDO secondDiscovery = new DiscoveryDO();
        secondDiscovery.setId("second-discovery");
        secondDiscovery.setDiscoveryType("zookeeper");
        secondDiscovery.setProps("{}");
        secondDiscovery.setServerList("second:2181");
        defaultDiscoveryProcessor.createDiscovery(firstDiscovery);
        defaultDiscoveryProcessor.createDiscovery(secondDiscovery);
        final Properties properties = new Properties();
        properties.setProperty(RegisterConfig.FAIL_ON_INCOMPLETE_READ, "true");
        verify(first).init(new RegisterConfig("zookeeper", "first:2181", properties));
        verify(second).init(new RegisterConfig("zookeeper", "second:2181", properties));
        defaultDiscoveryProcessor.removeDiscovery(firstDiscovery);
        verify(first).close();
        defaultDiscoveryProcessor.removeDiscovery(secondDiscovery);
        verify(second).close();
    }

    @Test
    public void testCreateProxySelector() {
        DiscoveryHandlerDTO discoveryHandlerDTO = new DiscoveryHandlerDTO();
        ProxySelectorDTO proxySelectorDTO = new ProxySelectorDTO();
        Assertions.assertThrows(NullPointerException.class, () -> defaultDiscoveryProcessor.createProxySelector(discoveryHandlerDTO, proxySelectorDTO));
        discoveryHandlerDTO.setDiscoveryId("missing-discovery");

        Assertions.assertThrows(ShenyuAdminException.class, () -> defaultDiscoveryProcessor.createProxySelector(discoveryHandlerDTO, proxySelectorDTO));
        discoveryHandlerDTO.setDiscoveryId("id");
        discoveryHandlerDTO.setHandler("{}");
        doNothing().when(shenyuDiscoveryService).watchInstances(anyString(), any(ChangedEventListener.class));
        doNothing().when(eventPublisher).publishEvent(any(Object.class));
        Assertions.assertDoesNotThrow(() -> defaultDiscoveryProcessor.createProxySelector(discoveryHandlerDTO, proxySelectorDTO));
        verify(shenyuDiscoveryService).watchInstances(anyString(), any(ChangedEventListener.class));
    }

    @Test
    public void testChangeUpstream() {
        doNothing().when(eventPublisher).publishEvent(any(DataChangedEvent.class));
        defaultDiscoveryProcessor.changeUpstream(new ProxySelectorDTO(), new ArrayList<>());
        verify(eventPublisher).publishEvent(any(DataChangedEvent.class));
    }

    @Test
    public void testFetchAllPublishesEmptyListAfterRemovingMissingUpstreams() {
        final DiscoveryUpstreamDO removed = DiscoveryUpstreamDO.builder().id("removed").url("10.0.0.2:8080").build();
        when(shenyuDiscoveryService.selectInstances(anyString())).thenReturn(Collections.emptyList());
        when(discoveryUpstreamMapper.selectByDiscoveryHandlerId("handler-id"))
                .thenReturn(Collections.singletonList(removed), Collections.emptyList());
        final DiscoveryHandlerDTO handler = new DiscoveryHandlerDTO();
        handler.setId("handler-id");
        handler.setDiscoveryId("id");

        defaultDiscoveryProcessor.fetchAll(handler, new ProxySelectorDTO());

        verify(discoveryUpstreamMapper).deleteByIds(Collections.singletonList("removed"));
        verify(discoveryUpstreamMapper, never()).insert(any(DiscoveryUpstreamDO.class));
        final ArgumentCaptor<DataChangedEvent> eventCaptor = ArgumentCaptor.forClass(DataChangedEvent.class);
        verify(eventPublisher).publishEvent(eventCaptor.capture());
        final DiscoverySyncData published = (DiscoverySyncData) ((List<?>) eventCaptor.getValue().getSource()).get(0);
        assertTrue(published.getUpstreamDataList().isEmpty());
    }

    @Test
    public void testFetchAllKeepsUpstreamsWhenZookeeperIsUnreachable() {
        final List<DiscoveryUpstreamDO> rows = storedUpstreams("10.0.0.1:8080");
        final DiscoveryHandlerDTO handler = zookeeperHandler(() -> {
            throw new ShenyuException(new KeeperException.ConnectionLossException());
        }, Collections.emptySet());

        assertEquals(List.of("10.0.0.1:8080"), fetchAllAndGetPublishedUrls(handler));

        assertEquals(List.of("10.0.0.1:8080"), urls(rows));
        assertEquals(20, rows.get(0).getWeight());
    }

    @Test
    public void testFetchAllKeepsTheOnlyUpstreamWhenItsNodeCannotBeRead() {
        final List<DiscoveryUpstreamDO> rows = storedUpstreams("10.0.0.1:8080");
        final Set<String> unreadable = new HashSet<>(Set.of("10.0.0.1:8080"));
        final DiscoveryHandlerDTO handler = zookeeperHandler(() -> List.of("10.0.0.1:8080"), unreadable);

        assertEquals(List.of("10.0.0.1:8080"), fetchAllAndGetPublishedUrls(handler));
        assertEquals(List.of("10.0.0.1:8080"), urls(rows));

        unreadable.clear();
        assertEquals(List.of("10.0.0.1:8080"), fetchAllAndGetPublishedUrls(handler));
        assertEquals(List.of("10.0.0.1:8080"), urls(rows));
        assertEquals(20, rows.get(0).getWeight());
    }

    @Test
    public void testFetchAllReconcilesOnlyAfterEverySiblingWasRead() {
        final List<DiscoveryUpstreamDO> rows = storedUpstreams("10.0.0.1:8080", "10.0.0.2:8080", "10.0.0.3:8080");
        final Set<String> unreadable = new HashSet<>(Set.of("10.0.0.2:8080"));
        // 10.0.0.3 has left the registry and 10.0.0.4 is new
        final DiscoveryHandlerDTO handler = zookeeperHandler(() -> List.of("10.0.0.1:8080", "10.0.0.2:8080", "10.0.0.4:8080"), unreadable);

        assertEquals(List.of("10.0.0.1:8080", "10.0.0.2:8080", "10.0.0.3:8080"), fetchAllAndGetPublishedUrls(handler));
        assertEquals(List.of("10.0.0.1:8080", "10.0.0.2:8080", "10.0.0.3:8080"), urls(rows));

        unreadable.clear();
        assertEquals(List.of("10.0.0.1:8080", "10.0.0.2:8080", "10.0.0.4:8080"), fetchAllAndGetPublishedUrls(handler));
        assertEquals(List.of("10.0.0.1:8080", "10.0.0.2:8080", "10.0.0.4:8080"), urls(rows));
    }

    @Test
    public void testFetchAllClearsTheLastUpstreamOfAnEmptyZookeeperPath() {
        final List<DiscoveryUpstreamDO> rows = storedUpstreams("10.0.0.1:8080");
        final DiscoveryHandlerDTO handler = zookeeperHandler(Collections::emptyList, Collections.emptySet());

        assertTrue(fetchAllAndGetPublishedUrls(handler).isEmpty());

        assertTrue(rows.isEmpty());
    }

    private List<DiscoveryUpstreamDO> storedUpstreams(final String... urls) {
        final List<DiscoveryUpstreamDO> rows = Arrays.stream(urls)
                .map(url -> DiscoveryUpstreamDO.builder().id(url).url(url).weight(20).build())
                .collect(Collectors.toCollection(ArrayList::new));
        when(discoveryUpstreamMapper.selectByDiscoveryHandlerId("handler-id")).thenAnswer(invocation -> new ArrayList<>(rows));
        when(discoveryUpstreamMapper.insert(any(DiscoveryUpstreamDO.class))).thenAnswer(invocation -> {
            rows.add(invocation.getArgument(0));
            return 1;
        });
        when(discoveryUpstreamMapper.deleteByIds(anyList())).thenAnswer(invocation -> {
            final List<String> ids = invocation.getArgument(0);
            rows.removeIf(row -> ids.contains(row.getId()));
            return ids.size();
        });
        return rows;
    }

    /**
     * Create a discovery on the real ZooKeeper repository, whose client is mocked.
     *
     * @param children the instance nodes, named by their address
     * @param unreadable the nodes whose data cannot be read
     * @return a handler of the discovery
     */
    @SuppressWarnings("unchecked")
    private DiscoveryHandlerDTO zookeeperHandler(final Supplier<List<String>> children, final Set<String> unreadable) {
        final DiscoveryDO discovery = new DiscoveryDO();
        discovery.setId("zookeeper-discovery");
        discovery.setDiscoveryType("zookeeper");
        discovery.setProps("{}");
        discovery.setServerList("localhost:2181");
        try (MockedConstruction<ZookeeperClient> ignored = mockConstruction(ZookeeperClient.class, (client, context) -> {
            final CuratorFramework curator = mock(CuratorFramework.class);
            when(curator.getConnectionStateListenable()).thenReturn(mock(Listenable.class));
            when(client.getClient()).thenReturn(curator);
            when(client.subscribeChildrenChanges(anyString(), any(CuratorWatcher.class))).thenAnswer(invocation -> children.get());
            when(client.get(anyString())).thenAnswer(invocation -> {
                final String path = invocation.getArgument(0);
                final String address = path.substring(path.lastIndexOf('/') + 1);
                if (unreadable.contains(address)) {
                    throw new ShenyuException(new KeeperException.SessionExpiredException());
                }
                final String[] hostAndPort = address.split(":");
                return GsonUtils.getInstance().toJson(InstanceEntity.builder().appName("order-service")
                        .host(hostAndPort[0]).port(Integer.parseInt(hostAndPort[1])).build());
            });
        })) {
            repositoryLoader.stubRepositories("zookeeper", new ZookeeperInstanceRegisterRepository());
            defaultDiscoveryProcessor.createDiscovery(discovery);
        }
        final DiscoveryHandlerDTO handler = new DiscoveryHandlerDTO();
        handler.setId("handler-id");
        handler.setDiscoveryId(discovery.getId());
        handler.setListenerNode("order-service");
        return handler;
    }

    private List<String> fetchAllAndGetPublishedUrls(final DiscoveryHandlerDTO handler) {
        clearInvocations(eventPublisher);
        final ProxySelectorDTO selector = new ProxySelectorDTO();
        selector.setId("selector-id");
        selector.setName("order-selector");
        selector.setPluginName("divide");
        selector.setNamespaceId("namespace-id");

        defaultDiscoveryProcessor.fetchAll(handler, selector);

        final ArgumentCaptor<DataChangedEvent> eventCaptor = ArgumentCaptor.forClass(DataChangedEvent.class);
        verify(eventPublisher).publishEvent(eventCaptor.capture());
        final DiscoverySyncData published = (DiscoverySyncData) ((List<?>) eventCaptor.getValue().getSource()).get(0);
        assertEquals("selector-id", published.getSelectorId());
        assertEquals("order-selector", published.getSelectorName());
        assertEquals("divide", published.getPluginName());
        return published.getUpstreamDataList().stream().map(DiscoveryUpstreamData::getUrl).collect(Collectors.toList());
    }

    private static List<String> urls(final List<DiscoveryUpstreamDO> rows) {
        return rows.stream().map(DiscoveryUpstreamDO::getUpstreamUrl).collect(Collectors.toList());
    }

    @Test
    public void testFetchAllRetainsWatchIpAddressAndConfiguration() {
        final InstanceEntity selected = InstanceEntity.builder().appName("SHENYU-INSTANCES").host("10.0.0.1").port(8080).build();
        when(shenyuDiscoveryService.selectInstances(anyString())).thenReturn(Collections.singletonList(selected));
        final DiscoveryUpstreamDO watched = DiscoveryUpstreamDO.builder().id("watch-row").discoveryHandlerId("handler-id")
                .url("10.0.0.1:8080").protocol("https://").weight(20).props("{\"warmup\":\"30\",\"az\":\"east\"}")
                .namespaceId("namespace-id").dateCreated(new Timestamp(123)).dateUpdated(new Timestamp(456)).build();
        when(discoveryUpstreamMapper.selectByDiscoveryHandlerId("handler-id")).thenReturn(Collections.singletonList(watched));
        final DiscoveryHandlerDTO handler = new DiscoveryHandlerDTO();
        handler.setId("handler-id");
        handler.setDiscoveryId("id");
        handler.setListenerNode("/SHENYU-INSTANCES");
        final ProxySelectorDTO selector = new ProxySelectorDTO();
        selector.setId("selector-id");
        selector.setNamespaceId("namespace-id");

        defaultDiscoveryProcessor.fetchAll(handler, selector);

        verify(discoveryUpstreamMapper, never()).deleteByIds(anyList());
        verify(discoveryUpstreamMapper, never()).insert(any(DiscoveryUpstreamDO.class));
        final ArgumentCaptor<DataChangedEvent> eventCaptor = ArgumentCaptor.forClass(DataChangedEvent.class);
        verify(eventPublisher).publishEvent(eventCaptor.capture());
        final DiscoverySyncData published = (DiscoverySyncData) ((List<?>) eventCaptor.getValue().getSource()).get(0);
        final DiscoveryUpstreamData upstream = published.getUpstreamDataList().get(0);
        assertEquals(watched.getUpstreamUrl(), upstream.getUrl());
        assertEquals(watched.getProtocol(), upstream.getProtocol());
        assertEquals(watched.getWeight(), upstream.getWeight());
        assertEquals(watched.getProps(), upstream.getProps());
        assertEquals(watched.getNamespaceId(), upstream.getNamespaceId());
    }

    @Test
    public void testFetchAllKeepsTheProtocolOfAnExistingRow() {
        final InstanceEntity secure = InstanceEntity.builder().host("10.0.0.1").port(8443).uri(URI.create("https://10.0.0.1:8443")).build();
        when(shenyuDiscoveryService.selectInstances(anyString())).thenReturn(List.of(secure));
        final DiscoveryUpstreamDO existing = new DiscoveryUpstreamDO();
        existing.setUpstreamUrl("10.0.0.1:8443");
        existing.setProtocol("http://");
        when(discoveryUpstreamMapper.selectByDiscoveryHandlerId("handler-id")).thenReturn(List.of(existing));
        final DiscoveryHandlerDTO handler = new DiscoveryHandlerDTO();
        handler.setId("handler-id");
        handler.setDiscoveryId("id");
        final ProxySelectorDTO selector = new ProxySelectorDTO();
        selector.setId("selector-id");
        selector.setNamespaceId("namespace-id");

        defaultDiscoveryProcessor.fetchAll(handler, selector);

        verify(discoveryUpstreamMapper, never()).insert(any());
        verify(discoveryUpstreamMapper, never()).update(any());
        verify(discoveryUpstreamMapper, never()).updateSelective(any());
        verify(discoveryUpstreamMapper, never()).deleteByIds(any());
    }

    @Test
    public void testFetchAllStoresTheProtocolOfTheInstance() {
        final InstanceEntity secure = InstanceEntity.builder().host("10.0.0.1").port(8443).uri(URI.create("https://10.0.0.1:8443")).build();
        final InstanceEntity plain = InstanceEntity.builder().host("10.0.0.2").port(8080).uri(URI.create("http://10.0.0.2:8080")).build();
        when(shenyuDiscoveryService.selectInstances(anyString())).thenReturn(List.of(secure, plain));
        when(discoveryUpstreamMapper.selectByDiscoveryHandlerId("handler-id")).thenReturn(Collections.emptyList());
        final DiscoveryHandlerDTO handler = new DiscoveryHandlerDTO();
        handler.setId("handler-id");
        handler.setDiscoveryId("id");
        final ProxySelectorDTO selector = new ProxySelectorDTO();
        selector.setId("selector-id");
        selector.setNamespaceId("namespace-id");

        defaultDiscoveryProcessor.fetchAll(handler, selector);

        final ArgumentCaptor<DiscoveryUpstreamDO> rows = ArgumentCaptor.forClass(DiscoveryUpstreamDO.class);
        verify(discoveryUpstreamMapper, times(2)).insert(rows.capture());
        assertEquals(Map.of("10.0.0.1:8443", "https://", "10.0.0.2:8080", "http://"), rows.getAllValues().stream()
                .collect(Collectors.toMap(DiscoveryUpstreamDO::getUpstreamUrl, DiscoveryUpstreamDO::getProtocol)));
    }

    @Test
    public void testFetchAllPublishesReconciledRecordsWithNewInstanceDefaults() {
        final InstanceEntity retained = InstanceEntity.builder().host("10.0.0.1").port(8080).build();
        final InstanceEntity added = InstanceEntity.builder().host("10.0.0.3").port(8080).build();
        added.setWeight(12);
        when(shenyuDiscoveryService.selectInstances(anyString())).thenReturn(List.of(retained, added));
        final DiscoveryUpstreamDO existing = DiscoveryUpstreamDO.builder().id("retained").url("10.0.0.1:8080").status(1).build();
        final DiscoveryUpstreamDO removed = DiscoveryUpstreamDO.builder().id("removed").url("10.0.0.2:8080").build();
        final List<DiscoveryUpstreamDO> reconciled = new ArrayList<>(List.of(existing));
        when(discoveryUpstreamMapper.selectByDiscoveryHandlerId("handler-id")).thenReturn(List.of(existing, removed), reconciled);
        when(discoveryUpstreamMapper.insert(any(DiscoveryUpstreamDO.class))).thenAnswer(invocation -> {
            reconciled.add(invocation.getArgument(0));
            return 1;
        });
        final DiscoveryHandlerDTO handler = new DiscoveryHandlerDTO();
        handler.setId("handler-id");
        handler.setDiscoveryId("id");
        final ProxySelectorDTO selector = new ProxySelectorDTO();
        selector.setId("selector-id");
        selector.setNamespaceId("namespace-id");

        defaultDiscoveryProcessor.fetchAll(handler, selector);

        verify(discoveryUpstreamMapper).deleteByIds(Collections.singletonList("removed"));
        verify(discoveryUpstreamMapper).insert(any(DiscoveryUpstreamDO.class));
        final ArgumentCaptor<DataChangedEvent> eventCaptor = ArgumentCaptor.forClass(DataChangedEvent.class);
        verify(eventPublisher).publishEvent(eventCaptor.capture());
        final DiscoverySyncData published = (DiscoverySyncData) ((List<?>) eventCaptor.getValue().getSource()).get(0);
        final Map<String, DiscoveryUpstreamData> upstreams = published.getUpstreamDataList().stream()
                .collect(Collectors.toMap(DiscoveryUpstreamData::getUrl, upstream -> upstream));
        assertEquals(Set.of("10.0.0.1:8080", "10.0.0.3:8080"), upstreams.keySet());
        assertEquals(1, upstreams.get("10.0.0.1:8080").getStatus());
        final DiscoveryUpstreamData newUpstream = upstreams.get("10.0.0.3:8080");
        assertEquals("http://", newUpstream.getProtocol());
        assertEquals(12, newUpstream.getWeight());
        assertEquals("handler-id", newUpstream.getDiscoveryHandlerId());
        assertEquals("namespace-id", newUpstream.getNamespaceId());
        assertNotNull(newUpstream.getId());
        assertNotNull(newUpstream.getDateCreated());
    }

    @Test
    public void testRemoveProxySelector() {
        DiscoveryHandlerDTO discoveryHandlerDTO = new DiscoveryHandlerDTO();
        final ProxySelectorDTO proxySelectorDTO = new ProxySelectorDTO();
        discoveryHandlerDTO.setDiscoveryId("id");
        doNothing().when(shenyuDiscoveryService).unWatchInstances(anyString());
        doNothing().when(eventPublisher).publishEvent(any(Object.class));
        defaultDiscoveryProcessor.removeProxySelector(discoveryHandlerDTO, proxySelectorDTO);
        verify(eventPublisher).publishEvent(any(DataChangedEvent.class));
    }

    @Test
    public void testSelectorJoiningSharedListenerNodeIsPublishedWithItsUpstreams() {
        final Map<String, Map<String, DiscoveryUpstreamDO>> rows = storeUpstreamRows();
        final ProxySelectorDTO second = proxySelector("selector-2");
        defaultDiscoveryProcessor.createProxySelector(sharedHandler("handler-1"), proxySelector("selector-1"));
        sharedWatch().onEvent("order-service", instance("10.0.0.1:8080", "tcp"), ChangedEventListener.Event.ADDED);

        defaultDiscoveryProcessor.createProxySelector(sharedHandler("handler-2"), second);
        // a data synchronization binds every selector again
        defaultDiscoveryProcessor.createProxySelector(sharedHandler("handler-2"), second);

        verify(shenyuDiscoveryService).watchInstances(anyString(), any(ChangedEventListener.class));
        assertEquals(List.of("selector-1", "selector-2"), publishedEvents(ConfigGroupEnum.PROXY_SELECTOR).stream()
                .map(data -> ((ProxySelectorData) data).getId()).collect(Collectors.toList()));
        assertEquals("tcp", rows.get("handler-2").get("10.0.0.1:8080").getProtocol());
        assertEquals(List.of("selector-1", "selector-2"), publishedEvents(ConfigGroupEnum.DISCOVER_UPSTREAM).stream()
                .map(data -> ((DiscoverySyncData) data).getSelectorId()).collect(Collectors.toList()));
        assertEquals(List.of("tcp"), lastSnapshot().getUpstreamDataList().stream().map(DiscoveryUpstreamData::getProtocol).collect(Collectors.toList()));
    }

    @Test
    public void testJoiningSelectorGetsTheDefaultProtocolOfItsOwnPlugin() {
        final Map<String, Map<String, DiscoveryUpstreamDO>> rows = storeUpstreamRows();
        final ProxySelectorDTO divide = proxySelector("selector-1");
        divide.setPluginName("divide");
        final ProxySelectorDTO websocket = proxySelector("selector-2");
        websocket.setPluginName("websocket");
        defaultDiscoveryProcessor.createProxySelector(sharedHandler("handler-1"), divide);
        sharedWatch().onEvent("order-service", instance("10.0.0.1:8080", ""), ChangedEventListener.Event.ADDED);

        defaultDiscoveryProcessor.createProxySelector(sharedHandler("handler-2"), websocket);

        assertEquals("http://", rows.get("handler-1").get("10.0.0.1:8080").getProtocol());
        assertEquals("ws://", rows.get("handler-2").get("10.0.0.1:8080").getProtocol());
        assertEquals(List.of("ws://"), lastSnapshot().getUpstreamDataList().stream().map(DiscoveryUpstreamData::getProtocol).collect(Collectors.toList()));
    }

    @Test
    public void testInstanceRemovedWhileASelectorJoinsIsNotKept() {
        final Map<String, Map<String, DiscoveryUpstreamDO>> rows = storeUpstreamRows();
        defaultDiscoveryProcessor.createProxySelector(sharedHandler("handler-1"), proxySelector("selector-1"));
        final ChangedEventListener watch = sharedWatch();
        watch.onEvent("order-service", instance("10.0.0.1:8080", "tcp"), ChangedEventListener.Event.ADDED);
        when(discoveryUpstreamMapper.insert(any(DiscoveryUpstreamDO.class))).thenAnswer(invocation -> {
            // the watch handles the removal before the row of the joining selector is there
            watch.onEvent("order-service", instance("10.0.0.1:8080", "tcp"), ChangedEventListener.Event.DELETED);
            return insertRow(rows, invocation.getArgument(0));
        });

        defaultDiscoveryProcessor.createProxySelector(sharedHandler("handler-2"), proxySelector("selector-2"));

        assertEquals(Collections.emptyMap(), rows.get("handler-2"));
        assertEquals("selector-2", lastSnapshot().getSelectorId());
        assertEquals(Collections.emptyList(), lastSnapshot().getUpstreamDataList());
    }

    @Test
    public void testChangesDuringTheTransactionOfAJoiningSelectorAreAppliedAfterItsCommit() {
        final Map<String, Map<String, DiscoveryUpstreamDO>> rows = storeUpstreamRows();
        defaultDiscoveryProcessor.createProxySelector(sharedHandler("handler-1"), proxySelector("selector-1"));
        final ChangedEventListener watch = sharedWatch();
        watch.onEvent("order-service", instance("10.0.0.1:8080", "tcp"), ChangedEventListener.Event.ADDED);
        watch.onEvent("order-service", instance("10.0.0.2:8080", "tcp"), ChangedEventListener.Event.ADDED);
        watch.onEvent("order-service", instance("10.0.0.3:8080", "tcp"), ChangedEventListener.Event.ADDED);
        TransactionSynchronizationManager.initSynchronization();
        try {
            defaultDiscoveryProcessor.createProxySelector(sharedHandler("handler-2"), proxySelector("selector-2"));
            // the watch does not see the rows that are not committed yet
            final Map<String, DiscoveryUpstreamDO> uncommitted = rows.remove("handler-2");
            watch.onEvent("order-service", instance("10.0.0.1:8080", "tcp"), ChangedEventListener.Event.DELETED);
            watch.onEvent("order-service", instance("10.0.0.2:8080", "ssl"), ChangedEventListener.Event.UPDATED);
            rows.put("handler-2", uncommitted);
            TransactionSynchronizationUtils.triggerAfterCommit();
        } finally {
            TransactionSynchronizationManager.clearSynchronization();
        }

        assertEquals(Map.of("10.0.0.2:8080", "ssl", "10.0.0.3:8080", "tcp"), rows.get("handler-2").values().stream()
                .collect(Collectors.toMap(DiscoveryUpstreamDO::getUpstreamUrl, DiscoveryUpstreamDO::getProtocol)));
        assertEquals("selector-2", lastSnapshot().getSelectorId());
        assertEquals(Set.of("10.0.0.2:8080", "10.0.0.3:8080"), lastSnapshot().getUpstreamDataList().stream()
                .map(DiscoveryUpstreamData::getUrl).collect(Collectors.toSet()));
        final ArgumentCaptor<TransactionDefinition> definition = ArgumentCaptor.forClass(TransactionDefinition.class);
        verify(transactionManager).getTransaction(definition.capture());
        assertEquals(TransactionDefinition.PROPAGATION_NOT_SUPPORTED, definition.getValue().getPropagationBehavior());
    }

    @Test
    public void testInstanceAddedDuringTheTransactionOfAJoiningSelectorIsPublishedWithTheOthers() {
        final Map<String, Map<String, DiscoveryUpstreamDO>> rows = storeUpstreamRows();
        defaultDiscoveryProcessor.createProxySelector(sharedHandler("handler-1"), proxySelector("selector-1"));
        final ChangedEventListener watch = sharedWatch();
        watch.onEvent("order-service", instance("10.0.0.1:8080", "tcp"), ChangedEventListener.Event.ADDED);
        TransactionSynchronizationManager.initSynchronization();
        try {
            defaultDiscoveryProcessor.createProxySelector(sharedHandler("handler-2"), proxySelector("selector-2"));
            // the watch does not see the rows that are not committed yet
            final Map<String, DiscoveryUpstreamDO> uncommitted = rows.remove("handler-2");
            watch.onEvent("order-service", instance("10.0.0.2:8080", "tcp"), ChangedEventListener.Event.ADDED);
            rows.get("handler-2").putAll(uncommitted);
            TransactionSynchronizationUtils.triggerAfterCommit();
        } finally {
            TransactionSynchronizationManager.clearSynchronization();
        }

        assertEquals("selector-2", lastSnapshot().getSelectorId());
        assertEquals(Set.of("10.0.0.1:8080", "10.0.0.2:8080"), lastSnapshot().getUpstreamDataList().stream()
                .map(DiscoveryUpstreamData::getUrl).collect(Collectors.toSet()));
    }

    @Test
    public void testSelectorThatFailsToJoinCanJoinAgain() {
        final Map<String, Map<String, DiscoveryUpstreamDO>> rows = storeUpstreamRows();
        defaultDiscoveryProcessor.createProxySelector(sharedHandler("handler-1"), proxySelector("selector-1"));
        final ChangedEventListener watch = sharedWatch();
        watch.onEvent("order-service", instance("10.0.0.1:8080", "tcp"), ChangedEventListener.Event.ADDED);
        when(discoveryUpstreamMapper.insert(any(DiscoveryUpstreamDO.class))).thenThrow(new IllegalStateException("database is down"));

        Assertions.assertThrows(IllegalStateException.class, () -> defaultDiscoveryProcessor.createProxySelector(sharedHandler("handler-2"), proxySelector("selector-2")));

        Mockito.doAnswer(invocation -> insertRow(rows, invocation.getArgument(0))).when(discoveryUpstreamMapper).insert(any(DiscoveryUpstreamDO.class));
        watch.onEvent("order-service", instance("10.0.0.2:8080", "tcp"), ChangedEventListener.Event.ADDED);
        assertEquals(Set.of("handler-1"), rows.keySet());
        defaultDiscoveryProcessor.createProxySelector(sharedHandler("handler-2"), proxySelector("selector-2"));
        assertEquals(Set.of("10.0.0.1:8080", "10.0.0.2:8080"), rows.get("handler-2").keySet());
    }

    @Test
    public void testSelectorWhoseTransactionIsRolledBackCanJoinAgain() {
        final Map<String, Map<String, DiscoveryUpstreamDO>> rows = storeUpstreamRows();
        defaultDiscoveryProcessor.createProxySelector(sharedHandler("handler-1"), proxySelector("selector-1"));
        final ChangedEventListener watch = sharedWatch();
        watch.onEvent("order-service", instance("10.0.0.1:8080", "tcp"), ChangedEventListener.Event.ADDED);
        TransactionSynchronizationManager.initSynchronization();
        try {
            defaultDiscoveryProcessor.createProxySelector(sharedHandler("handler-2"), proxySelector("selector-2"));
            rows.remove("handler-2");
            TransactionSynchronizationUtils.triggerAfterCompletion(TransactionSynchronization.STATUS_ROLLED_BACK);
        } finally {
            TransactionSynchronizationManager.clearSynchronization();
        }

        watch.onEvent("order-service", instance("10.0.0.2:8080", "tcp"), ChangedEventListener.Event.ADDED);
        assertEquals(Set.of("handler-1"), rows.keySet());
        defaultDiscoveryProcessor.createProxySelector(sharedHandler("handler-2"), proxySelector("selector-2"));
        assertEquals(Set.of("10.0.0.1:8080", "10.0.0.2:8080"), rows.get("handler-2").keySet());
    }

    @Test
    public void testRemovingOneHandlerKeepsTheOtherHandlerOfTheSelector() {
        final Map<String, Map<String, DiscoveryUpstreamDO>> rows = storeUpstreamRows();
        final ProxySelectorDTO selector = proxySelector("selector-1");
        defaultDiscoveryProcessor.createProxySelector(sharedHandler("handler-1"), selector);
        defaultDiscoveryProcessor.createProxySelector(sharedHandler("handler-2"), selector);

        defaultDiscoveryProcessor.removeProxySelector(sharedHandler("handler-1"), selector);

        verify(shenyuDiscoveryService, never()).unWatchInstances(anyString());
        sharedWatch().onEvent("order-service", instance("10.0.0.1:8080", "tcp"), ChangedEventListener.Event.ADDED);
        assertEquals(Set.of("handler-2"), rows.keySet());
    }

    @Test
    public void testRemovingOneSelectorKeepsTheSharedWatchForTheOther() {
        final DiscoveryHandlerDTO firstHandler = sharedHandler("handler-1");
        final DiscoveryHandlerDTO secondHandler = sharedHandler("handler-2");
        final ProxySelectorDTO first = proxySelector("selector-1");
        final ProxySelectorDTO second = proxySelector("selector-2");
        defaultDiscoveryProcessor.createProxySelector(firstHandler, first);
        defaultDiscoveryProcessor.createProxySelector(secondHandler, second);
        final ArgumentCaptor<ChangedEventListener> watch = ArgumentCaptor.forClass(ChangedEventListener.class);
        verify(shenyuDiscoveryService).watchInstances(anyString(), watch.capture());

        defaultDiscoveryProcessor.removeProxySelector(firstHandler, first);

        verify(shenyuDiscoveryService, never()).unWatchInstances(anyString());
        watch.getValue().onEvent("order-service", "{\"url\":\"10.0.0.1:8080\",\"status\":0,\"weight\":1}", ChangedEventListener.Event.ADDED);
        final ArgumentCaptor<DiscoveryUpstreamDO> inserted = ArgumentCaptor.forClass(DiscoveryUpstreamDO.class);
        verify(discoveryUpstreamMapper).insert(inserted.capture());
        assertEquals("handler-2", inserted.getValue().getDiscoveryHandlerId());

        defaultDiscoveryProcessor.removeProxySelector(secondHandler, second);

        verify(shenyuDiscoveryService).unWatchInstances("order-service");
    }

    private ChangedEventListener sharedWatch() {
        final ArgumentCaptor<ChangedEventListener> watch = ArgumentCaptor.forClass(ChangedEventListener.class);
        verify(shenyuDiscoveryService).watchInstances(anyString(), watch.capture());
        return watch.getValue();
    }

    private List<Object> publishedEvents(final ConfigGroupEnum group) {
        final ArgumentCaptor<ApplicationEvent> events = ArgumentCaptor.forClass(ApplicationEvent.class);
        verify(eventPublisher, atLeastOnce()).publishEvent(events.capture());
        return events.getAllValues().stream().filter(DataChangedEvent.class::isInstance).map(DataChangedEvent.class::cast)
                .filter(event -> group == event.getGroupKey())
                .map(event -> ((List<?>) event.getSource()).get(0))
                .collect(Collectors.toList());
    }

    private DiscoverySyncData lastSnapshot() {
        final List<Object> snapshots = publishedEvents(ConfigGroupEnum.DISCOVER_UPSTREAM);
        return (DiscoverySyncData) snapshots.get(snapshots.size() - 1);
    }

    /**
     * Let the mapper keep its rows by handler id and url.
     */
    private Map<String, Map<String, DiscoveryUpstreamDO>> storeUpstreamRows() {
        final Map<String, Map<String, DiscoveryUpstreamDO>> rows = new HashMap<>();
        when(discoveryUpstreamMapper.insert(any(DiscoveryUpstreamDO.class))).thenAnswer(invocation -> insertRow(rows, invocation.getArgument(0)));
        when(discoveryUpstreamMapper.updateDiscoveryHandlerIdAndUrl(any(DiscoveryUpstreamDO.class))).thenAnswer(invocation -> {
            final DiscoveryUpstreamDO row = invocation.getArgument(0);
            return Objects.isNull(rows.getOrDefault(row.getDiscoveryHandlerId(), new HashMap<>()).replace(row.getUpstreamUrl(), row)) ? 0 : 1;
        });
        when(discoveryUpstreamMapper.deleteByUrl(anyString(), anyString())).thenAnswer(invocation ->
                Objects.isNull(rows.getOrDefault(invocation.<String>getArgument(0), new HashMap<>()).remove(invocation.<String>getArgument(1))) ? 0 : 1);
        when(discoveryUpstreamMapper.selectByDiscoveryHandlerIdAndUrl(anyString(), anyString())).thenAnswer(invocation ->
                rows.getOrDefault(invocation.<String>getArgument(0), new HashMap<>()).get(invocation.<String>getArgument(1)));
        when(discoveryUpstreamMapper.selectByDiscoveryHandlerId(anyString())).thenAnswer(invocation ->
                new ArrayList<>(rows.getOrDefault(invocation.<String>getArgument(0), new HashMap<>()).values()));
        return rows;
    }

    private static int insertRow(final Map<String, Map<String, DiscoveryUpstreamDO>> rows, final DiscoveryUpstreamDO row) {
        rows.computeIfAbsent(row.getDiscoveryHandlerId(), id -> new HashMap<>()).put(row.getUpstreamUrl(), row);
        return 1;
    }

    private static String instance(final String url, final String protocol) {
        return String.format("{\"url\":\"%s\",\"protocol\":\"%s\",\"status\":0,\"weight\":1}", url, protocol);
    }

    private static DiscoveryHandlerDTO sharedHandler(final String id) {
        final DiscoveryHandlerDTO handler = new DiscoveryHandlerDTO();
        handler.setId(id);
        handler.setDiscoveryId("id");
        handler.setListenerNode("order-service");
        handler.setHandler("{}");
        return handler;
    }

    private static ProxySelectorDTO proxySelector(final String id) {
        final ProxySelectorDTO selector = new ProxySelectorDTO();
        selector.setId(id);
        selector.setName(id);
        selector.setPluginName("tcp");
        selector.setNamespaceId("namespace-id");
        return selector;
    }

    @Test
    public void testRemoveDiscovery() {
        DiscoveryDO discoveryDO = new DiscoveryDO();
        discoveryDO.setId("id");
        doNothing().when(shenyuDiscoveryService).close();
        defaultDiscoveryProcessor.removeDiscovery(discoveryDO);
        verify(shenyuDiscoveryService).close();

    }

    @Test
    @SuppressWarnings("unchecked")
    public void testRemoveProxySelectorAfterDiscoveryRemoved() throws NoSuchFieldException, IllegalAccessException {
        defaultDiscoveryProcessor.setApplicationEventPublisher(eventPublisher);
        // simulate removeDiscovery: it drops only the discoveryServiceCache entry and leaves the
        // listener-cache key registered by createProxySelector behind
        final Field serviceCacheField = defaultDiscoveryProcessor.getClass().getSuperclass().getDeclaredField("discoveryServiceCache");
        serviceCacheField.setAccessible(true);
        Map<String, ShenyuInstanceRegisterRepository> serviceCache = (Map<String, ShenyuInstanceRegisterRepository>) serviceCacheField.get(defaultDiscoveryProcessor);
        serviceCache.remove("id");
        final Field listenerCacheField = defaultDiscoveryProcessor.getClass().getSuperclass().getDeclaredField("dataChangedEventListenerCache");
        listenerCacheField.setAccessible(true);
        Map<String, Set<String>> listenerCache = (Map<String, Set<String>>) listenerCacheField.get(defaultDiscoveryProcessor);
        listenerCache.put("id", new HashSet<>(Collections.singleton("/shenyu/discovery")));

        doNothing().when(eventPublisher).publishEvent(any(DataChangedEvent.class));
        DiscoveryHandlerDTO discoveryHandlerDTO = new DiscoveryHandlerDTO();
        discoveryHandlerDTO.setDiscoveryId("id");
        discoveryHandlerDTO.setListenerNode("/shenyu/discovery");
        defaultDiscoveryProcessor.removeProxySelector(discoveryHandlerDTO, new ProxySelectorDTO());
        verify(eventPublisher).publishEvent(any(DataChangedEvent.class));
        // the emptied set must not linger as a tombstone entry
        assertTrue(listenerCache.isEmpty());
        // and re-registering the selector must get a usable set again instead of an NPE
        assertFalse(defaultDiscoveryProcessor.getCacheKey("id").contains("/shenyu/discovery"));
    }

}
