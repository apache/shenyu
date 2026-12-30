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

import org.apache.ibatis.session.Configuration;
import org.apache.shenyu.admin.config.DiscoveryConfiguration;
import org.apache.shenyu.admin.config.StandaloneConfiguration;
import org.apache.shenyu.admin.config.properties.ClusterProperties;
import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.mapper.DiscoveryHandlerMapper;
import org.apache.shenyu.admin.mapper.DiscoveryMapper;
import org.apache.shenyu.admin.mapper.DiscoveryRelMapper;
import org.apache.shenyu.admin.mapper.DiscoveryUpstreamMapper;
import org.apache.shenyu.admin.mapper.PluginMapper;
import org.apache.shenyu.admin.mapper.ProxySelectorMapper;
import org.apache.shenyu.admin.mapper.SelectorMapper;
import org.apache.shenyu.admin.mode.ShenyuRunningModeService;
import org.apache.shenyu.admin.mode.cluster.filter.ClusterForwardFilter;
import org.apache.shenyu.admin.mode.cluster.service.ClusterSelectMasterService;
import org.apache.shenyu.admin.model.dto.ClusterMasterDTO;
import org.apache.shenyu.admin.model.dto.ProxySelectorAddDTO;
import org.apache.shenyu.admin.scale.scaler.ScaleLifecycleService;
import org.apache.shenyu.admin.service.DiscoveryService;
import org.apache.shenyu.admin.service.ProxySelectorService;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingGuard;
import org.apache.shenyu.admin.service.impl.DiscoveryServiceImpl;
import org.apache.shenyu.admin.service.impl.InstanceCheckService;
import org.apache.shenyu.admin.service.impl.ProxySelectorServiceImpl;
import org.apache.shenyu.admin.service.impl.UpstreamCheckService;
import org.apache.shenyu.admin.service.manager.LoadServiceDocEntry;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.registry.api.ShenyuInstanceRegisterRepository;
import org.apache.shenyu.registry.api.entity.InstanceEntity;
import org.apache.shenyu.registry.api.event.ChangedEventListener;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.RegisterExtension;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.ArgumentCaptor;
import org.mybatis.spring.SqlSessionFactoryBean;
import org.mybatis.spring.SqlSessionTemplate;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.core.io.ClassPathResource;
import org.springframework.http.HttpEntity;
import org.springframework.http.HttpMethod;
import org.springframework.http.ResponseEntity;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.jdbc.datasource.DataSourceTransactionManager;
import org.springframework.jdbc.datasource.DriverManagerDataSource;
import org.springframework.jdbc.datasource.init.ResourceDatabasePopulator;
import org.springframework.mock.web.MockFilterChain;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;
import org.springframework.transaction.annotation.EnableTransactionManagement;
import org.springframework.web.client.RestTemplate;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.UUID;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

class PersistedDiscoveryRecoveryTest {

    private static final String SERVICE = "payment-wallet";

    private static final String NAMESPACE = "payments";

    @RegisterExtension
    private final DiscoveryRepositoryLoaderExtension repositoryLoader = new DiscoveryRepositoryLoaderExtension();

    private final DriverManagerDataSource dataSource = new DriverManagerDataSource(
            "jdbc:h2:mem:registry-restart-" + UUID.randomUUID() + ";MODE=MySQL;DB_CLOSE_DELAY=-1", "sa", "");

    private final JdbcTemplate jdbc = new JdbcTemplate(dataSource);

    @AfterEach
    void closeDatabase() {
        jdbc.execute("SHUTDOWN");
    }

    @Test
    void bindingPostedToAFollowerActivatesOneWatchOnTheOwner() throws Exception {
        new ResourceDatabasePopulator(new ClassPathResource("sql-script/h2/schema.sql")).execute(dataSource);
        ShenyuInstanceRegisterRepository provider = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("nacos", provider);
        ApplicationContextRunner admin = standaloneAdmin().withUserConfiguration(ProxySelectorServiceImpl.class);
        admin.run(follower -> admin.run(owner -> {
            owner.getBean(DiscoveryService.class).startEurekaDiscovery(false);
            List<ConfigGroupEnum> published = new ArrayList<>();
            owner.addApplicationListener(event -> {
                if (event instanceof DataChangedEvent change) {
                    published.add(change.getGroupKey());
                }
            });
            forwardBinding(owner.getBean(ProxySelectorService.class));
            assertEquals(List.of("wallet-selector"), jdbc.queryForList("SELECT selector_id FROM discovery_rel", String.class));
            assertEquals(List.of(ConfigGroupEnum.PROXY_SELECTOR), published);
            follower.getBean(DiscoveryService.class).syncDataByNamespaceId(NAMESPACE);
            assertEquals(0, follower.getBean(DiscoveryProcessorHolder.class).watchCount());
            assertEquals(1, owner.getBean(DiscoveryProcessorHolder.class).watchCount());
            ArgumentCaptor<ChangedEventListener> watch = ArgumentCaptor.forClass(ChangedEventListener.class);
            verify(provider).watchInstances(eq(SERVICE), watch.capture());
            addInstance(watch.getValue(), 8083);
            assertEquals(List.of("127.0.0.1:8083"), jdbc.queryForList("SELECT upstream_url FROM discovery_upstream", String.class));
            assertEquals(List.of(ConfigGroupEnum.PROXY_SELECTOR, ConfigGroupEnum.DISCOVER_UPSTREAM), published);
        }));
    }

    private void forwardBinding(final ProxySelectorService owner) throws Exception {
        ClusterSelectMasterService election = mock(ClusterSelectMasterService.class);
        ClusterMasterDTO master = new ClusterMasterDTO();
        master.setMasterHost("master");
        master.setMasterPort("9095");
        when(election.getMaster()).thenReturn(master);
        ClusterProperties properties = new ClusterProperties();
        properties.setForwardList(List.of("/proxy-selector/**"));
        RestTemplate transport = mock(RestTemplate.class);
        when(transport.exchange(eq("http://master:9095/proxy-selector/binding"), eq(HttpMethod.POST), any(HttpEntity.class), eq(byte[].class)))
                .thenAnswer(invocation -> {
                    HttpEntity<byte[]> entity = invocation.getArgument(2);
                    owner.bindingDiscoveryHandler(GsonUtils.getInstance().fromJson(new String(entity.getBody(), StandardCharsets.UTF_8), ProxySelectorAddDTO.class));
                    return ResponseEntity.ok(new byte[0]);
                });
        MockHttpServletRequest request = new MockHttpServletRequest("POST", "/proxy-selector/binding");
        request.setContent("""
                {"selectorId":"wallet-selector","pluginName":"divide","name":"wallet","type":"http","namespaceId":"payments",
                 "listenerNode":"payment-wallet","handler":"{}","discovery":{"discoveryType":"nacos","serverList":"127.0.0.1:8848","props":"{}"}}
                """.getBytes(StandardCharsets.UTF_8));
        MockFilterChain chain = new MockFilterChain();
        new ClusterForwardFilter(transport, election, properties).doFilter(request, new MockHttpServletResponse(), chain);
        assertNull(chain.getRequest());
    }

    @ParameterizedTest
    @ValueSource(strings = {"nacos", "zookeeper", "etcd"})
    void restartRefreshesAndWatchesPersistedSelectorWithoutBootstrap(final String provider) throws Exception {
        persistSelector(provider);
        persistShippingProxy("shipping", provider);
        ShenyuInstanceRegisterRepository original = mock(ShenyuInstanceRegisterRepository.class);
        ShenyuInstanceRegisterRepository restarted = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories(provider, original);
        when(original.selectInstances(SERVICE)).thenReturn(List.of(new InstanceEntity(SERVICE, "127.0.0.1", 8080)));
        when(restarted.selectInstances(SERVICE)).thenReturn(List.of(new InstanceEntity(SERVICE, "127.0.0.1", 8081)));
        when(original.selectInstances("shipping")).thenReturn(List.of(new InstanceEntity("shipping", "127.0.0.1", 9090)));
        when(restarted.selectInstances("shipping")).thenReturn(List.of(new InstanceEntity("shipping", "127.0.0.1", 9091)));
        ApplicationContextRunner admin = standaloneAdmin();
        admin.run(context -> {
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            context.getBean(DiscoveryService.class).syncDataByNamespaceId(NAMESPACE);
            context.getBean(DiscoveryService.class).syncDataByNamespaceId("shipping");
            assertEquals(List.of("127.0.0.1:8080"), upstreams());
            assertEquals(List.of("127.0.0.1:9090"), shippingUpstreams());
        });

        // Bootstrap is disconnected. Only the database survives the first Admin context.
        repositoryLoader.stubRepositories(provider, restarted);
        admin.run(context -> {
            List<DiscoverySyncData> snapshots = new ArrayList<>();
            context.addApplicationListener(event -> {
                if (event instanceof DataChangedEvent change && change.getGroupKey() == ConfigGroupEnum.DISCOVER_UPSTREAM) {
                    snapshots.add((DiscoverySyncData) change.getSource().get(0));
                }
            });
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            assertEquals(List.of("127.0.0.1:8081"), upstreams());
            assertEquals(List.of("127.0.0.1:9091"), shippingUpstreams());
            context.getBean(DiscoveryService.class).syncDataByNamespaceId(NAMESPACE);
            context.getBean(DiscoveryService.class).syncDataByNamespaceId("shipping");
            ArgumentCaptor<ChangedEventListener> watch = ArgumentCaptor.forClass(ChangedEventListener.class);
            verify(restarted).watchInstances(eq(SERVICE), watch.capture());
            ArgumentCaptor<ChangedEventListener> shippingWatch = ArgumentCaptor.forClass(ChangedEventListener.class);
            verify(restarted).watchInstances(eq("shipping"), shippingWatch.capture());
            snapshots.clear();
            watch.getValue().onEvent("PAYMENT-WALLET", "{\"url\":\"127.0.0.1:8082\",\"weight\":50,\"status\":0}", ChangedEventListener.Event.ADDED);
            watch.getValue().onEvent("PAYMENT-WALLET", "{\"url\":\"127.0.0.1:8081\"}", ChangedEventListener.Event.DELETED);
            assertEquals(List.of("127.0.0.1:8082"), upstreams());
            assertEquals(2, snapshots.size());
            DiscoverySyncData latest = snapshots.get(1);
            assertEquals(NAMESPACE, latest.getNamespaceId());
            assertEquals("wallet-selector", latest.getSelectorId());
            assertEquals(upstreams(), latest.getUpstreamDataList().stream().map(DiscoveryUpstreamData::getUrl).toList());
            snapshots.clear();
            shippingWatch.getValue().onEvent("shipping", "{\"url\":\"127.0.0.1:9092\",\"weight\":50,\"status\":0}", ChangedEventListener.Event.ADDED);
            shippingWatch.getValue().onEvent("shipping", "{\"url\":\"127.0.0.1:9091\"}", ChangedEventListener.Event.DELETED);
            assertEquals(List.of("127.0.0.1:9092"), shippingUpstreams());
            assertEquals(List.of("127.0.0.1:8082"), upstreams());
            assertEquals(2, snapshots.size());
            assertEquals("shipping", snapshots.get(1).getNamespaceId());
            assertEquals("proxy", snapshots.get(1).getSelectorId());
            assertEquals(shippingUpstreams(), snapshots.get(1).getUpstreamDataList().stream().map(DiscoveryUpstreamData::getUrl).toList());
        });
        verify(original).close();
        verify(restarted).close();
    }

    @ParameterizedTest
    @ValueSource(strings = {"nacos", "zookeeper", "etcd"})
    void onlyTheCurrentOwnerReceivesEventsAcrossElections(final String provider) throws Exception {
        persistSelector(provider);
        ShenyuInstanceRegisterRepository first = repository(8080);
        ShenyuInstanceRegisterRepository next = repository(8081);
        ShenyuInstanceRegisterRepository reelected = repository(8082);
        repositoryLoader.stubRepositories(provider, first);
        ApplicationContextRunner admin = standaloneAdmin();
        admin.run(firstContext -> {
            DiscoveryService firstOwner = firstContext.getBean(DiscoveryService.class);
            final List<DiscoverySyncData> firstSnapshots = snapshots(firstContext);
            firstOwner.syncDataByNamespaceId(NAMESPACE);
            verifyNoInteractions(first);
            firstOwner.startEurekaDiscovery(false);
            firstOwner.startEurekaDiscovery(false);
            firstOwner.syncDataByNamespaceId(NAMESPACE);
            ArgumentCaptor<ChangedEventListener> firstWatch = ArgumentCaptor.forClass(ChangedEventListener.class);
            verify(first).watchInstances(eq(SERVICE), firstWatch.capture());
            firstOwner.stopEurekaDiscovery();
            verify(first).close();
            firstOwner.syncDataByNamespaceId(NAMESPACE);
            verifyNoInteractions(next);
            firstSnapshots.clear();
            repositoryLoader.stubRepositories(provider, next);
            admin.run(nextContext -> {
                DiscoveryService nextOwner = nextContext.getBean(DiscoveryService.class);
                List<DiscoverySyncData> nextSnapshots = snapshots(nextContext);
                nextOwner.startEurekaDiscovery(false);
                ArgumentCaptor<ChangedEventListener> nextWatch = ArgumentCaptor.forClass(ChangedEventListener.class);
                verify(next).watchInstances(eq(SERVICE), nextWatch.capture());
                nextSnapshots.clear();
                addInstance(firstWatch.getValue(), 9091);
                assertEquals(List.of("127.0.0.1:8081"), upstreams());
                assertEquals(List.of(), firstSnapshots);
                assertEquals(List.of(), nextSnapshots);
                nextOwner.stopEurekaDiscovery();
                verify(next).close();
                repositoryLoader.stubRepositories(provider, reelected);
                firstOwner.startEurekaDiscovery(false);
                firstSnapshots.clear();
                addInstance(firstWatch.getValue(), 9092);
                addInstance(nextWatch.getValue(), 9093);
                assertEquals(List.of("127.0.0.1:8082"), upstreams());
                assertEquals(List.of(), firstSnapshots);
                assertEquals(List.of(), nextSnapshots);
                ArgumentCaptor<ChangedEventListener> currentWatch = ArgumentCaptor.forClass(ChangedEventListener.class);
                verify(reelected).watchInstances(eq(SERVICE), currentWatch.capture());
                addInstance(currentWatch.getValue(), 8083);
                currentWatch.getValue().onEvent(SERVICE, "{\"url\":\"127.0.0.1:8082\"}", ChangedEventListener.Event.DELETED);
                assertEquals(List.of("127.0.0.1:8083"), upstreams());
                assertEquals(2, firstSnapshots.size());
                assertEquals(NAMESPACE, firstSnapshots.get(1).getNamespaceId());
                assertEquals("wallet-selector", firstSnapshots.get(1).getSelectorId());
                assertEquals(upstreams(), firstSnapshots.get(1).getUpstreamDataList().stream().map(DiscoveryUpstreamData::getUrl).toList());
                assertEquals(List.of(), nextSnapshots);
            });
        });
        verify(reelected).close();
    }

    @ParameterizedTest
    @ValueSource(strings = {"nacos", "zookeeper", "etcd"})
    void failedWatchDoesNotPreventRecoveryOfAnotherNamespace(final String provider) throws Exception {
        persistSelector(provider);
        persistShippingProxy("shipping", provider);
        ShenyuInstanceRegisterRepository repository = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories(provider, repository);
        doThrow(new ShenyuException("registry unavailable")).when(repository).watchInstances(eq(SERVICE), any());
        when(repository.selectInstances("shipping")).thenReturn(List.of(new InstanceEntity("shipping", "127.0.0.1", 9090)));
        standaloneAdmin().run(context -> {
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            verify(repository).watchInstances(eq(SERVICE), any());
            verify(repository).watchInstances(eq("shipping"), any());
            assertEquals(1, context.getBean("DefaultDiscoveryProcessor", DefaultDiscoveryProcessor.class).watchCount());
            assertEquals(List.of("127.0.0.1:9090"), jdbc.queryForList("SELECT upstream_url FROM discovery_upstream WHERE namespace_id = 'shipping'", String.class));
        });
        verify(repository).close();
    }

    private ShenyuInstanceRegisterRepository repository(final int port) {
        ShenyuInstanceRegisterRepository repository = mock(ShenyuInstanceRegisterRepository.class);
        when(repository.selectInstances(SERVICE)).thenReturn(List.of(new InstanceEntity(SERVICE, "127.0.0.1", port)));
        return repository;
    }

    private List<DiscoverySyncData> snapshots(final ConfigurableApplicationContext context) {
        List<DiscoverySyncData> snapshots = new ArrayList<>();
        context.addApplicationListener(event -> {
            if (event instanceof DataChangedEvent change && change.getGroupKey() == ConfigGroupEnum.DISCOVER_UPSTREAM) {
                snapshots.add((DiscoverySyncData) change.getSource().get(0));
            }
        });
        return snapshots;
    }

    private static void addInstance(final ChangedEventListener watch, final int port) {
        watch.onEvent(SERVICE, "{\"url\":\"127.0.0.1:" + port + "\",\"weight\":50,\"status\":0}", ChangedEventListener.Event.ADDED);
    }

    private void persistShippingProxy(final String namespace, final String provider) {
        jdbc.update("INSERT INTO discovery (id, discovery_name, discovery_level, plugin_name, namespace_id, discovery_type, server_list, props) "
                + "VALUES ('second', 'shipping', '1', 'tcp', ?, ?, '127.0.0.1:1234', '{}')", namespace, provider);
        jdbc.update("INSERT INTO proxy_selector (id, name, plugin_name, type, forward_port, namespace_id) VALUES ('proxy', 'shipping', 'tcp', 'tcp', 10000, ?)", namespace);
        jdbc.update("INSERT INTO discovery_handler (id, discovery_id, handler, listener_node) VALUES ('other', 'second', '{}', 'shipping')");
        jdbc.update("INSERT INTO discovery_rel (id, plugin_name, discovery_handler_id, proxy_selector_id) VALUES ('r2', 'tcp', 'other', 'proxy')");
    }

    private List<String> shippingUpstreams() {
        return jdbc.queryForList("SELECT upstream_url FROM discovery_upstream WHERE discovery_handler_id = 'other'", String.class);
    }

    private void persistSelector(final String provider) {
        new ResourceDatabasePopulator(new ClassPathResource("sql-script/h2/schema.sql")).execute(dataSource);
        jdbc.update("INSERT INTO discovery (id, discovery_name, discovery_level, plugin_name, namespace_id, discovery_type, server_list, props) "
                + "VALUES ('registry', 'payments', '1', 'divide', ?, ?, '127.0.0.1:1234', '{}')", NAMESPACE, provider);
        jdbc.update("INSERT INTO selector (id, plugin_id, selector_name, match_mode, selector_type, sort_code, enabled, logged, continued, match_restful, namespace_id) "
                + "VALUES ('wallet-selector', 'p', 'wallet', 0, 0, 0, 1, 0, 0, 0, ?)", NAMESPACE);
        jdbc.update("INSERT INTO discovery_handler (id, discovery_id, handler, listener_node) VALUES ('handler', 'registry', '{}', ?)", SERVICE);
        jdbc.update("INSERT INTO discovery_rel (id, plugin_name, discovery_handler_id, selector_id) VALUES ('rel', 'divide', 'handler', 'wallet-selector')");
    }

    private List<String> upstreams() {
        return jdbc.queryForList("SELECT upstream_url FROM discovery_upstream WHERE discovery_handler_id = 'handler' AND namespace_id = ?", String.class, NAMESPACE);
    }

    private ApplicationContextRunner standaloneAdmin() throws Exception {
        Configuration configuration = new Configuration();
        configuration.setMapUnderscoreToCamelCase(true);
        SqlSessionFactoryBean factory = new SqlSessionFactoryBean();
        factory.setDataSource(dataSource);
        factory.setConfiguration(configuration);
        factory.setMapperLocations(new ClassPathResource("mappers/discovery-sqlmap.xml"), new ClassPathResource("mappers/discovery-upstream-sqlmap.xml"),
                new ClassPathResource("mappers/discovery-handler-sqlmap.xml"), new ClassPathResource("mappers/selector-sqlmap.xml"),
                new ClassPathResource("mappers/proxy-selector-sqlmap.xml"), new ClassPathResource("mappers/discovery-rel-sqlmap.xml"));
        SqlSessionTemplate sessions = new SqlSessionTemplate(factory.getObject());
        return new ApplicationContextRunner().withUserConfiguration(StandaloneConfiguration.class, DiscoveryConfiguration.class, DiscoveryServiceImpl.class, Transactions.class)
                .withBean(DataSourceTransactionManager.class, () -> new DataSourceTransactionManager(dataSource))
                .withBean(DiscoveryMapper.class, () -> sessions.getMapper(DiscoveryMapper.class))
                .withBean(DiscoveryUpstreamMapper.class, () -> sessions.getMapper(DiscoveryUpstreamMapper.class))
                .withBean(DiscoveryHandlerMapper.class, () -> sessions.getMapper(DiscoveryHandlerMapper.class))
                .withBean(SelectorMapper.class, () -> sessions.getMapper(SelectorMapper.class))
                .withBean(ProxySelectorMapper.class, () -> sessions.getMapper(ProxySelectorMapper.class))
                .withBean(DiscoveryRelMapper.class, () -> sessions.getMapper(DiscoveryRelMapper.class))
                .withBean(PluginMapper.class, () -> mock(PluginMapper.class))
                .withBean(RegistrationFencingGuard.class, () -> mock(RegistrationFencingGuard.class))
                .withBean(UpstreamCheckService.class, () -> mock(UpstreamCheckService.class))
                .withBean(InstanceCheckService.class, () -> mock(InstanceCheckService.class))
                .withBean(ScaleLifecycleService.class, () -> mock(ScaleLifecycleService.class))
                .withBean(LoadServiceDocEntry.class, () -> mock(LoadServiceDocEntry.class));
    }

    @EnableTransactionManagement
    static class Transactions {
    }
}
