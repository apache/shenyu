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
import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.mapper.DiscoveryHandlerMapper;
import org.apache.shenyu.admin.mapper.DiscoveryMapper;
import org.apache.shenyu.admin.mapper.DiscoveryRelMapper;
import org.apache.shenyu.admin.mapper.DiscoveryUpstreamMapper;
import org.apache.shenyu.admin.mapper.PluginMapper;
import org.apache.shenyu.admin.mapper.ProxySelectorMapper;
import org.apache.shenyu.admin.mapper.SelectorMapper;
import org.apache.shenyu.admin.mode.ShenyuRunningModeService;
import org.apache.shenyu.admin.scale.scaler.ScaleLifecycleService;
import org.apache.shenyu.admin.service.DiscoveryService;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingGuard;
import org.apache.shenyu.admin.service.impl.DiscoveryServiceImpl;
import org.apache.shenyu.admin.service.impl.InstanceCheckService;
import org.apache.shenyu.admin.service.impl.UpstreamCheckService;
import org.apache.shenyu.admin.service.manager.LoadServiceDocEntry;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.exception.ShenyuException;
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
import org.springframework.core.io.ClassPathResource;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.jdbc.datasource.DataSourceTransactionManager;
import org.springframework.jdbc.datasource.DriverManagerDataSource;
import org.springframework.jdbc.datasource.init.ResourceDatabasePopulator;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.transaction.annotation.EnableTransactionManagement;
import org.springframework.transaction.support.TransactionSynchronization;
import org.springframework.transaction.support.TransactionSynchronizationManager;
import org.springframework.transaction.support.TransactionTemplate;

import java.util.ArrayList;
import java.util.List;
import java.util.UUID;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

class EurekaDiscoveryRecoveryTest {

    private static final String SERVICE = "payment-wallet";

    private static final String NAMESPACE = "payments";

    @RegisterExtension
    private final DiscoveryRepositoryLoaderExtension repositoryLoader = new DiscoveryRepositoryLoaderExtension();

    private final DriverManagerDataSource dataSource = new DriverManagerDataSource(
            "jdbc:h2:mem:eureka-restart-" + UUID.randomUUID() + ";MODE=MySQL;DB_CLOSE_DELAY=-1", "sa", "");

    private final JdbcTemplate jdbc = new JdbcTemplate(dataSource);

    @AfterEach
    void closeDatabase() {
        jdbc.execute("SHUTDOWN");
    }

    @Test
    void restartRefreshesAndWatchesPersistedSelectorWithoutBootstrap() throws Exception {
        persistSelector();
        ShenyuInstanceRegisterRepository original = mock(ShenyuInstanceRegisterRepository.class);
        ShenyuInstanceRegisterRepository restarted = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("eureka", original, restarted);
        when(original.selectInstances(SERVICE)).thenReturn(List.of(new InstanceEntity(SERVICE, "127.0.0.1", 8080)));
        when(restarted.selectInstances(SERVICE)).thenReturn(List.of(new InstanceEntity(SERVICE, "127.0.0.1", 8081)));
        ApplicationContextRunner admin = standaloneAdmin();
        admin.run(context -> {
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            context.getBean(DiscoveryService.class).syncDataByNamespaceId(NAMESPACE);
            assertEquals(List.of("127.0.0.1:8080"), upstreams());
        });

        // Bootstrap is disconnected. Only the database survives the first Admin context.
        admin.run(context -> {
            List<DiscoverySyncData> snapshots = new ArrayList<>();
            context.addApplicationListener(event -> {
                if (event instanceof DataChangedEvent change && change.getGroupKey() == ConfigGroupEnum.DISCOVER_UPSTREAM) {
                    snapshots.add((DiscoverySyncData) change.getSource().get(0));
                }
            });
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            assertEquals(List.of("127.0.0.1:8081"), upstreams());
            ArgumentCaptor<ChangedEventListener> watch = ArgumentCaptor.forClass(ChangedEventListener.class);
            verify(restarted).watchInstances(eq(SERVICE), watch.capture());
            snapshots.clear();
            watch.getValue().onEvent("PAYMENT-WALLET", "{\"url\":\"127.0.0.1:8082\",\"weight\":50,\"status\":0}", ChangedEventListener.Event.ADDED);
            watch.getValue().onEvent("PAYMENT-WALLET", "{\"url\":\"127.0.0.1:8081\"}", ChangedEventListener.Event.DELETED);
            assertEquals(List.of("127.0.0.1:8082"), upstreams());
            assertEquals(2, snapshots.size());
            DiscoverySyncData latest = snapshots.get(1);
            assertEquals(NAMESPACE, latest.getNamespaceId());
            assertEquals("wallet-selector", latest.getSelectorId());
            assertEquals(upstreams(), latest.getUpstreamDataList().stream().map(DiscoveryUpstreamData::getUrl).toList());
        });
        verify(original).close();
        verify(restarted).close();
    }

    @Test
    void onlyTheCurrentOwnerReceivesEventsAcrossElections() throws Exception {
        persistSelector();
        ShenyuInstanceRegisterRepository first = mock(ShenyuInstanceRegisterRepository.class);
        ShenyuInstanceRegisterRepository next = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("eureka", first, next);
        standaloneAdmin().run(context -> {
            DiscoveryService service = context.getBean(DiscoveryService.class);
            service.syncDataByNamespaceId(NAMESPACE);
            verifyNoInteractions(first);
            service.startEurekaDiscovery(false);
            service.startEurekaDiscovery(false);
            service.syncDataByNamespaceId(NAMESPACE);
            ArgumentCaptor<ChangedEventListener> watch = ArgumentCaptor.forClass(ChangedEventListener.class);
            verify(first).watchInstances(eq(SERVICE), watch.capture());
            service.stopEurekaDiscovery();
            verify(first).close();
            service.syncDataByNamespaceId(NAMESPACE);
            verifyNoInteractions(next);
            service.startEurekaDiscovery(false);
            verify(next).watchInstances(eq(SERVICE), any());
            watch.getValue().onEvent(SERVICE, "{\"url\":\"127.0.0.1:8083\",\"weight\":50,\"status\":0}", ChangedEventListener.Event.ADDED);
            assertEquals(List.of(), upstreams());
        });
        verify(next).close();
    }

    @Test
    void failedWatchDoesNotPreventRecoveryOfAnotherNamespace() throws Exception {
        persistSelector();
        persistShippingProxy("shipping");
        ShenyuInstanceRegisterRepository provider = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("eureka", provider);
        doThrow(new ShenyuException("registry unavailable")).when(provider).watchInstances(eq(SERVICE), any());
        when(provider.selectInstances("shipping")).thenReturn(List.of(new InstanceEntity("shipping", "127.0.0.1", 9090)));
        standaloneAdmin().run(context -> {
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            verify(provider).watchInstances(eq(SERVICE), any());
            verify(provider).watchInstances(eq("shipping"), any());
            assertEquals(1, context.getBean(APDiscoveryProcessor.class).watchCount());
            assertEquals(List.of("127.0.0.1:9090"), jdbc.queryForList("SELECT upstream_url FROM discovery_upstream WHERE namespace_id = 'shipping'", String.class));
        });
    }

    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    void namespaceSyncCommitsHealthySelectorAndRetriesOnlyFailedDiscovery(final boolean failInit) throws Exception {
        persistSelector();
        ShenyuInstanceRegisterRepository healthy = mock(ShenyuInstanceRegisterRepository.class);
        ShenyuInstanceRegisterRepository shipping = mock(ShenyuInstanceRegisterRepository.class);
        when(healthy.selectInstances(SERVICE)).thenReturn(List.of(new InstanceEntity(SERVICE, "127.0.0.1", 8080)),
                List.of(new InstanceEntity(SERVICE, "127.0.0.1", 8081)));
        when(shipping.selectInstances("shipping")).thenReturn(List.of(new InstanceEntity("shipping", "127.0.0.1", 9091)));
        ShenyuInstanceRegisterRepository failed = mock(ShenyuInstanceRegisterRepository.class);
        if (failInit) {
            repositoryLoader.stubRepositories("eureka", healthy, failed, shipping);
            doThrow(new ShenyuException("client unavailable")).when(failed).init(any());
        } else {
            repositoryLoader.stubRepositories("eureka", healthy, shipping);
            doThrow(new ShenyuException("watch unavailable")).doNothing().when(shipping).watchInstances(eq("shipping"), any());
        }
        standaloneAdmin().run(context -> {
            DiscoveryService service = context.getBean(DiscoveryService.class);
            service.startEurekaDiscovery(false);
            persistShippingProxy(NAMESPACE);
            jdbc.update("INSERT INTO discovery_upstream (id, discovery_handler_id, namespace_id, upstream_url, upstream_status, weight) "
                    + "VALUES ('stored', 'other', ?, '127.0.0.1:9090', 0, 50)", NAMESPACE);
            service.syncDataByNamespaceId(NAMESPACE);
            assertEquals(List.of("127.0.0.1:8081"), upstreams());
            assertEquals(List.of("127.0.0.1:9090"), shippingUpstreams());
            if (failInit) {
                verify(failed).close();
            }
            DiscoverySyncRetryer retryer = (DiscoverySyncRetryer) ReflectionTestUtils.getField(service, "syncRetryer");
            retryer.retry();
            assertEquals(List.of("127.0.0.1:9091"), shippingUpstreams());
            assertEquals(2, context.getBean(APDiscoveryProcessor.class).watchCount());
            retryer.retry();
            verify(healthy, times(2)).selectInstances(SERVICE);
            verify(shipping).selectInstances("shipping");
        });
    }

    @Test
    void fullSyncSkipsMalformedEurekaPropertiesUntilConfigurationIsFixed() throws Exception {
        persistSelector();
        ShenyuInstanceRegisterRepository provider = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("eureka", provider);
        when(provider.selectInstances(SERVICE)).thenReturn(List.of(new InstanceEntity(SERVICE, "127.0.0.1", 8081)));
        standaloneAdmin().run(context -> {
            DiscoveryService service = context.getBean(DiscoveryService.class);
            service.startEurekaDiscovery(false);
            persistShippingProxy(NAMESPACE);
            jdbc.update("UPDATE discovery SET props = 'invalid' WHERE id = 'second'");
            service.syncData();
            verify(provider, times(2)).selectInstances(SERVICE);
            jdbc.update("UPDATE discovery SET props = '{}' WHERE id = 'second'");
            DiscoverySyncRetryer retryer = (DiscoverySyncRetryer) ReflectionTestUtils.getField(service, "syncRetryer");
            retryer.retry();
            assertEquals(1, context.getBean(APDiscoveryProcessor.class).watchCount());
            service.syncData();
            verify(provider).watchInstances(eq("shipping"), any());
        });
    }

    @ParameterizedTest
    @ValueSource(strings = {"stay", "stopped", "reacquired"})
    void delayedJoinMustRespectCurrentOwner(final String state) throws Exception {
        persistSelector();
        final String url = "127.0.0.1:8080";
        final String raw = "{\"url\":\"127.0.0.1:8080\",\"weight\":50,\"status\":0}";
        final ShenyuInstanceRegisterRepository first = mock(ShenyuInstanceRegisterRepository.class);
        final ShenyuInstanceRegisterRepository next = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("eureka", first, next);
        when(first.selectInstances(SERVICE)).thenReturn(List.of(new InstanceEntity(SERVICE, "127.0.0.1", 8080)));
        when(next.selectInstances(SERVICE)).thenReturn(List.of(new InstanceEntity(SERVICE, "127.0.0.1", 8080)));
        standaloneAdmin().run(context -> {
            final DiscoveryService service = context.getBean(DiscoveryService.class);
            service.startEurekaDiscovery(false);
            final ArgumentCaptor<ChangedEventListener> watch = ArgumentCaptor.forClass(ChangedEventListener.class);
            verify(first).watchInstances(eq(SERVICE), watch.capture());
            watch.getValue().onEvent(SERVICE, raw, ChangedEventListener.Event.ADDED);
            final List<List<String>> snapshots = new CopyOnWriteArrayList<>();
            context.addApplicationListener(event -> {
                if (event instanceof DataChangedEvent change && change.getGroupKey() == ConfigGroupEnum.DISCOVER_UPSTREAM) {
                    DiscoverySyncData data = (DiscoverySyncData) change.getSource().get(0);
                    if ("second-selector".equals(data.getSelectorId())) {
                        snapshots.add(data.getUpstreamDataList().stream().map(DiscoveryUpstreamData::getUrl).toList());
                    }
                }
            });
            final CompletableFuture<Void> committed = new CompletableFuture<>();
            final CompletableFuture<Void> resume = new CompletableFuture<>();
            final TransactionTemplate tx = new TransactionTemplate(context.getBean(DataSourceTransactionManager.class));
            final CompletableFuture<Void> join = CompletableFuture.runAsync(() -> tx.executeWithoutResult(status -> {
                // runs before the join reconciliation and holds it back until the owner has changed
                TransactionSynchronizationManager.registerSynchronization(new TransactionSynchronization() {
                    @Override
                    public int getOrder() {
                        return -1;
                    }

                    @Override
                    public void afterCommit() {
                        committed.complete(null);
                        resume.orTimeout(20, TimeUnit.SECONDS).join();
                    }
                });
                persistSecondSelector();
                service.syncDataByNamespaceId(NAMESPACE);
            }));
            try {
                CompletableFuture.anyOf(committed, join).get(20, TimeUnit.SECONDS);
                assertEquals(List.of(url), shippingUpstreams());
                watch.getValue().onEvent(SERVICE, raw, ChangedEventListener.Event.DELETED);
                assertEquals(List.of(), shippingUpstreams());
                if ("stay".equals(state)) {
                    watch.getValue().onEvent(SERVICE, raw, ChangedEventListener.Event.ADDED);
                } else {
                    service.stopEurekaDiscovery();
                    if ("reacquired".equals(state)) {
                        service.startEurekaDiscovery(false);
                        verify(next).watchInstances(eq(SERVICE), any());
                    }
                }
                final List<String> expected = "stopped".equals(state) ? List.of() : List.of(url);
                assertEquals(expected, upstreams());
                assertEquals(expected, shippingUpstreams());
                snapshots.clear();
                resume.complete(null);
                join.get(20, TimeUnit.SECONDS);
                assertEquals(expected, upstreams());
                assertEquals(expected, shippingUpstreams(), "A retired watch must not delete an endpoint restored by its replacement");
                assertEquals(List.of(), snapshots);
            } finally {
                resume.complete(null);
            }
        });
    }

    private void persistSecondSelector() {
        jdbc.update("INSERT INTO selector (id, plugin_id, selector_name, match_mode, selector_type, sort_code, enabled, logged, continued, match_restful, namespace_id) "
                + "VALUES ('second-selector', 'p', 'other-wallet', 0, 0, 0, 1, 0, 0, 0, ?)", NAMESPACE);
        jdbc.update("INSERT INTO discovery_handler (id, discovery_id, handler, listener_node) VALUES ('other', 'registry', '{}', ?)", SERVICE);
        jdbc.update("INSERT INTO discovery_rel (id, plugin_name, discovery_handler_id, selector_id) VALUES ('r2', 'divide', 'other', 'second-selector')");
    }

    private void persistShippingProxy(final String namespace) {
        jdbc.update("INSERT INTO discovery (id, discovery_name, discovery_level, plugin_name, namespace_id, discovery_type, server_list, props) "
                + "VALUES ('second', 'shipping', '1', 'tcp', ?, 'eureka', 'http://localhost:8761/eureka/', '{}')", namespace);
        jdbc.update("INSERT INTO proxy_selector (id, name, plugin_name, type, forward_port, namespace_id) VALUES ('proxy', 'shipping', 'tcp', 'tcp', 10000, ?)", namespace);
        jdbc.update("INSERT INTO discovery_handler (id, discovery_id, handler, listener_node) VALUES ('other', 'second', '{}', 'shipping')");
        jdbc.update("INSERT INTO discovery_rel (id, plugin_name, discovery_handler_id, proxy_selector_id) VALUES ('r2', 'tcp', 'other', 'proxy')");
    }

    private List<String> shippingUpstreams() {
        return jdbc.queryForList("SELECT upstream_url FROM discovery_upstream WHERE discovery_handler_id = 'other'", String.class);
    }

    private void persistSelector() {
        new ResourceDatabasePopulator(new ClassPathResource("sql-script/h2/schema.sql")).execute(dataSource);
        jdbc.update("INSERT INTO discovery (id, discovery_name, discovery_level, plugin_name, namespace_id, discovery_type, server_list, props) "
                + "VALUES ('registry', 'payments', '1', 'divide', ?, 'eureka', 'http://localhost:8761/eureka/', '{}')", NAMESPACE);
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
                new ClassPathResource("mappers/proxy-selector-sqlmap.xml"));
        SqlSessionTemplate sessions = new SqlSessionTemplate(factory.getObject());
        return new ApplicationContextRunner().withUserConfiguration(StandaloneConfiguration.class, DiscoveryConfiguration.class, DiscoveryServiceImpl.class, Transactions.class)
                .withBean(DataSourceTransactionManager.class, () -> new DataSourceTransactionManager(dataSource))
                .withBean(DiscoveryMapper.class, () -> sessions.getMapper(DiscoveryMapper.class))
                .withBean(DiscoveryUpstreamMapper.class, () -> sessions.getMapper(DiscoveryUpstreamMapper.class))
                .withBean(DiscoveryHandlerMapper.class, () -> sessions.getMapper(DiscoveryHandlerMapper.class))
                .withBean(SelectorMapper.class, () -> sessions.getMapper(SelectorMapper.class))
                .withBean(ProxySelectorMapper.class, () -> sessions.getMapper(ProxySelectorMapper.class))
                .withBean(DiscoveryRelMapper.class, () -> mock(DiscoveryRelMapper.class))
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
