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
import org.springframework.transaction.annotation.EnableTransactionManagement;

import java.util.ArrayList;
import java.util.List;
import java.util.UUID;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * The recovery of the persisted discovery subscriptions of the non-Eureka registries.
 *
 * <p>An Admin that restarts keeps its selectors in the database, but the watches of the
 * registry are gone, and the upstreams of the selectors keep the address that the
 * registry no longer serves. The Admin has to restore the watches of the persisted
 * discoveries when it starts, so that the gateways receive the changes of the instances
 * again.</p>
 *
 * <p>The test drives the real standalone start of the Admin with two independent Spring
 * contexts that share one database, and it stubs the registry SPI, so the registry
 * protocol itself is not exercised here.</p>
 */
class PersistedDiscoveryRestartRecoveryTest {

    private static final String SERVICE = "payment-wallet";

    private static final String NAMESPACE = "payments";

    private static final String SELECTOR_ID = "wallet-selector";

    private static final String HANDLER_ID = "handler";

    @RegisterExtension
    private final DiscoveryRepositoryLoaderExtension repositoryLoader = new DiscoveryRepositoryLoaderExtension();

    private final DriverManagerDataSource dataSource = new DriverManagerDataSource(
            "jdbc:h2:mem:discovery-restart-" + UUID.randomUUID() + ";MODE=MySQL;DB_CLOSE_DELAY=-1", "sa", "");

    private final JdbcTemplate jdbc = new JdbcTemplate(dataSource);

    @AfterEach
    void closeDatabase() {
        jdbc.execute("SHUTDOWN");
    }

    /**
     * The Admin restores the watch of a persisted discovery when it starts.
     *
     * <p>The first context persists the selector and the upstream of the registry. The
     * second context starts against the same database with a registry that serves a
     * different address, and it has to restore the watch and the upstream without any
     * manual synchronization.</p>
     */
    @ParameterizedTest
    @ValueSource(strings = {"nacos", "zookeeper", "etcd"})
    void theAdminRestoresThePersistedWatchWhenItStarts(final String provider) throws Exception {
        persistSelector(provider);
        ShenyuInstanceRegisterRepository original = mock(ShenyuInstanceRegisterRepository.class);
        ShenyuInstanceRegisterRepository restarted = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories(provider, original, restarted);
        when(original.selectInstances(SERVICE)).thenReturn(List.of(new InstanceEntity(SERVICE, "127.0.0.1", 8080)));
        when(restarted.selectInstances(SERVICE)).thenReturn(List.of(new InstanceEntity(SERVICE, "127.0.0.1", 8081)));

        ApplicationContextRunner admin = standaloneAdmin();
        admin.run(context -> {
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            context.getBean(DiscoveryService.class).syncDataByNamespaceId(NAMESPACE);
            assertEquals(List.of("127.0.0.1:8080"), upstreams());
        });

        // The Bootstrap is disconnected, only the database survives the first Admin context.
        admin.run(context -> {
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            assertEquals(List.of("127.0.0.1:8081"), upstreams(),
                    () -> provider + " must restore the persisted watch on startup");
            ArgumentCaptor<ChangedEventListener> watch = ArgumentCaptor.forClass(ChangedEventListener.class);
            verify(restarted).watchInstances(eq(SERVICE), watch.capture());
        });
        verify(original).close();
        verify(restarted).close();
    }

    /**
     * The restored watch receives the changes of the instances of the registry.
     *
     * <p>The recovery has to restore more than the upstream of the selector, because a
     * watch that does not receive the changes of the registry leaves the gateway with
     * the address that the registry no longer serves.</p>
     */
    @ParameterizedTest
    @ValueSource(strings = {"nacos", "zookeeper", "etcd"})
    void theRestoredWatchReceivesTheChangesOfTheRegistry(final String provider) throws Exception {
        persistSelector(provider);
        ShenyuInstanceRegisterRepository original = mock(ShenyuInstanceRegisterRepository.class);
        ShenyuInstanceRegisterRepository restarted = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories(provider, original, restarted);
        when(original.selectInstances(SERVICE)).thenReturn(List.of(new InstanceEntity(SERVICE, "127.0.0.1", 8080)));
        when(restarted.selectInstances(SERVICE)).thenReturn(List.of(new InstanceEntity(SERVICE, "127.0.0.1", 8081)));

        ApplicationContextRunner admin = standaloneAdmin();
        admin.run(context -> {
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            context.getBean(DiscoveryService.class).syncDataByNamespaceId(NAMESPACE);
        });

        admin.run(context -> {
            List<DiscoverySyncData> snapshots = new ArrayList<>();
            context.addApplicationListener(event -> {
                if (event instanceof DataChangedEvent change && change.getGroupKey() == ConfigGroupEnum.DISCOVER_UPSTREAM) {
                    snapshots.add((DiscoverySyncData) change.getSource().get(0));
                }
            });
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            ArgumentCaptor<ChangedEventListener> watch = ArgumentCaptor.forClass(ChangedEventListener.class);
            verify(restarted).watchInstances(eq(SERVICE), watch.capture());
            snapshots.clear();
            watch.getValue().onEvent(SERVICE, "{\"url\":\"127.0.0.1:8082\",\"weight\":50,\"status\":0}", ChangedEventListener.Event.ADDED);
            watch.getValue().onEvent(SERVICE, "{\"url\":\"127.0.0.1:8081\"}", ChangedEventListener.Event.DELETED);
            assertEquals(List.of("127.0.0.1:8082"), upstreams());
            assertEquals(2, snapshots.size());
            DiscoverySyncData latest = snapshots.get(1);
            assertEquals(NAMESPACE, latest.getNamespaceId());
            assertEquals(SELECTOR_ID, latest.getSelectorId());
            assertEquals(upstreams(), latest.getUpstreamDataList().stream().map(DiscoveryUpstreamData::getUrl).toList());
        });
    }

    /**
     * The recovery restores each namespace on its own.
     *
     * <p>The recovery scans the persisted discoveries, and every discovery has its own
     * service names, so the recovery of one namespace must not subscribe the service of
     * another namespace.</p>
     */
    @ParameterizedTest
    @ValueSource(strings = {"nacos", "zookeeper", "etcd"})
    void theRecoveryRestoresEachNamespaceOnItsOwn(final String provider) throws Exception {
        persistSelector(provider);
        persistShippingProxy(provider, "shipping");
        // Each Admin context creates one repository per discovery, so the two contexts
        // consume the stubs in that order.
        ShenyuInstanceRegisterRepository original = mock(ShenyuInstanceRegisterRepository.class);
        ShenyuInstanceRegisterRepository restarted = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories(provider, original, original, restarted, restarted);
        when(original.selectInstances(SERVICE)).thenReturn(List.of(new InstanceEntity(SERVICE, "127.0.0.1", 8080)));
        when(original.selectInstances("shipping")).thenReturn(List.of(new InstanceEntity("shipping", "127.0.0.1", 9090)));
        when(restarted.selectInstances(SERVICE)).thenReturn(List.of(new InstanceEntity(SERVICE, "127.0.0.1", 8081)));
        when(restarted.selectInstances("shipping")).thenReturn(List.of(new InstanceEntity("shipping", "127.0.0.1", 9091)));

        ApplicationContextRunner admin = standaloneAdmin();
        admin.run(context -> {
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            context.getBean(DiscoveryService.class).syncDataByNamespaceId(NAMESPACE);
            context.getBean(DiscoveryService.class).syncDataByNamespaceId("shipping");
        });

        admin.run(context -> {
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            verify(restarted).watchInstances(eq(SERVICE), any());
            verify(restarted).watchInstances(eq("shipping"), any());
            assertEquals(List.of("127.0.0.1:8081"), upstreams());
        });
    }

    /**
     * A discovery that cannot be reached does not stop the recovery of the others.
     *
     * <p>A registry that is temporarily unavailable must not take the recovered
     * discoveries of the other registries with it.</p>
     */
    @ParameterizedTest
    @ValueSource(strings = {"nacos", "zookeeper", "etcd"})
    void aFailedDiscoveryDoesNotStopTheRecoveryOfTheOthers(final String provider) throws Exception {
        persistSelector(provider);
        persistShippingProxy(provider, "shipping");
        ShenyuInstanceRegisterRepository failing = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories(provider, failing, failing);
        doThrow(new ShenyuException("registry unavailable")).when(failing).watchInstances(eq(SERVICE), any());
        when(failing.selectInstances(SERVICE)).thenReturn(List.of(new InstanceEntity(SERVICE, "127.0.0.1", 8081)));
        when(failing.selectInstances("shipping")).thenReturn(List.of(new InstanceEntity("shipping", "127.0.0.1", 9091)));

        standaloneAdmin().run(context -> {
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            verify(failing).watchInstances(eq(SERVICE), any());
            verify(failing).watchInstances(eq("shipping"), any());
        });
    }

    /**
     * The recovery of the standalone Admin does not repeat the watch.
     *
     * <p>An Admin that starts twice, or that recovers and is then synchronized
     * manually, must keep a single watch of a service.</p>
     */
    @ParameterizedTest
    @ValueSource(strings = {"nacos", "zookeeper", "etcd"})
    void theStandaloneRecoveryKeepsASingleWatch(final String provider) throws Exception {
        persistSelector(provider);
        ShenyuInstanceRegisterRepository original = mock(ShenyuInstanceRegisterRepository.class);
        ShenyuInstanceRegisterRepository restarted = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories(provider, original, restarted);
        when(original.selectInstances(SERVICE)).thenReturn(List.of(new InstanceEntity(SERVICE, "127.0.0.1", 8080)));
        when(restarted.selectInstances(SERVICE)).thenReturn(List.of(new InstanceEntity(SERVICE, "127.0.0.1", 8081)));

        ApplicationContextRunner admin = standaloneAdmin();
        admin.run(context -> {
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            context.getBean(DiscoveryService.class).syncDataByNamespaceId(NAMESPACE);
        });

        admin.run(context -> {
            DiscoveryService service = context.getBean(DiscoveryService.class);
            service.startEurekaDiscovery(false);
            service.startEurekaDiscovery(false);
            service.syncDataByNamespaceId(NAMESPACE);
            verify(restarted, times(1)).watchInstances(eq(SERVICE), any());
        });
    }

    private void persistSelector(final String provider) {
        new ResourceDatabasePopulator(new ClassPathResource("sql-script/h2/schema.sql")).execute(dataSource);
        jdbc.update("INSERT INTO discovery (id, discovery_name, discovery_level, plugin_name, namespace_id, discovery_type, server_list, props) "
                + "VALUES ('registry', 'payments', '1', 'divide', ?, ?, ?, '{}')", NAMESPACE, provider, serverList(provider));
        jdbc.update("INSERT INTO selector (id, plugin_id, selector_name, match_mode, selector_type, sort_code, enabled, logged, continued, match_restful, namespace_id) "
                + "VALUES (?, 'p', 'wallet', 0, 0, 0, 1, 0, 0, 0, ?)", SELECTOR_ID, NAMESPACE);
        jdbc.update("INSERT INTO discovery_handler (id, discovery_id, handler, listener_node) VALUES (?, 'registry', '{}', ?)", HANDLER_ID, SERVICE);
        jdbc.update("INSERT INTO discovery_rel (id, plugin_name, discovery_handler_id, selector_id) VALUES ('rel', 'divide', ?, ?)", HANDLER_ID, SELECTOR_ID);
    }

    private void persistShippingProxy(final String provider, final String namespace) {
        jdbc.update("INSERT INTO discovery (id, discovery_name, discovery_level, plugin_name, namespace_id, discovery_type, server_list, props) "
                + "VALUES ('second', 'shipping', '1', 'tcp', ?, ?, ?, '{}')", namespace, provider, serverList(provider));
        jdbc.update("INSERT INTO proxy_selector (id, name, plugin_name, type, forward_port, namespace_id) VALUES ('proxy', 'shipping', 'tcp', 'tcp', 10000, ?)", namespace);
        jdbc.update("INSERT INTO discovery_handler (id, discovery_id, handler, listener_node) VALUES ('other', 'second', '{}', 'shipping')");
        jdbc.update("INSERT INTO discovery_rel (id, plugin_name, discovery_handler_id, proxy_selector_id) VALUES ('r2', 'tcp', 'other', 'proxy')");
    }

    private String serverList(final String provider) {
        return switch (provider) {
            case "nacos" -> "127.0.0.1:8848";
            case "zookeeper" -> "127.0.0.1:2181";
            default -> "http://127.0.0.1:2379";
        };
    }

    private List<String> upstreams() {
        return jdbc.queryForList("SELECT upstream_url FROM discovery_upstream WHERE discovery_handler_id = ? AND namespace_id = ?",
                String.class, HANDLER_ID, NAMESPACE);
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
