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
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.condition.EnabledIfSystemProperty;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mybatis.spring.SqlSessionFactoryBean;
import org.mybatis.spring.SqlSessionTemplate;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.core.io.ClassPathResource;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.jdbc.datasource.DataSourceTransactionManager;
import org.springframework.jdbc.datasource.DriverManagerDataSource;
import org.springframework.jdbc.datasource.init.ResourceDatabasePopulator;
import org.springframework.transaction.annotation.EnableTransactionManagement;

import java.time.Duration;
import java.util.List;
import java.util.UUID;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.Mockito.mock;

/**
 * The recovery of the persisted subscriptions against real registries.
 *
 * <p>Requires isolated local Nacos, ZooKeeper and etcd servers.</p>
 */
@EnabledIfSystemProperty(named = "shenyu.discovery.live-test", matches = "true")
class LivePersistedDiscoveryRecoveryTest {

    private static final String NAMESPACE = "payments";

    private static final Duration WAIT = Duration.ofSeconds(15);

    private final String service = "payment-wallet-" + UUID.randomUUID();

    private final DriverManagerDataSource dataSource = new DriverManagerDataSource(
            "jdbc:h2:mem:registry-recovery-" + UUID.randomUUID() + ";MODE=MySQL;DB_CLOSE_DELAY=-1", "sa", "");

    private final JdbcTemplate jdbc = new JdbcTemplate(dataSource);

    @AfterEach
    void tearDown() {
        jdbc.execute("SHUTDOWN");
    }

    /**
     * A fresh Admin refreshes an old persisted upstream and observes live additions and deletions.
     */
    @ParameterizedTest(name = "{0}")
    @ValueSource(strings = {"nacos", "zookeeper", "etcd"})
    void restartRefreshesPersistedUpstreamsAndRestoresWatch(final String provider) throws Exception {
        try (LiveDiscoveryRegistry registry = LiveDiscoveryRegistry.open(provider, service)) {
            persistSelector(provider, registry);
            verifyRestartAndWatch(registry);
        }
    }

    private void verifyRestartAndWatch(final LiveDiscoveryRegistry registry) throws Exception {
        registry.add().run(8080);
        awaitRegistry(registry, 8080);

        ApplicationContextRunner admin = standaloneAdmin();
        admin.run(context -> {
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            context.getBean(DiscoveryService.class).syncDataByNamespaceId(NAMESPACE);
            awaitUpstreams("initial sync", "127.0.0.1:8080");
            context.getBean(ShenyuRunningModeService.class).shutdown();
        });

        registry.remove().run(8080);
        registry.add().run(8081);
        awaitRegistry(registry, 8081);
        assertEquals(List.of("127.0.0.1:8080"), upstreams(), "database must retain the old address while Admin is offline");

        admin.run(context -> {
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            awaitUpstreams("restart without manual sync", "127.0.0.1:8081");
            registry.add().run(8082);
            awaitRegistry(registry, 8081, 8082);
            awaitUpstreams("live addition", "127.0.0.1:8081", "127.0.0.1:8082");

            context.getBean(DiscoveryService.class).syncDataByNamespaceId(NAMESPACE);
            context.getBean(DiscoveryService.class).syncDataByNamespaceId(NAMESPACE);
            registry.remove().run(8081);
            awaitRegistry(registry, 8082);
            awaitUpstreams("live deletion", "127.0.0.1:8082");
            context.getBean(ShenyuRunningModeService.class).shutdown();
        });
    }

    private void awaitRegistry(final LiveDiscoveryRegistry registry, final Integer... ports) {
        await("registry state").atMost(WAIT).untilAsserted(() -> assertEquals(List.of(ports), registry.read().get()));
    }

    private void awaitUpstreams(final String stage, final String... addresses) {
        await(stage).atMost(WAIT).untilAsserted(() -> assertEquals(List.of(addresses), upstreams(), stage));
    }

    private void persistSelector(final String provider, final LiveDiscoveryRegistry registry) {
        new ResourceDatabasePopulator(new ClassPathResource("sql-script/h2/schema.sql")).execute(dataSource);
        jdbc.update("INSERT INTO discovery (id, discovery_name, discovery_level, plugin_name, namespace_id, discovery_type, server_list, props) "
                + "VALUES ('registry', 'payments', '1', 'divide', ?, ?, ?, ?)", NAMESPACE, provider, registry.address(), registry.props());
        jdbc.update("INSERT INTO selector (id, plugin_id, selector_name, match_mode, selector_type, sort_code, enabled, logged, continued, match_restful, namespace_id) "
                + "VALUES ('wallet-selector', 'p', 'wallet', 0, 0, 0, 1, 0, 0, 0, ?)", NAMESPACE);
        jdbc.update("INSERT INTO discovery_handler (id, discovery_id, handler, listener_node) VALUES ('handler', 'registry', '{}', ?)", service);
        jdbc.update("INSERT INTO discovery_rel (id, plugin_name, discovery_handler_id, selector_id) VALUES ('rel', 'divide', 'handler', 'wallet-selector')");
    }

    private List<String> upstreams() {
        return jdbc.queryForList("SELECT upstream_url FROM discovery_upstream WHERE discovery_handler_id = 'handler' AND namespace_id = ? ORDER BY upstream_url",
                String.class, NAMESPACE);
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
