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

import org.apache.curator.test.TestingServer;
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
import org.apache.shenyu.registry.api.config.RegisterConfig;
import org.apache.shenyu.registry.api.entity.InstanceEntity;
import org.apache.shenyu.registry.zookeeper.ZookeeperInstanceRegisterRepository;
import org.apache.ibatis.session.Configuration;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mybatis.spring.SqlSessionFactoryBean;
import org.mybatis.spring.SqlSessionTemplate;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.core.io.ClassPathResource;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.jdbc.datasource.DataSourceTransactionManager;
import org.springframework.jdbc.datasource.DriverManagerDataSource;
import org.springframework.jdbc.datasource.init.ResourceDatabasePopulator;
import org.springframework.transaction.annotation.EnableTransactionManagement;

import java.util.List;
import java.util.Objects;
import java.util.Properties;
import java.util.UUID;
import java.util.concurrent.TimeUnit;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;

/**
 * The recovery of the persisted subscriptions against a real ZooKeeper.
 *
 * <p>The test runs a real ZooKeeper server in the process of the test, so the
 * repository talks to a real registry over the real client protocol.</p>
 */
class ZookeeperPersistedDiscoveryRecoveryIT {

    private static final String SERVICE = "payment-wallet";

    private static final String NAMESPACE = "payments";

    private final DriverManagerDataSource dataSource = new DriverManagerDataSource(
            "jdbc:h2:mem:zookeeper-recovery-" + UUID.randomUUID() + ";MODE=MySQL;DB_CLOSE_DELAY=-1", "sa", "");

    private final JdbcTemplate jdbc = new JdbcTemplate(dataSource);

    private TestingServer server;

    private ZookeeperInstanceRegisterRepository repository;

    @BeforeEach
    void setUp() throws Exception {
        server = new TestingServer();
        persistSelector();
    }

    @AfterEach
    void tearDown() throws Exception {
        if (Objects.nonNull(repository)) {
            repository.close();
        }
        if (Objects.nonNull(server)) {
            server.close();
        }
        jdbc.execute("SHUTDOWN");
    }

    /**
     * The Admin restores the subscription of a persisted discovery against a real ZooKeeper.
     *
     * <p>The registry serves a different address after the restart, so the restored
     * watch has to find the new instance and publish it to the gateway. Without the
     * recovery, the upstream of the selector keeps the address of the previous
     * process.</p>
     */
    @Test
    void theAdminRestoresTheSubscriptionAgainstARealZookeeper() throws Exception {
        registerInstance(8080);

        ApplicationContextRunner admin = standaloneAdmin();
        admin.run(context -> {
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            context.getBean(DiscoveryService.class).syncDataByNamespaceId(NAMESPACE);
            await().atMost(60, TimeUnit.SECONDS)
                    .untilAsserted(() -> assertTrue(upstreams().contains("127.0.0.1:8080")));
        });

        // the Bootstrap is disconnected, only the database survives the first Admin context
        repository.close();
        repository = null;
        registerInstance(8081);
        clearUpstreams();
        admin.run(context -> {
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            await().atMost(60, TimeUnit.SECONDS)
                    .untilAsserted(() -> assertTrue(upstreams().contains("127.0.0.1:8081"),
                            "the recovery must publish the instance of the registry to the selector"));
        });
    }

    /**
     * The restored subscription receives a real change of the registry.
     */
    @Test
    void theRestoredSubscriptionReceivesARealChange() throws Exception {
        registerInstance(8080);

        ApplicationContextRunner admin = standaloneAdmin();
        admin.run(context -> {
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            context.getBean(DiscoveryService.class).syncDataByNamespaceId(NAMESPACE);
        });

        admin.run(context -> {
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            await().atMost(60, TimeUnit.SECONDS)
                    .untilAsserted(() -> assertTrue(upstreams().contains("127.0.0.1:8080")));

            registerInstance(8081);

            await().atMost(60, TimeUnit.SECONDS)
                    .untilAsserted(() -> assertTrue(upstreams().contains("127.0.0.1:8081")));
        });
    }

    /**
     * The Admin subscribes a service that has no instance at all.
     *
     * <p>A service without an instance has to be subscribed as well, otherwise the
     * first instance of the service would never reach the gateway.</p>
     */
    @Test
    void theAdminSubscribesAServiceWithoutAnInstance() throws Exception {
        standaloneAdmin().run(context -> {
            context.getBean(ShenyuRunningModeService.class).start("localhost", 9095, "");
            context.getBean(DiscoveryService.class).syncDataByNamespaceId(NAMESPACE);
            await().atMost(60, TimeUnit.SECONDS).untilAsserted(() -> assertEquals(List.of(), upstreams()));

            registerInstance(8081);

            await().atMost(60, TimeUnit.SECONDS)
                    .untilAsserted(() -> assertEquals(List.of("127.0.0.1:8081"), upstreams()));
        });
    }

    private void registerInstance(final int port) throws Exception {
        if (Objects.isNull(repository)) {
            repository = new ZookeeperInstanceRegisterRepository();
            Properties props = new Properties();
            props.setProperty("sessionTimeout", "3000");
            props.setProperty("connectionTimeout", "3000");
            props.setProperty("baseSleepTime", "100");
            props.setProperty("maxRetries", "3");
            repository.init(new RegisterConfig("zookeeper", server.getConnectString(), props));
        }
        repository.persistInstance(new InstanceEntity(SERVICE, "127.0.0.1", port));
    }

    private void persistSelector() {
        new ResourceDatabasePopulator(new ClassPathResource("sql-script/h2/schema.sql")).execute(dataSource);
        jdbc.update("INSERT INTO discovery (id, discovery_name, discovery_level, plugin_name, namespace_id, discovery_type, server_list, props) "
                + "VALUES ('registry', 'payments', '1', 'divide', ?, 'zookeeper', ?, '{}')", NAMESPACE, server.getConnectString());
        jdbc.update("INSERT INTO selector (id, plugin_id, selector_name, match_mode, selector_type, sort_code, enabled, logged, continued, match_restful, namespace_id) "
                + "VALUES ('wallet-selector', 'p', 'wallet', 0, 0, 0, 1, 0, 0, 0, ?)", NAMESPACE);
        jdbc.update("INSERT INTO discovery_handler (id, discovery_id, handler, listener_node) VALUES ('handler', 'registry', '{}', ?)", SERVICE);
        jdbc.update("INSERT INTO discovery_rel (id, plugin_name, discovery_handler_id, selector_id) VALUES ('rel', 'divide', 'handler', 'wallet-selector')");
    }

    private List<String> upstreams() {
        return jdbc.queryForList("SELECT upstream_url FROM discovery_upstream WHERE discovery_handler_id = 'handler' AND namespace_id = ?",
                String.class, NAMESPACE);
    }

    /**
     * Remove the upstreams that the first Admin context wrote, so that the upstream of
     * the second context can only come from the recovery.
     */
    private void clearUpstreams() {
        jdbc.update("DELETE FROM discovery_upstream");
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
