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

package org.apache.shenyu.admin.config;

import org.apache.curator.framework.CuratorFramework;
import org.apache.shenyu.admin.mode.cluster.impl.jdbc.ClusterSelectMasterServiceJdbcImpl;
import org.apache.shenyu.admin.mode.cluster.impl.jdbc.mapper.ClusterMasterMapper;
import org.apache.shenyu.admin.mode.cluster.impl.zookeeper.ClusterSelectMasterServiceZookeeperImpl;
import org.apache.shenyu.admin.mode.cluster.impl.zookeeper.ClusterZookeeperClient;
import org.apache.shenyu.admin.mode.cluster.impl.zookeeper.ClusterZookeeperConfig;
import org.apache.shenyu.admin.mode.cluster.service.ClusterSelectMasterService;
import org.apache.shenyu.common.utils.IpUtils;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.MockedConstruction;
import org.mockito.MockedStatic;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.integration.jdbc.lock.DefaultLockRepository;
import org.springframework.integration.jdbc.lock.JdbcLockRegistry;
import org.springframework.integration.zookeeper.lock.ZookeeperLockRegistry;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.jdbc.datasource.DataSourceTransactionManager;
import org.springframework.jdbc.datasource.SingleConnectionDataSource;
import org.springframework.test.util.ReflectionTestUtils;

import javax.sql.DataSource;
import java.time.Duration;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockConstruction;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class ClusterLockConfigurationTest {

    private final ApplicationContextRunner runner = new ApplicationContextRunner()
            .withUserConfiguration(ClusterJdbcConfiguration.class, ClusterZookeeperConfiguration.class);

    @ParameterizedTest
    @ValueSource(strings = {"", "/admin"})
    void defaultJdbcElectionStoresServerIdentityAndReleasesLock(final String contextPath) {
        try (SingleConnectionDataSource source = new SingleConnectionDataSource("jdbc:h2:mem:", true);
             MockedStatic<IpUtils> ip = mockStatic(IpUtils.class)) {
            ip.when(IpUtils::getHost).thenReturn("127.0.0.1");
            JdbcTemplate jdbc = new JdbcTemplate(source);
            jdbc.execute("CREATE TABLE SHENYU_LOCK (LOCK_KEY CHAR(36), REGION VARCHAR(100), CLIENT_ID VARCHAR(36), "
                    + "CREATED_DATE TIMESTAMP NOT NULL, PRIMARY KEY (LOCK_KEY, REGION))");
            runner.withBean(DataSource.class, () -> source)
                    .withBean(DataSourceTransactionManager.class, () -> new DataSourceTransactionManager(source))
                    .withBean(ClusterMasterMapper.class, () -> mock(ClusterMasterMapper.class))
                    .withPropertyValues("server.port=9095", "server.servlet.context-path=" + contextPath, "shenyu.cluster.lock-ttl=17")
                    .run(context -> {
                        assertThat(context).hasSingleBean(JdbcLockRegistry.class).doesNotHaveBean(ZookeeperLockRegistry.class);
                        DefaultLockRepository repository = context.getBean(DefaultLockRepository.class);
                        assertThat(ReflectionTestUtils.getField(repository, "ttl")).isEqualTo(Duration.ofSeconds(17));
                        ClusterSelectMasterService election = context.getBean(ClusterSelectMasterService.class);
                        assertThat(election).isInstanceOf(ClusterSelectMasterServiceJdbcImpl.class);
                        assertThat(election.selectMaster()).isTrue();
                        try {
                            assertThat(jdbc.queryForObject("SELECT CLIENT_ID FROM SHENYU_LOCK", String.class)).isEqualTo("127.0.0.1:9095" + contextPath);
                        } finally {
                            election.releaseMaster();
                        }
                        assertThat(jdbc.queryForObject("SELECT COUNT(*) FROM SHENYU_LOCK", Integer.class)).isZero();
                    });
        }
    }

    @Test
    void zookeeperBindsTimeoutsAndOwnsClientLifecycle() {
        try (MockedConstruction<ClusterZookeeperClient> clients = mockConstruction(ClusterZookeeperClient.class, (client, construction) -> {
            ClusterZookeeperConfig config = (ClusterZookeeperConfig) construction.arguments().get(0);
            assertThat(config.getServerLists()).isEqualTo("zk:2181");
            assertThat(config.getConnectionTimeoutMilliseconds()).isEqualTo(1200);
            assertThat(config.getSessionTimeoutMilliseconds()).isEqualTo(3400);
            when(client.getClient()).thenReturn(mock(CuratorFramework.class));
        })) {
            runner.withPropertyValues("shenyu.cluster.type=zookeeper", "shenyu.cluster.zookeeper.url=zk:2181",
                    "shenyu.cluster.zookeeper.connection-timeout=1200", "shenyu.cluster.zookeeper.session-timeout=3400")
                    .run(context -> {
                        assertThat(context).hasSingleBean(ZookeeperLockRegistry.class).doesNotHaveBean(JdbcLockRegistry.class);
                        assertThat(context.getBean(ClusterSelectMasterService.class)).isInstanceOf(ClusterSelectMasterServiceZookeeperImpl.class);
                        ClusterZookeeperClient client = context.getBean(ClusterZookeeperClient.class);
                        verify(client).start();
                        verify(client, never()).close();
                    });
            assertThat(clients.constructed()).hasSize(1);
            verify(clients.constructed().get(0)).close();
        }
    }
}
