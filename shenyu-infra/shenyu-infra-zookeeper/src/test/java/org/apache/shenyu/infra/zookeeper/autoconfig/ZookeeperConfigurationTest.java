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

package org.apache.shenyu.infra.zookeeper.autoconfig;

import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.infra.zookeeper.client.ZookeeperClient;
import org.apache.shenyu.infra.zookeeper.config.ZookeeperConfig;
import org.apache.shenyu.infra.zookeeper.properties.AbstractConfigurationTest;
import org.junit.jupiter.api.Test;
import org.mockito.MockedConstruction;

import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockConstruction;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;

class ZookeeperConfigurationTest extends AbstractConfigurationTest {

    private static final String URL = "shenyu.sync.zookeeper.url=zk:2181";

    @Test
    void testMissingUrlSkipsClient() {
        load(ZookeeperConfiguration.class);
        assertTrue(getContext().getBeansOfType(ZookeeperClient.class).isEmpty());
    }

    @Test
    void testBlankUrlRejected() {
        ZookeeperProperties properties = new ZookeeperProperties();
        properties.getZookeeper().setUrl("   ");
        assertThrows(ShenyuException.class, () -> new ZookeeperConfiguration().zookeeperClient(properties));
    }

    @Test
    void testExistingClientIsNotStartedAgain() {
        ZookeeperClient custom = mock(ZookeeperClient.class);
        getContext().registerBean(ZookeeperClient.class, () -> custom);
        load(ZookeeperConfiguration.class, URL);
        assertSame(custom, getContext().getBean(ZookeeperClient.class));
        verify(custom, never()).start();
    }

    @Test
    void testDefaultRetryAndTimeoutSettings() {
        ZookeeperConfig config = loadClient(URL);
        assertEquals("zk:2181", config.getUrl());
        assertEquals(1000, config.getBaseSleepTimeMilliseconds());
        assertEquals(Integer.MAX_VALUE, config.getMaxSleepTimeMilliseconds());
        assertEquals(3, config.getMaxRetries());
        assertEquals(60000, config.getSessionTimeoutMilliseconds());
        assertEquals(15000, config.getConnectionTimeoutMilliseconds());
    }

    @Test
    void testExplicitSettingsIncludingZeroRetriesArePreserved() {
        ZookeeperConfig config = loadClient(URL, "shenyu.sync.zookeeper.base-sleep-time-milliseconds=200",
                "shenyu.sync.zookeeper.max-sleep-time-milliseconds=500", "shenyu.sync.zookeeper.max-retries=0",
                "shenyu.sync.zookeeper.session-timeout-milliseconds=9000", "shenyu.sync.zookeeper.connection-timeout-milliseconds=4000");
        assertEquals(200, config.getBaseSleepTimeMilliseconds());
        assertEquals(500, config.getMaxSleepTimeMilliseconds());
        assertEquals(0, config.getMaxRetries());
        assertEquals(9000, config.getSessionTimeoutMilliseconds());
        assertEquals(4000, config.getConnectionTimeoutMilliseconds());
    }

    private ZookeeperConfig loadClient(final String... properties) {
        List<ZookeeperConfig> configs = new ArrayList<>();
        try (MockedConstruction<ZookeeperClient> clients = mockConstruction(ZookeeperClient.class,
                (client, context) -> configs.add((ZookeeperConfig) context.arguments().get(0)))) {
            load(ZookeeperConfiguration.class, properties);
            ZookeeperClient client = getContext().getBean(ZookeeperClient.class);
            assertSame(clients.constructed().get(0), client);
            verify(client).start();
            return configs.get(0);
        }
    }
}
