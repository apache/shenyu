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

package org.apache.shenyu.infra.etcd.autoconfig;

import io.etcd.jetcd.Client;
import io.etcd.jetcd.ClientBuilder;
import org.apache.shenyu.infra.etcd.client.EtcdClient;
import org.apache.shenyu.infra.etcd.properties.AbstractConfigurationTest;
import org.junit.jupiter.api.Test;
import org.mockito.MockedConstruction;
import org.mockito.MockedStatic;

import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.RETURNS_SELF;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockConstruction;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class EtcdConfigurationTest extends AbstractConfigurationTest {

    private static final String ENDPOINTS = "shenyu.sync.etcd.url=http://first:2379,http://second:2379";

    @Test
    void testMissingUrlSkipsClient() {
        load(EtcdConfiguration.class);
        assertTrue(getContext().getBeansOfType(EtcdClient.class).isEmpty());
    }

    @Test
    void testExistingClientTakesPrecedence() {
        EtcdClient custom = mock(EtcdClient.class);
        getContext().registerBean(EtcdClient.class, () -> custom);
        load(EtcdConfiguration.class, ENDPOINTS);
        assertSame(custom, getContext().getBean(EtcdClient.class));
    }

    @Test
    void testDefaultTimeouts() {
        assertClientSettings(30000L, 30000L, ENDPOINTS);
    }

    @Test
    void testConfiguredTimeouts() {
        assertClientSettings(8000L, 12000L, ENDPOINTS, "shenyu.sync.etcd.connection-timeout=8000", "shenyu.sync.etcd.session-timeout=12000");
    }

    private void assertClientSettings(final long ttl, final long timeout, final String... properties) {
        Client client = mock(Client.class);
        ClientBuilder builder = mock(ClientBuilder.class, RETURNS_SELF);
        when(builder.build()).thenReturn(client);
        List<Object> arguments = new ArrayList<>();
        try (MockedStatic<Client> factory = mockStatic(Client.class);
             MockedConstruction<EtcdClient> clients = mockConstruction(EtcdClient.class, (instance, context) -> arguments.addAll(context.arguments()))) {
            factory.when(Client::builder).thenReturn(builder);
            load(EtcdConfiguration.class, properties);
            verify(builder).endpoints("http://first:2379", "http://second:2379");
            assertEquals(List.of(client, ttl, timeout), arguments);
            assertSame(clients.constructed().get(0), getContext().getBean(EtcdClient.class));
        }
    }
}
