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

package org.apache.shenyu.admin.service;

import jakarta.annotation.Resource;
import org.apache.shenyu.admin.AbstractSpringIntegrationTest;
import org.apache.shenyu.admin.listener.DataChangedListener;
import org.apache.shenyu.admin.model.dto.DiscoveryUpstreamDTO;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.test.context.bean.override.mockito.MockitoSpyBean;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.transaction.support.TransactionTemplate;

import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;

class DiscoveryUpstreamPublicationTest extends AbstractSpringIntegrationTest {

    private static final String HANDLER = "committed-local-handler";

    private static final String SELECTOR = "committed-local-selector";

    private static final String NAMESPACE = "committed-local-namespace";

    @Resource
    private DiscoveryUpstreamService service;

    @Resource
    private TransactionTemplate transactions;

    @Resource
    private JdbcTemplate jdbc;

    @MockitoSpyBean("websocketDataChangedListener")
    private DataChangedListener websocket;

    private final List<DiscoverySyncData> deliveries = new ArrayList<>();

    @BeforeEach
    void bindLocalDiscovery() {
        jdbc.update("INSERT INTO discovery (id,discovery_name,discovery_level,discovery_type,plugin_name,namespace_id) VALUES (?,?,?,?,?,?)",
                HANDLER, "local", "0", "local", "divide", NAMESPACE);
        jdbc.update("INSERT INTO discovery_handler (id,discovery_id,handler) VALUES (?,?,?)", HANDLER, HANDLER, "{}");
        jdbc.update("INSERT INTO selector (id,namespace_id,plugin_id,selector_name,match_mode,selector_type,sort_code,"
                + "enabled,logged,continued,match_restful) SELECT ?,?,id,?,0,0,1,1,0,0,0 FROM plugin WHERE name='divide'", SELECTOR, NAMESPACE, SELECTOR);
        jdbc.update("INSERT INTO discovery_rel (id,plugin_name,discovery_handler_id,selector_id) VALUES (?,?,?,?)", HANDLER, "divide", HANDLER, SELECTOR);
        doAnswer(invocation -> {
            List<DiscoverySyncData> batch = invocation.getArgument(0);
            batch.stream().filter(data -> SELECTOR.equals(data.getSelectorId())).forEach(deliveries::add);
            return invocation.callRealMethod();
        }).when(websocket).onDiscoveryUpstreamChanged(anyList(), eq(DataEventTypeEnum.UPDATE));
    }

    @AfterEach
    void removeBinding() {
        jdbc.update("DELETE FROM discovery_upstream WHERE discovery_handler_id = ?", HANDLER);
        jdbc.update("DELETE FROM discovery_rel WHERE id = ?", HANDLER);
        jdbc.update("DELETE FROM selector WHERE id = ?", SELECTOR);
        jdbc.update("DELETE FROM discovery_handler WHERE id = ?", HANDLER);
        jdbc.update("DELETE FROM discovery WHERE id = ?", HANDLER);
    }

    @Test
    void readsAndDeliversCommittedLabelReplacementsOnly() {
        String alice = "{\"labels\":{\"dev\":\"alice\"}}";
        String bob = "{\"labels\":{\"dev\":\"bob\"}}";
        transactions.executeWithoutResult(status -> {
            replace(alice);
            assertTrue(deliveries.isEmpty());
        });
        assertDelivery(0, alice);
        transactions.executeWithoutResult(status -> {
            replace(bob);
            status.setRollbackOnly();
        });
        assertEquals(1, deliveries.size());
        assertEquals(alice, jdbc.queryForObject("SELECT props FROM discovery_upstream WHERE discovery_handler_id = ?", String.class, HANDLER));
        transactions.executeWithoutResult(status -> replace(bob));
        assertDelivery(1, bob);
        transactions.executeWithoutResult(status -> service.updateBatch(HANDLER, List.of()));
        assertEquals(3, deliveries.size());
        assertTrue(deliveries.get(2).getUpstreamDataList().isEmpty());
    }

    private void replace(final String props) {
        DiscoveryUpstreamDTO endpoint = new DiscoveryUpstreamDTO();
        endpoint.setNamespaceId(NAMESPACE);
        endpoint.setDiscoveryHandlerId(HANDLER);
        endpoint.setProtocol("http://");
        endpoint.setUrl("127.0.0.1:9198");
        endpoint.setWeight(1);
        endpoint.setStatus(0);
        endpoint.setProps(props);
        service.updateBatch(HANDLER, List.of(endpoint));
    }

    private void assertDelivery(final int index, final String props) {
        assertEquals(index + 1, deliveries.size());
        DiscoverySyncData delivered = deliveries.get(index);
        assertEquals(NAMESPACE, delivered.getNamespaceId());
        assertEquals(1, delivered.getUpstreamDataList().size());
        assertEquals(props, delivered.getUpstreamDataList().get(0).getProps());
    }
}
