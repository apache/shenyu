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

import org.apache.shenyu.admin.ShenyuAdminBootstrap;
import org.apache.shenyu.admin.exception.ShenyuAdminException;
import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.model.dto.SelectorDTO;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.AiModelRoutingPolicy;
import org.apache.shenyu.common.enums.SelectorTypeEnum;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.context.ActiveProfiles;
import org.springframework.test.context.event.ApplicationEvents;
import org.springframework.test.context.event.RecordApplicationEvents;

import java.util.List;

import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

@ActiveProfiles("h2")
@RecordApplicationEvents
@SpringBootTest(classes = ShenyuAdminBootstrap.class, webEnvironment = SpringBootTest.WebEnvironment.NONE,
        properties = {"spring.autoconfigure.exclude=org.springframework.boot.actuate.autoconfigure.jdbc.DataSourceHealthContributorAutoConfiguration",
                "shenyu.sync.websocket.enabled=false"})
class AiModelRoutingPersistenceTest {

    @Autowired
    private SelectorService service;

    @Autowired
    private JdbcTemplate jdbc;

    @Autowired
    private ApplicationEvents events;

    private final SelectorDTO selector = new SelectorDTO();

    @AfterEach
    void clean() {
        jdbc.update("DELETE FROM selector WHERE id = ?", selector.getId());
    }

    @Test
    void shouldStoreLargeSnapshotAndOnlyPublishAdmittedRevisions() {
        selector.setPluginId("50");
        selector.setNamespaceId(SYS_DEFAULT_NAMESPACE_ID);
        selector.setName("versioned-models");
        selector.setType(SelectorTypeEnum.FULL_FLOW.getCode());
        selector.setEnabled(true);
        selector.setLogged(false);
        selector.setContinued(true);
        selector.setMatchRestful(false);
        selector.setSort(1);
        selector.setSelectorConditions(List.of());
        String first = "{\"modelRouting\":{\"revision\":12,\"targets\":{},\"tenants\":{}},\"note\":\"" + "a".repeat(1100) + "\"}";
        selector.setHandle(first);
        assertEquals(1, service.create(selector));
        assertEquals(first, storedHandle());
        assertEquals(List.of(12L), publishedRevisions());

        selector.setHandle(first.replace("12", "11"));
        assertThrows(ShenyuAdminException.class, () -> service.update(selector));
        selector.setHandle(first.replace("\"tenants\":{}", "\"tenants\":{\"blue\":{}}"));
        assertThrows(ShenyuAdminException.class, () -> service.update(selector));
        selector.setHandle(first.replace("12", "13").replace("\"note\"", "\"mode\":\"passthrough\",\"baseUrl\":\"https://vendor.example\",\"note\""));
        assertThrows(ShenyuAdminException.class, () -> service.update(selector));
        selector.setHandle("{}");
        assertThrows(ShenyuAdminException.class, () -> service.update(selector));
        assertEquals(first, storedHandle());
        assertEquals(List.of(12L), publishedRevisions());

        String next = first.replace("12", "13");
        selector.setHandle(next);
        assertEquals(1, service.update(selector));
        assertEquals(next, storedHandle());
        assertEquals(next, service.listAllByNamespaceId(SYS_DEFAULT_NAMESPACE_ID).stream()
                .filter(item -> selector.getId().equals(item.getId())).findFirst().orElseThrow().getHandle());
        assertEquals(List.of(12L, 13L), publishedRevisions());
    }

    private String storedHandle() {
        return jdbc.queryForObject("SELECT handle FROM selector WHERE id = ?", String.class, selector.getId());
    }

    private List<Long> publishedRevisions() {
        return events.stream(DataChangedEvent.class).flatMap(event -> event.getSource().stream())
                .filter(SelectorData.class::isInstance).map(SelectorData.class::cast)
                .filter(item -> selector.getId().equals(item.getId()))
                .map(item -> AiModelRoutingPolicy.fromHandle(item.getHandle()).revision()).toList();
    }
}
