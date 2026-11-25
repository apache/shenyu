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
import org.apache.shenyu.admin.model.custom.UserInfo;
import org.apache.shenyu.common.dto.GraphData;
import org.apache.shiro.subject.Subject;
import org.apache.shiro.util.ThreadContext;
import org.junit.jupiter.api.Test;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.context.TestPropertySource;
import org.springframework.transaction.PlatformTransactionManager;
import org.springframework.transaction.TransactionDefinition;
import org.springframework.transaction.support.TransactionTemplate;

import java.util.UUID;

import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

@TestPropertySource(properties = "spring.datasource.hikari.transaction-isolation=TRANSACTION_REPEATABLE_READ")
class GraphAccessTransactionTest extends AbstractSpringIntegrationTest {

    @Resource
    private GraphAccessService access;

    @Resource
    private GraphPublicationService graphs;

    @Resource
    private PlatformTransactionManager transactions;

    @Resource
    private JdbcTemplate jdbc;

    @Test
    void writeSeesDraftCommittedBetweenPermissionLookupAndMembershipLock() {
        String graphId = UUID.randomUUID().toString();
        GraphData graph = new GraphData();
        graph.setNamespaceId(SYS_DEFAULT_NAMESPACE_ID);
        graph.setGraphId(graphId);
        String editor = UUID.randomUUID().toString();
        Subject subject = mock(Subject.class);
        when(subject.isAuthenticated()).thenReturn(true);
        when(subject.getPrincipal()).thenReturn(UserInfo.builder().userId(editor).userName(editor).build());
        TransactionTemplate otherEditor = new TransactionTemplate(transactions);
        otherEditor.setPropagationBehavior(TransactionDefinition.PROPAGATION_REQUIRES_NEW);
        when(subject.isPermitted(GraphAccessService.EDIT)).thenAnswer(invocation -> {
            // An ordinary permission query can establish a snapshot before the grant is locked.
            assertEquals(1L, jdbc.queryForObject("SELECT draft_version FROM plugin_graph_draft WHERE namespace_id = ? AND graph_id = ?",
                    Long.class, SYS_DEFAULT_NAMESPACE_ID, graphId));
            otherEditor.executeWithoutResult(status -> graphs.updateDraft(SYS_DEFAULT_NAMESPACE_ID, graphId, 1, graph));
            return true;
        });

        ThreadContext.bind(subject);
        try {
            jdbc.update("INSERT INTO namespace_user_rel (id, namespace_id, user_id) VALUES (?, ?, ?)", editor, SYS_DEFAULT_NAMESPACE_ID, editor);
            graphs.createDraft(SYS_DEFAULT_NAMESPACE_ID, graphId, graph);
            assertEquals(3L, access.write(SYS_DEFAULT_NAMESPACE_ID, () -> graphs.updateDraft(SYS_DEFAULT_NAMESPACE_ID, graphId, 2, graph)).getDraftVersion());
            assertEquals(3L, graphs.getDraft(SYS_DEFAULT_NAMESPACE_ID, graphId).getDraftVersion());
        } finally {
            ThreadContext.unbindSubject();
            jdbc.update("DELETE FROM namespace_user_rel WHERE id = ?", editor);
            jdbc.update("DELETE FROM plugin_graph_draft WHERE namespace_id = ? AND graph_id = ?", SYS_DEFAULT_NAMESPACE_ID, graphId);
        }
    }
}
