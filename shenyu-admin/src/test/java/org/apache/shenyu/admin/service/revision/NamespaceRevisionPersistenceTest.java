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

package org.apache.shenyu.admin.service.revision;

import org.apache.shenyu.admin.ShenyuAdminBootstrap;
import org.apache.shenyu.admin.mapper.NamespaceRevisionMapper;
import org.apache.shenyu.common.dto.NamespaceConfigRevision;
import org.apache.shenyu.common.utils.RewriteRevisionValidator;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.context.ActiveProfiles;
import org.springframework.test.context.bean.override.mockito.MockitoBean;
import org.springframework.transaction.support.TransactionTemplate;

import java.util.UUID;
import java.util.concurrent.Callable;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

@ActiveProfiles("h2")
@SpringBootTest(classes = ShenyuAdminBootstrap.class, webEnvironment = SpringBootTest.WebEnvironment.NONE,
        properties = {"spring.autoconfigure.exclude=org.springframework.boot.jdbc.autoconfigure.health.DataSourceHealthContributorAutoConfiguration",
                "shenyu.sync.websocket.enabled=false"})
class NamespaceRevisionPersistenceTest {

    private static final String RULE = "{\"regex\":\"^/a\",\"replace\":\"/b\"}";

    private final String ns = UUID.randomUUID().toString();

    @Autowired
    private NamespaceRevisionService service;

    @Autowired
    private NamespaceRevisionMapper revisions;

    @Autowired
    private JdbcTemplate jdbc;

    @Autowired
    private TransactionTemplate transactions;

    @MockitoBean
    private RewriteRevisionAccess access;

    @MockitoBean
    private RewriteRevisionTopology topology;

    @BeforeEach
    void enroll() {
        jdbc.update("INSERT INTO namespace (id,namespace_id,name,description) VALUES (?,?,?,'test')", ns, ns, ns);
        assertFalse(service.status(ns).enrolled());
        assertEquals(0, service.enroll(ns));
    }

    @AfterEach
    void clean() {
        revisions.deleteTargets(ns);
        revisions.deleteHistory(ns);
        revisions.deleteScope(ns);
        jdbc.update("DELETE FROM rule WHERE namespace_id=?", ns);
        jdbc.update("DELETE FROM selector WHERE namespace_id=?", ns);
        jdbc.update("DELETE FROM namespace WHERE id=?", ns);
    }

    @Test
    void shouldKeepPublishedAndAssignedRevisionsSeparateThroughRestoreAndDeletion() {
        addDraft();
        assertEquals(1, service.publish(ns, 0, null));
        assertTrue(service.findAssignedRevision(ns, "a").isEmpty());
        assertEquals(1, service.assign(ns, "a", 0, 1));
        assertEquals(1, service.assign(ns, "a", 0, 1));
        String original = service.findAssignedRevision(ns, "a").orElseThrow().getPayload();
        assertTrue(original.contains("/b"));
        jdbc.update("DELETE FROM rule WHERE namespace_id=?", ns);
        jdbc.update("DELETE FROM selector WHERE namespace_id=?", ns);
        assertEquals(2, service.publish(ns, 1, null));
        assertEquals(original, service.findAssignedRevision(ns, "a").orElseThrow().getPayload());
        assertEquals(2, service.assign(ns, "b", 0, 2));
        NamespaceConfigRevision cleared = service.findAssignedRevision(ns, "b").orElseThrow();
        assertTrue(RewriteRevisionValidator.validate(cleared, ns).getSelectors().isEmpty());
        assertEquals(3, service.publish(ns, 2, 1L));
        assertEquals(3, service.assign(ns, "b", 2, 3));
        assertEquals(original, service.findAssignedRevision(ns, "b").orElseThrow().getPayload());
        assertThrows(IllegalArgumentException.class, () -> service.assign(ns, "b", 3, 1));
        assertThrows(IllegalArgumentException.class, () -> service.publish(ns, 1, null));
        assertTrue(service.findAssignedRevision(UUID.randomUUID().toString(), "a").isEmpty());
    }

    @Test
    void shouldRollBackInvalidContentAndCheckBothAuthorizationBoundaries() {
        addDraft();
        assertEquals(1, service.publish(ns, 0, null));
        jdbc.update("UPDATE rule SET handle=? WHERE namespace_id=?", "{\"regex\":\"(\",\"replace\":\"/invalid\"}", ns);
        assertThrows(IllegalArgumentException.class, () -> service.publish(ns, 1, null));
        assertEquals(1L, revisions.latest(ns));
        assertTrue(service.findAssignedRevision(ns, "a").isEmpty());
        doThrow(new org.apache.shiro.authz.UnauthorizedException()).when(access).requireOperator(ns);
        assertThrows(org.apache.shiro.authz.UnauthorizedException.class, () -> service.assign(ns, "a", 0, 1));
        assertTrue(service.findAssignedRevision(ns, "a").isEmpty());
    }

    @Test
    void shouldKeepOldAssignedRevisionAndPruneUnassignedHistory() {
        long latest = service.publish(ns, 0, null);
        assertEquals(1, service.assign(ns, "lagging", 0, latest));
        for (int i = 0; i < 18; i++) {
            latest = service.publish(ns, latest, null);
        }
        assertEquals(1, service.findAssignedRevision(ns, "lagging").orElseThrow().getRevision());
        assertThrows(IllegalArgumentException.class, () -> service.assign(ns, "new", 0, 2));
        assertEquals(latest, service.assign(ns, "lagging", 1, latest));
        service.publish(ns, latest, null);
        assertThrows(IllegalArgumentException.class, () -> service.assign(ns, "new", 0, 1));
    }

    @Test
    void shouldRequireTheCanonicalNamespaceWhenLegacyCollationIgnoresCase() {
        NamespaceRevisionMapper caseInsensitiveNamespaces = mock(NamespaceRevisionMapper.class);
        when(caseInsensitiveNamespaces.lockNamespace("BLUE")).thenReturn("blue");
        NamespaceRevisionService candidate = new NamespaceRevisionService(caseInsensitiveNamespaces, mock(RewriteRevisionDraft.class), access, topology);
        assertThrows(IllegalArgumentException.class, () -> candidate.enroll("BLUE"));
        verify(caseInsensitiveNamespaces, never()).enroll("BLUE");
    }

    @Test
    void shouldRejectOversizedDraftBeforeMaterializingRuleHandles() {
        addDraft();
        jdbc.update("UPDATE rule SET handle=? WHERE namespace_id=?", "x".repeat(NamespaceConfigRevision.MAX_PAYLOAD_BYTES + 1), ns);
        IllegalArgumentException invalid = assertThrows(IllegalArgumentException.class, () -> service.publish(ns, 0, null));
        assertEquals("Oversized Rewrite namespace revision", invalid.getMessage());
        assertEquals(0, revisions.latest(ns));
    }

    @Test
    void shouldReadCommittedDraftAcrossSelectorAndRuleChanges() throws Exception {
        addDraft();
        CountDownLatch written = new CountDownLatch(1);
        CountDownLatch commit = new CountDownLatch(1);
        ExecutorService executor = Executors.newSingleThreadExecutor();
        try {
            final Future<?> writer = executor.submit(() -> transactions.executeWithoutResult(status -> {
                jdbc.update("UPDATE selector SET selector_name='changed-selector' WHERE namespace_id=?", ns);
                jdbc.update("UPDATE rule SET rule_name='changed-rule' WHERE namespace_id=?", ns);
                written.countDown();
                await(commit);
            }));
            assertTrue(written.await(10, TimeUnit.SECONDS));
            assertEquals(1, service.publish(ns, 0, null));
            String beforeCommit = revisions.getRevision(ns, 1).getPayload();
            assertFalse(beforeCommit.contains("changed-selector"));
            assertFalse(beforeCommit.contains("changed-rule"));
            commit.countDown();
            writer.get(10, TimeUnit.SECONDS);
            assertEquals(2, service.publish(ns, 1, null));
            String afterCommit = revisions.getRevision(ns, 2).getPayload();
            assertTrue(afterCommit.contains("changed-selector"));
            assertTrue(afterCommit.contains("changed-rule"));
        } finally {
            commit.countDown();
            executor.shutdownNow();
        }
    }

    private static void await(final CountDownLatch latch) {
        try {
            assertTrue(latch.await(10, TimeUnit.SECONDS));
        } catch (InterruptedException interrupted) {
            Thread.currentThread().interrupt();
            throw new AssertionError(interrupted);
        }
    }

    @Test
    void shouldPublishOnlyOneCandidateFromCompetingTransactions() throws Exception {
        CountDownLatch start = new CountDownLatch(1);
        Callable<Boolean> publish = () -> {
            start.await();
            try {
                return service.publish(ns, 0, null) == 1;
            } catch (IllegalArgumentException | org.springframework.dao.ConcurrencyFailureException conflict) {
                return false;
            }
        };
        ExecutorService executor = Executors.newFixedThreadPool(2);
        try {
            Future<Boolean> first = executor.submit(publish);
            Future<Boolean> second = executor.submit(publish);
            start.countDown();
            assertTrue(first.get(10, TimeUnit.SECONDS) ^ second.get(10, TimeUnit.SECONDS));
            assertEquals(1L, revisions.latest(ns));
        } finally {
            executor.shutdownNow();
        }
    }

    private void addDraft() {
        jdbc.update("INSERT INTO selector (id,plugin_id,selector_name,match_mode,selector_type,sort_code,enabled,logged,continued,match_restful,namespace_id) "
                + "VALUES (?,(SELECT id FROM plugin WHERE name='rewrite'),?,0,0,1,1,0,1,0,?)", ns, ns, ns);
        jdbc.update("INSERT INTO rule (id,selector_id,match_mode,rule_name,enabled,logged,match_restful,namespace_id,sort_code,handle) "
                + "VALUES (?,?,0,?,1,0,0,?,1,?)", ns, ns, ns, ns, RULE);
    }
}
