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

package org.apache.shenyu.admin.controller;

import com.fasterxml.jackson.databind.JsonNode;
import jakarta.annotation.Resource;
import org.apache.shenyu.admin.AbstractSpringIntegrationTest;
import org.apache.shenyu.admin.service.PasswordHashService;
import org.apache.shenyu.common.constant.Constants;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.springframework.boot.test.web.client.TestRestTemplate;
import org.springframework.http.HttpEntity;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpMethod;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.transaction.support.TransactionTemplate;

import java.util.List;
import java.util.Map;
import java.util.UUID;
import java.util.concurrent.Callable;
import java.util.concurrent.CyclicBarrier;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

class GraphDraftHttpIntegrationTest extends AbstractSpringIntegrationTest {

    private final String graphId = "http-draft-" + UUID.randomUUID();

    private final String graphPath = "/graph/" + Constants.SYS_DEFAULT_NAMESPACE_ID + "/" + graphId;

    private final String draftPath = graphPath + "/draft";

    private final String operator = "graph-user-" + UUID.randomUUID();

    private final String roleId = "role-" + operator;

    @Resource
    private TestRestTemplate http;

    @Resource
    private JdbcTemplate jdbc;

    @Resource
    private TransactionTemplate transactions;

    @Resource
    private PasswordHashService passwords;

    @AfterEach
    void removeFixtures() {
        jdbc.update("DELETE FROM namespace_user_rel WHERE user_id = ?", operator);
        jdbc.update("DELETE FROM user_role WHERE user_id = ?", operator);
        jdbc.update("DELETE FROM dashboard_user WHERE id = ?", operator);
        jdbc.update("DELETE FROM permission WHERE object_id = ?", roleId);
        jdbc.update("DELETE FROM role WHERE id = ?", roleId);
        jdbc.update("DELETE FROM plugin_graph_draft WHERE namespace_id = ? AND graph_id = ?", Constants.SYS_DEFAULT_NAMESPACE_ID, graphId);
    }

    @Test
    void missingAndInvalidTokensReturnUnauthorized() {
        HttpHeaders invalid = new HttpHeaders();
        invalid.set(Constants.X_ACCESS_TOKEN, "invalid-test-token");
        for (HttpHeaders headers : List.of(new HttpHeaders(), invalid)) {
            ResponseEntity<JsonNode> response = http.exchange(draftPath, HttpMethod.GET, new HttpEntity<>(headers), JsonNode.class);
            assertEquals(HttpStatus.UNAUTHORIZED, response.getStatusCode(), () -> String.valueOf(response.getBody()));
            JsonNode body = response.getBody();
            assertEquals(600, body.required("code").intValue());
            assertEquals("token is error", body.required("message").textValue());
            assertFalse(body.has("data"));
        }
    }

    @Test
    void blankDeploymentBindingReturnsBadRequest() {
        HttpHeaders admin = login();
        assertGraphError(http.postForEntity(draftPath, draft(admin, "  "), JsonNode.class),
                HttpStatus.BAD_REQUEST, "Deployment binding must be an identity or null for namespace scope");
        assertGraphError(http.exchange(draftPath, HttpMethod.GET, new HttpEntity<>(admin), JsonNode.class), HttpStatus.NOT_FOUND, "Graph not found");
    }

    @Test
    void draftWithMissingEntryCanBeSavedButCannotBePublished() {
        HttpHeaders admin = login();
        HttpEntity<Void> request = new HttpEntity<>(admin);
        Map<String, Object> graph = Map.of("namespaceId", Constants.SYS_DEFAULT_NAMESPACE_ID, "graphId", graphId,
                "schemaVersion", 1, "nodes", List.of(Map.of("nodeId", "end", "type", "END")));
        assertEquals(HttpStatus.OK, http.postForEntity(draftPath, new HttpEntity<>(graph, admin), JsonNode.class).getStatusCode());
        ResponseEntity<JsonNode> validation = http.postForEntity(graphPath + "/validate", request, JsonNode.class);
        assertEquals(HttpStatus.OK, validation.getStatusCode());
        JsonNode errors = validation.getBody().required("data");
        assertTrue(errors.isArray() && errors.toString().contains("entryNodeId must not be blank"), () -> String.valueOf(validation.getBody()));
        ResponseEntity<JsonNode> rejected = http.postForEntity(graphPath + "/publish?expectedDraftVersion=1", request, JsonNode.class);
        assertEquals(HttpStatus.BAD_REQUEST, rejected.getStatusCode());
        assertTrue(rejected.getBody().required("message").asText().contains("entryNodeId must not be blank"));
        JsonNode head = http.exchange(draftPath, HttpMethod.GET, request, JsonNode.class).getBody().required("data");
        assertEquals(1L, head.required("draftVersion").longValue());
        assertEquals(0L, head.required("publishedRevision").longValue());
        assertFalse(head.required("graph").hasNonNull("entryNodeId"));
    }

    @Test
    void snapshotRequiresDashboardAccessAndReturnsThePublishedBindingAndWithdrawal() {
        String snapshot = "/graph/" + Constants.SYS_DEFAULT_NAMESPACE_ID + "/snapshot";
        ResponseEntity<JsonNode> anonymous = http.getForEntity(snapshot, JsonNode.class);
        assertEquals(HttpStatus.UNAUTHORIZED, anonymous.getStatusCode());
        assertEquals(600, anonymous.getBody().required("code").intValue());
        HttpEntity<Void> viewer = new HttpEntity<>(loginWithGraphPermission("system:graph:view"));
        assertGraphError(http.exchange(snapshot, HttpMethod.GET, viewer, JsonNode.class), HttpStatus.FORBIDDEN, "Graph access denied");
        grantMembership();

        HttpHeaders admin = login();
        String deployment = "unregistered-" + graphId;
        Map<String, Object> graph = Map.of("namespaceId", Constants.SYS_DEFAULT_NAMESPACE_ID, "graphId", graphId, "deploymentBinding", deployment,
                "schemaVersion", 1, "entryNodeId", "end", "nodes", List.of(Map.of("nodeId", "end", "type", "END")));
        assertEquals(HttpStatus.OK, http.postForEntity(draftPath, new HttpEntity<>(graph, admin), JsonNode.class).getStatusCode());
        assertEquals(HttpStatus.OK, http.postForEntity(graphPath + "/publish?expectedDraftVersion=1", new HttpEntity<>(admin), JsonNode.class).getStatusCode());
        JsonNode published = readSnapshotRevision(snapshot, viewer);
        assertEquals(1L, published.required("revision").longValue());
        assertEquals(deployment, published.requiredAt("/graph/deploymentBinding").textValue());

        assertEquals(HttpStatus.OK, http.exchange(graphPath + "?expectedDraftVersion=2", HttpMethod.DELETE, new HttpEntity<>(admin), JsonNode.class).getStatusCode());
        JsonNode withdrawn = readSnapshotRevision(snapshot, viewer);
        assertEquals(2L, withdrawn.required("revision").longValue());
        assertTrue(withdrawn.required("graph").isNull());
    }

    private JsonNode readSnapshotRevision(final String snapshot, final HttpEntity<Void> viewer) {
        ResponseEntity<JsonNode> result = http.exchange(snapshot, HttpMethod.GET, viewer, JsonNode.class);
        assertEquals(HttpStatus.OK, result.getStatusCode());
        for (JsonNode revision : result.getBody().required("data")) {
            if (graphId.equals(revision.required("graphId").textValue())) {
                return revision;
            }
        }
        throw new AssertionError("Snapshot lacks graph " + graphId);
    }

    @Test
    void viewerRequiresMembershipToReadAndEditPermissionToSave() {
        final String edit = createDraftForEditing(login());
        HttpHeaders headers = loginWithGraphPermission("system:graph:view");
        HttpEntity<Void> read = new HttpEntity<>(headers);
        assertGraphError(http.exchange(draftPath, HttpMethod.GET, read, JsonNode.class), HttpStatus.FORBIDDEN, "Graph access denied");

        grantMembership();
        ResponseEntity<JsonNode> before = transactions.execute(status -> {
            assertEquals(operator, jdbc.queryForObject("SELECT id FROM namespace_user_rel WHERE id = ? FOR UPDATE", String.class, operator));
            return http.exchange(draftPath, HttpMethod.GET, read, JsonNode.class);
        });
        assertEquals(HttpStatus.OK, before.getStatusCode());
        assertEquals(1L, before.getBody().requiredAt("/data/draftVersion").asLong());
        assertGraphError(http.exchange(edit, HttpMethod.PUT, draft(headers, "blue"), JsonNode.class), HttpStatus.FORBIDDEN, "Graph access denied");
        ResponseEntity<JsonNode> after = http.exchange(draftPath, HttpMethod.GET, read, JsonNode.class);
        assertEquals(HttpStatus.OK, after.getStatusCode());
        assertEquals(before.getBody().required("data"), after.getBody().required("data"));
    }

    @Test
    void revocationBeforeSaveRejectsTheWaitingEditor() throws Exception {
        HttpHeaders admin = login();
        String edit = createDraftForEditing(admin);
        HttpHeaders editor = loginWithGraphPermission("system:graph:edit");
        grantMembership();
        ExecutorService worker = Executors.newSingleThreadExecutor();
        try {
            Future<ResponseEntity<JsonNode>> pending = transactions.execute(status -> {
                assertEquals(1, revokeMembership());
                Future<ResponseEntity<JsonNode>> save = worker.submit(() -> http.exchange(edit, HttpMethod.PUT, draft(editor, "blue"), JsonNode.class));
                awaitBlockedSession(jdbc.queryForObject("SELECT SESSION_ID()", Integer.class));
                return save;
            });
            assertGraphError(pending.get(10, TimeUnit.SECONDS), HttpStatus.FORBIDDEN, "Graph access denied");
            assertStoredDraft(admin, 1, "initial");
        } finally {
            worker.shutdownNow();
        }
    }

    @Test
    void editorHoldsMembershipUntilSaveCommits() throws Exception {
        HttpHeaders admin = login();
        String edit = createDraftForEditing(admin);
        HttpHeaders editor = loginWithGraphPermission("system:graph:edit");
        grantMembership();
        ExecutorService workers = Executors.newFixedThreadPool(2);
        record Pending(Future<ResponseEntity<JsonNode>> save, Future<Integer> revoke) { }

        try {
            Pending pending = transactions.execute(status -> {
                assertEquals(graphId, jdbc.queryForObject("SELECT graph_id FROM plugin_graph_draft WHERE namespace_id = ? AND graph_id = ? FOR UPDATE",
                        String.class, Constants.SYS_DEFAULT_NAMESPACE_ID, graphId));
                Future<ResponseEntity<JsonNode>> save = workers.submit(() -> http.exchange(edit, HttpMethod.PUT, draft(editor, "blue"), JsonNode.class));
                int editorSession = awaitBlockedSession(jdbc.queryForObject("SELECT SESSION_ID()", Integer.class));
                Future<Integer> revoke = workers.submit(this::revokeMembership);
                awaitBlockedSession(editorSession);
                return new Pending(save, revoke);
            });
            assertEquals(HttpStatus.OK, pending.save().get(10, TimeUnit.SECONDS).getStatusCode());
            assertEquals(1, pending.revoke().get(10, TimeUnit.SECONDS));
            assertStoredDraft(admin, 2, "blue");
        } finally {
            workers.shutdownNow();
        }
    }

    private int awaitBlockedSession(final int holder) {
        return await().atMost(5, TimeUnit.SECONDS).until(() -> jdbc.queryForList(
                "SELECT id FROM information_schema.sessions WHERE blocker_id = ?", Integer.class, holder), sessions -> !sessions.isEmpty()).get(0);
    }

    private void assertStoredDraft(final HttpHeaders headers, final long version, final String binding) {
        ResponseEntity<JsonNode> response = http.exchange(draftPath, HttpMethod.GET, new HttpEntity<>(headers), JsonNode.class);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertEquals(version, response.getBody().requiredAt("/data/draftVersion").asLong());
        assertEquals(binding, response.getBody().requiredAt("/data/graph/deploymentBinding").asText());
    }

    private void grantMembership() {
        jdbc.update("INSERT INTO namespace_user_rel (id, namespace_id, user_id) VALUES (?, ?, ?)", operator, Constants.SYS_DEFAULT_NAMESPACE_ID, operator);
    }

    private int revokeMembership() {
        return jdbc.update("DELETE FROM namespace_user_rel WHERE id = ?", operator);
    }

    private HttpHeaders loginWithGraphPermission(final String permission) {
        String password = UUID.randomUUID().toString();
        jdbc.update("INSERT INTO role (id, role_name) VALUES (?, 'graph role')", roleId);
        jdbc.update("INSERT INTO permission (id, object_id, resource_id) SELECT ?, ?, id FROM resource WHERE perms = ?", operator, roleId, permission);
        jdbc.update("INSERT INTO dashboard_user (id, user_name, password, role, enabled) VALUES (?, ?, ?, 0, 1)", operator, operator, passwords.encode(password));
        jdbc.update("INSERT INTO user_role (id, user_id, role_id) VALUES (?, ?, ?)", operator, operator, roleId);
        return login(operator, password);
    }

    @Test
    void authorizedReadsDistinguishMissingDraftAndMissingRevision() {
        HttpHeaders headers = login();
        HttpEntity<Void> read = new HttpEntity<>(headers);
        assertGraphError(http.exchange(draftPath, HttpMethod.GET, read, JsonNode.class), HttpStatus.NOT_FOUND, "Graph not found");
        createDraftForEditing(headers);
        assertGraphError(http.exchange(graphPath + "/revisions/1", HttpMethod.GET, read, JsonNode.class), HttpStatus.NOT_FOUND, "Graph revision not found");
    }

    @Test
    void staleEditReturnsConflictAndPreservesFirstSave() {
        HttpHeaders headers = login();
        String edit = createDraftForEditing(headers);
        ResponseEntity<JsonNode> first = http.exchange(edit, HttpMethod.PUT, draft(headers, "blue"), JsonNode.class);
        ResponseEntity<JsonNode> stale = http.exchange(edit, HttpMethod.PUT, draft(headers, "green"), JsonNode.class);
        assertSaveOutcome(headers, "blue", first, stale);
    }

    @Test
    void concurrentEditsOfSameVersionCommitExactlyOneDraft() throws Exception {
        HttpHeaders headers = login();
        String edit = createDraftForEditing(headers);
        CyclicBarrier start = new CyclicBarrier(2);
        ExecutorService writers = Executors.newFixedThreadPool(2);
        try {
            Future<ResponseEntity<JsonNode>> blue = writers.submit(concurrentEdit(start, edit, draft(headers, "blue")));
            Future<ResponseEntity<JsonNode>> green = writers.submit(concurrentEdit(start, edit, draft(headers, "green")));
            ResponseEntity<JsonNode> blueResult = blue.get(10, TimeUnit.SECONDS);
            ResponseEntity<JsonNode> greenResult = green.get(10, TimeUnit.SECONDS);
            if (HttpStatus.OK.equals(blueResult.getStatusCode())) {
                assertSaveOutcome(headers, "blue", blueResult, greenResult);
            } else {
                assertSaveOutcome(headers, "green", greenResult, blueResult);
            }
        } finally {
            writers.shutdownNow();
        }
    }

    private Callable<ResponseEntity<JsonNode>> concurrentEdit(final CyclicBarrier start, final String edit, final HttpEntity<Map<String, String>> body) {
        return () -> {
            start.await(5, TimeUnit.SECONDS);
            return http.exchange(edit, HttpMethod.PUT, body, JsonNode.class);
        };
    }

    private String createDraftForEditing(final HttpHeaders headers) {
        ResponseEntity<JsonNode> created = http.postForEntity(draftPath, draft(headers, "initial"), JsonNode.class);
        assertEquals(HttpStatus.OK, created.getStatusCode());
        long initialVersion = created.getBody().requiredAt("/data/draftVersion").asLong();
        assertEquals(1L, initialVersion);
        return draftPath + "?expectedDraftVersion=" + initialVersion;
    }

    private void assertSaveOutcome(final HttpHeaders headers, final String winningBinding, final ResponseEntity<JsonNode> saved, final ResponseEntity<JsonNode> stale) {
        ResponseEntity<JsonNode> stored = http.exchange(draftPath, HttpMethod.GET, new HttpEntity<>(headers), JsonNode.class);
        assertAll(
                () -> assertEquals(HttpStatus.OK, saved.getStatusCode(), () -> String.valueOf(saved.getBody())),
                () -> assertEquals(2L, saved.getBody().requiredAt("/data/draftVersion").asLong()),
                () -> assertEquals(winningBinding, saved.getBody().requiredAt("/data/graph/deploymentBinding").asText()),
                () -> assertGraphError(stale, HttpStatus.CONFLICT, "Graph changed; reload the draft version"),
                () -> assertEquals(HttpStatus.OK, stored.getStatusCode()),
                () -> assertEquals(2L, stored.getBody().requiredAt("/data/draftVersion").asLong()),
                () -> assertEquals(saved.getBody().requiredAt("/data/graph"), stored.getBody().requiredAt("/data/graph")));
    }

    private void assertGraphError(final ResponseEntity<JsonNode> response, final HttpStatus status, final String message) {
        assertEquals(status, response.getStatusCode(), () -> String.valueOf(response.getBody()));
        JsonNode body = response.getBody();
        assertEquals(status.value(), body.required("code").intValue());
        assertEquals(message, body.required("message").textValue());
        assertTrue(body.required("data").isNull());
    }

    private HttpHeaders login() {
        return login("admin", "123456");
    }

    private HttpHeaders login(final String userName, final String password) {
        ResponseEntity<JsonNode> response = http.postForEntity("/platform/login", Map.of("userName", userName, "password", password), JsonNode.class);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        HttpHeaders headers = new HttpHeaders();
        headers.set(Constants.X_ACCESS_TOKEN, response.getBody().requiredAt("/data/token").asText());
        return headers;
    }

    private HttpEntity<Map<String, String>> draft(final HttpHeaders headers, final String deployment) {
        return new HttpEntity<>(Map.of("namespaceId", Constants.SYS_DEFAULT_NAMESPACE_ID, "graphId", graphId, "deploymentBinding", deployment), headers);
    }
}
