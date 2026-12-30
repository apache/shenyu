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

import com.jayway.jsonpath.JsonPath;
import jakarta.annotation.Resource;
import org.apache.shenyu.admin.AbstractSpringIntegrationTest;
import org.apache.shenyu.admin.spring.SpringBeanUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.exception.CommonErrorCode;
import org.apache.shiro.web.servlet.AbstractShiroFilter;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpMethod;
import org.springframework.http.MediaType;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.web.servlet.MockMvc;
import org.springframework.test.web.servlet.request.MockMvcRequestBuilders;
import org.springframework.test.web.servlet.setup.MockMvcBuilders;
import org.springframework.web.context.WebApplicationContext;

import java.util.List;
import java.util.Objects;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Selector and rule writes and the permission menu of users whose roles are bound in a namespace,
 * checked with the Shiro filter, a real login and the grants stored in the database.
 */
public final class NamespaceScopedPermissionIntegrationTest extends AbstractSpringIntegrationTest {

    private static final String PREFIX = "ns-perm-it-";

    private static final String NAMESPACE_A = PREFIX + "a";

    private static final String NAMESPACE_B = PREFIX + "b";

    private static final String NAMESPACE_C = PREFIX + "c";

    private static final String[] NAMESPACES = {NAMESPACE_A, NAMESPACE_B, NAMESPACE_C};

    private static final String PASSWORD = "123456";

    private static final String EDIT = "system:plugin:edit";

    private static final String LIST = "system:plugin:list";

    private static final String[] EDITOR_GRANTS = {EDIT, "system:plugin:disable", "system:plugin:delete"};

    private static final String[] READ_ONLY_GRANTS = {LIST, "plugin:divideSelector:query", "plugin:divideRule:query"};

    private static final String[] DIVIDE_GRANTS = {"plugin:divideSelector:add", "plugin:divideSelector:edit", "plugin:divideSelector:delete",
        "plugin:divideRule:add", "plugin:divideRule:edit", "plugin:divideRule:delete"};

    private static final String CONDITION = "{\"paramType\":\"uri\",\"operator\":\"match\",\"paramName\":\"/\",\"paramValue\":\"/ns-perm-it/**\"}";

    @Resource
    private WebApplicationContext context;

    @Resource
    private JdbcTemplate jdbcTemplate;

    private MockMvc mockMvc;

    private String dividePluginId;

    private String grpcPluginId;

    private String adminToken;

    private int sequence;

    @BeforeEach
    public void setUp() throws Exception {
        // unit tests replace this shared holder with a mock context, and a cached application context does not set it again
        SpringBeanUtils.getInstance().setApplicationContext(context);
        mockMvc = MockMvcBuilders.webAppContextSetup(context)
                .addFilters(context.getBean(AbstractShiroFilter.class))
                .build();
        dividePluginId = jdbcTemplate.queryForObject("SELECT id FROM plugin WHERE name = 'divide'", String.class);
        grpcPluginId = jdbcTemplate.queryForObject("SELECT id FROM plugin WHERE name = 'grpc'", String.class);
        for (String namespace : NAMESPACES) {
            insertNamespace(namespace);
        }
        adminToken = login("admin");
    }

    @AfterEach
    public void cleanUp() {
        final String like = PREFIX + "%";
        jdbcTemplate.update("DELETE FROM rule_condition WHERE rule_id IN (SELECT id FROM rule WHERE rule_name LIKE ?)", like);
        jdbcTemplate.update("DELETE FROM selector_condition WHERE selector_id IN (SELECT id FROM selector WHERE selector_name LIKE ?)", like);
        jdbcTemplate.update("DELETE FROM rule WHERE rule_name LIKE ?", like);
        jdbcTemplate.update("DELETE FROM selector WHERE selector_name LIKE ?", like);
        jdbcTemplate.update("DELETE FROM data_permission WHERE user_id LIKE ?", like);
        jdbcTemplate.update("DELETE FROM permission WHERE object_id LIKE ?", like);
        jdbcTemplate.update("DELETE FROM namespace_user_role WHERE user_id LIKE ?", like);
        jdbcTemplate.update("DELETE FROM namespace_user_rel WHERE user_id LIKE ?", like);
        jdbcTemplate.update("DELETE FROM user_role WHERE user_id LIKE ?", like);
        jdbcTemplate.update("DELETE FROM role WHERE id LIKE ?", like);
        jdbcTemplate.update("DELETE FROM dashboard_user WHERE id LIKE ?", like);
        jdbcTemplate.update("DELETE FROM namespace WHERE namespace_id LIKE ?", like);
    }

    @Test
    public void testNamespaceRolesAllowWritesOnlyInTheirNamespace() throws Exception {
        final String token = loginAsEditorInAAndReaderInB();

        assertWritesAllowed(token, NAMESPACE_A, dividePluginId);
        assertWritesAllowed(token, NAMESPACE_A, grpcPluginId);
        assertWritesDenied(token, NAMESPACE_B, dividePluginId);
        assertWritesDenied(token, NAMESPACE_C, dividePluginId);
    }

    @Test
    public void testBatchAcrossNamespacesIsRejectedAsAWhole() throws Exception {
        final String token = loginAsEditorInAAndReaderInB();
        final String selectorA = createSelector(adminToken, NAMESPACE_A, dividePluginId);
        final String selectorB = createSelector(adminToken, NAMESPACE_B, dividePluginId);
        final String ruleA = createRule(adminToken, NAMESPACE_A, selectorA);
        final String ruleB = createRule(adminToken, NAMESPACE_B, selectorB);

        // whichever namespace the request names, the object of namespace B refuses the whole batch
        for (String requested : new String[] {NAMESPACE_A, NAMESPACE_B}) {
            assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/selector/batchEnabled", batch(requested, false, selectorA, selectorB)));
            assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.DELETE, "/selector/batch", batch(requested, null, selectorA, selectorB)));
            assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/rule/batchEnabled", batch(requested, false, ruleA, ruleB)));
        }
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.DELETE, "/rule/batch", batch(NAMESPACE_B, null, ruleA, ruleB)));
        for (String id : new String[] {selectorA, selectorB}) {
            assertTrue(isEnabled("selector", id), id);
        }
        for (String id : new String[] {ruleA, ruleB}) {
            assertTrue(isEnabled("rule", id), id);
        }

        // a rule delete only authorizes and deletes the rules of the requested namespace, as it did before
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.DELETE, "/rule/batch", batch(NAMESPACE_A, null, ruleA, ruleB)));
        assertFalse(exists("rule", ruleA));
        assertTrue(isEnabled("rule", ruleB));
    }

    @Test
    public void testRuleCannotLeaveTheNamespaceItIsAuthorizedIn() throws Exception {
        final String token = loginAsEditorInAAndReaderInB();
        final String selectorA = createSelector(adminToken, NAMESPACE_A, dividePluginId);
        final String selectorB = createSelector(adminToken, NAMESPACE_B, dividePluginId);
        final String ruleA = createRule(token, NAMESPACE_A, selectorA);

        // the update is authorized in namespace A, where the rule is stored, so it cannot move the rule under namespace B
        assertEquals(CommonErrorCode.ERROR, send(token, HttpMethod.PUT, "/rule/" + ruleA, rule(NAMESPACE_A, selectorB, nextName())));
        assertEquals(selectorA, jdbcTemplate.queryForObject("SELECT selector_id FROM rule WHERE id = ?", String.class, ruleA));

        // the create is authorized in namespace A, where the selector is stored, so it cannot store the rule in namespace B
        final String escapedRule = nextName();
        assertEquals(CommonErrorCode.ERROR, send(token, HttpMethod.POST, "/rule", rule(NAMESPACE_B, selectorA, escapedRule)));
        assertEquals(0, count("rule", escapedRule));
    }

    @Test
    public void testPluginGrantsOfANamespaceRoleAreLimitedToThatPluginAndNamespace() throws Exception {
        final String role = createRole("divide", DIVIDE_GRANTS);
        final String user = createUser("divide-in-a");
        bindInNamespace(user, NAMESPACE_A, role);
        final String token = login(user);

        assertWritesAllowed(token, NAMESPACE_A, dividePluginId);
        assertWritesDenied(token, NAMESPACE_A, grpcPluginId);
        assertWritesDenied(token, NAMESPACE_B, dividePluginId);
    }

    @Test
    public void testPermissionMenuFollowsTheNamespace() throws Exception {
        final String token = loginAsEditorInAAndReaderInB();

        final String menuOfA = permissionMenu(token, NAMESPACE_A);
        final String menuOfB = permissionMenu(token, NAMESPACE_B);
        assertEquals(CommonErrorCode.SUCCESSFUL, JsonPath.<Integer>read(menuOfA, "$.code"));
        assertEquals(CommonErrorCode.SUCCESSFUL, JsonPath.<Integer>read(menuOfB, "$.code"));
        final List<String> authOfA = JsonPath.read(menuOfA, "$.data.currentAuth[*].perms");
        final List<String> authOfB = JsonPath.read(menuOfB, "$.data.currentAuth[*].perms");
        assertTrue(authOfA.contains(EDIT), authOfA.toString());
        assertFalse(authOfA.contains(LIST), authOfA.toString());
        assertTrue(authOfB.contains(LIST), authOfB.toString());
        assertFalse(authOfB.contains(EDIT), authOfB.toString());
        assertNotNull(JsonPath.read(menuOfA, "$.data.menu"));
        assertFalse(JsonPath.<List<String>>read(menuOfA, "$.data.allAuth[*].perms").isEmpty());

        // no role reaches the user in namespace C, so there is no menu to return, as for a user without any role
        assertEquals(CommonErrorCode.ERROR, JsonPath.<Integer>read(permissionMenu(token, NAMESPACE_C), "$.code"));
    }

    @Test
    public void testPermissionMenuAddsTheNamespaceRoleToTheGlobalRole() throws Exception {
        final String user = createUser("reader-and-editor");
        bindGlobally(user, createRole("reader", READ_ONLY_GRANTS));
        bindInNamespace(user, NAMESPACE_A, createRole("editor", EDITOR_GRANTS));
        final String token = login(user);

        final List<String> authOfA = JsonPath.read(permissionMenu(token, NAMESPACE_A), "$.data.currentAuth[*].perms");
        final List<String> authOfB = JsonPath.read(permissionMenu(token, NAMESPACE_B), "$.data.currentAuth[*].perms");
        assertTrue(authOfA.contains(LIST) && authOfA.contains(EDIT), authOfA.toString());
        assertTrue(authOfB.contains(LIST), authOfB.toString());
        assertFalse(authOfB.contains(EDIT), authOfB.toString());
    }

    @Test
    public void testBindingsDoNotOutliveTheirNamespace() throws Exception {
        final String token = loginAsEditorInAAndReaderInB();

        assertEquals(CommonErrorCode.SUCCESSFUL, send(adminToken, HttpMethod.DELETE, "/namespace/batch", "[\"" + NAMESPACE_A + "\"]"));
        assertEquals(0, jdbcTemplate.queryForObject("SELECT COUNT(1) FROM namespace_user_role WHERE namespace_id = ?", Integer.class, NAMESPACE_A));

        // a namespace created later under the same namespace id does not inherit the bindings of the deleted one
        insertNamespace(NAMESPACE_A);
        assertWritesDenied(token, NAMESPACE_A, dividePluginId);
    }

    @Test
    public void testLegacyGlobalEditorStillWritesEveryNamespace() throws Exception {
        final String user = createUser("global-editor");
        bindGlobally(user, createRole("editor", EDITOR_GRANTS));
        final String token = login(user);

        for (String namespace : NAMESPACES) {
            assertWritesAllowed(token, namespace, dividePluginId);
            assertWritesAllowed(token, namespace, grpcPluginId);
        }
        assertBatchAcrossNamespacesOnlyTouchesTheRequestedNamespace(token);
    }

    @Test
    public void testAdminStillWritesEveryNamespace() throws Exception {
        for (String namespace : NAMESPACES) {
            assertWritesAllowed(adminToken, namespace, dividePluginId);
            assertWritesAllowed(adminToken, namespace, grpcPluginId);
        }
        assertBatchAcrossNamespacesOnlyTouchesTheRequestedNamespace(adminToken);
    }

    @Test
    public void testGlobalPluginGrantsStillApplyInEveryNamespace() throws Exception {
        final String user = createUser("global-divide");
        bindGlobally(user, createRole("divide", DIVIDE_GRANTS));
        final String token = login(user);

        for (String namespace : NAMESPACES) {
            assertWritesAllowed(token, namespace, dividePluginId);
            assertWritesDenied(token, namespace, grpcPluginId);
        }
    }

    private String loginAsEditorInAAndReaderInB() throws Exception {
        final String user = createUser("scoped");
        bindInNamespace(user, NAMESPACE_A, createRole("editor", EDITOR_GRANTS));
        bindInNamespace(user, NAMESPACE_B, createRole("reader", READ_ONLY_GRANTS));
        return login(user);
    }

    private void assertWritesAllowed(final String token, final String namespace, final String pluginId) throws Exception {
        final String selectorName = nextName();
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/selector", selector(namespace, pluginId, selectorName)));
        final String selectorId = idOf("selector", selectorName);
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.PUT, "/selector/" + selectorId, selector(namespace, pluginId, selectorName)));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/selector/batchEnabled", batch(namespace, false, selectorId)));
        assertFalse(isEnabled("selector", selectorId));

        final String ruleName = nextName();
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/rule", rule(namespace, selectorId, ruleName)));
        final String ruleId = idOf("rule", ruleName);
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.PUT, "/rule/" + ruleId, rule(namespace, selectorId, ruleName)));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/rule/batchEnabled", batch(namespace, false, ruleId)));
        assertFalse(isEnabled("rule", ruleId));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.DELETE, "/rule/batch", batch(namespace, null, ruleId)));
        assertFalse(exists("rule", ruleId));

        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.DELETE, "/selector/batch", batch(namespace, null, selectorId)));
        assertFalse(exists("selector", selectorId));
    }

    private void assertWritesDenied(final String token, final String namespace, final String pluginId) throws Exception {
        final String selectorId = createSelector(adminToken, namespace, pluginId);
        final String ruleId = createRule(adminToken, namespace, selectorId);
        final String deniedSelector = nextName();
        final String deniedRule = nextName();

        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/selector", selector(namespace, pluginId, deniedSelector)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.PUT, "/selector/" + selectorId, selector(namespace, pluginId, deniedSelector)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/selector/batchEnabled", batch(namespace, false, selectorId)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.DELETE, "/selector/batch", batch(namespace, null, selectorId)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/rule", rule(namespace, selectorId, deniedRule)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.PUT, "/rule/" + ruleId, rule(namespace, selectorId, deniedRule)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/rule/batchEnabled", batch(namespace, false, ruleId)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.DELETE, "/rule/batch", batch(namespace, null, ruleId)));

        assertEquals(0, count("selector", deniedSelector));
        assertEquals(0, count("rule", deniedRule));
        assertTrue(isEnabled("selector", selectorId));
        assertTrue(isEnabled("rule", ruleId));
    }

    /**
     * The behavior that existed before namespace roles: every id is authorized, then the objects outside the
     * namespace named by the request are skipped, except by the selector delete, which ignores that namespace.
     */
    private void assertBatchAcrossNamespacesOnlyTouchesTheRequestedNamespace(final String token) throws Exception {
        final String selectorA = createSelector(adminToken, NAMESPACE_A, dividePluginId);
        final String selectorB = createSelector(adminToken, NAMESPACE_B, dividePluginId);
        final String ruleA = createRule(adminToken, NAMESPACE_A, selectorA);
        final String ruleB = createRule(adminToken, NAMESPACE_B, selectorB);

        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/selector/batchEnabled", batch(NAMESPACE_A, false, selectorA, selectorB)));
        assertFalse(isEnabled("selector", selectorA));
        assertTrue(isEnabled("selector", selectorB));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/rule/batchEnabled", batch(NAMESPACE_A, false, ruleA, ruleB)));
        assertFalse(isEnabled("rule", ruleA));
        assertTrue(isEnabled("rule", ruleB));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.DELETE, "/rule/batch", batch(NAMESPACE_A, null, ruleA, ruleB)));
        assertFalse(exists("rule", ruleA));
        assertTrue(exists("rule", ruleB));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.DELETE, "/selector/batch", batch(NAMESPACE_A, null, selectorA, selectorB)));
        assertFalse(exists("selector", selectorA));
        assertFalse(exists("selector", selectorB));
    }

    private String createSelector(final String token, final String namespace, final String pluginId) throws Exception {
        final String name = nextName();
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/selector", selector(namespace, pluginId, name)));
        return idOf("selector", name);
    }

    private String createRule(final String token, final String namespace, final String selectorId) throws Exception {
        final String name = nextName();
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/rule", rule(namespace, selectorId, name)));
        return idOf("rule", name);
    }

    private String createRole(final String name, final String... grants) {
        final String id = PREFIX + name;
        jdbcTemplate.update("INSERT INTO role (id, role_name, description) VALUES (?, ?, ?)", id, id, id);
        for (String grant : grants) {
            // the resource rows are the ones the application created
            assertEquals(1, jdbcTemplate.update("INSERT INTO permission (id, object_id, resource_id) SELECT ?, ?, id FROM resource WHERE perms = ?",
                    nextName(), id, grant), grant);
        }
        return id;
    }

    private String createUser(final String name) {
        final String id = PREFIX + name;
        jdbcTemplate.update("INSERT INTO dashboard_user (id, user_name, password, role, enabled)"
                + " SELECT ?, ?, password, 0, 1 FROM dashboard_user WHERE user_name = 'admin'", id, id);
        // membership of every namespace, so that only the role bindings differ between the namespaces
        for (String namespace : NAMESPACES) {
            jdbcTemplate.update("INSERT INTO namespace_user_rel (id, namespace_id, user_id) VALUES (?, ?, ?)", nextName(), namespace, id);
        }
        return id;
    }

    private void insertNamespace(final String namespace) {
        jdbcTemplate.update("INSERT INTO namespace (id, namespace_id, name, description) VALUES (?, ?, ?, ?)", namespace, namespace, namespace, namespace);
    }

    private void bindGlobally(final String userId, final String roleId) {
        jdbcTemplate.update("INSERT INTO user_role (id, user_id, role_id) VALUES (?, ?, ?)", nextName(), userId, roleId);
    }

    private void bindInNamespace(final String userId, final String namespace, final String roleId) {
        jdbcTemplate.update("INSERT INTO namespace_user_role (id, namespace_id, user_id, role_id) VALUES (?, ?, ?, ?)", nextName(), namespace, userId, roleId);
    }

    private String login(final String userName) throws Exception {
        final String body = mockMvc.perform(MockMvcRequestBuilders.post("/platform/login")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content("{\"userName\":\"" + userName + "\",\"password\":\"" + PASSWORD + "\"}"))
                .andReturn().getResponse().getContentAsString();
        return JsonPath.read(body, "$.data.token");
    }

    private int send(final String token, final HttpMethod method, final String path, final String body) throws Exception {
        final String response = mockMvc.perform(MockMvcRequestBuilders.request(method, path)
                        .header(Constants.X_ACCESS_TOKEN, token)
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(body))
                .andReturn().getResponse().getContentAsString();
        return JsonPath.read(response, "$.code");
    }

    private String permissionMenu(final String token, final String namespace) throws Exception {
        return mockMvc.perform(MockMvcRequestBuilders.get("/permission/getUserPermissionByNamespace")
                        .header(Constants.X_ACCESS_TOKEN, token)
                        .param("namespaceId", namespace))
                .andReturn().getResponse().getContentAsString();
    }

    private String selector(final String namespace, final String pluginId, final String name) {
        return "{\"pluginId\":\"" + pluginId + "\",\"name\":\"" + name + "\",\"type\":1,\"matchMode\":0,\"sort\":1,"
                + "\"enabled\":true,\"logged\":true,\"continued\":true,\"matchRestful\":false,\"handle\":\"\","
                + "\"namespaceId\":\"" + namespace + "\",\"selectorConditions\":[" + CONDITION + "]}";
    }

    private String rule(final String namespace, final String selectorId, final String name) {
        return "{\"selectorId\":\"" + selectorId + "\",\"name\":\"" + name + "\",\"matchMode\":0,\"sort\":1,"
                + "\"enabled\":true,\"logged\":true,\"matchRestful\":false,\"handle\":\"\","
                + "\"namespaceId\":\"" + namespace + "\",\"ruleConditions\":[" + CONDITION + "]}";
    }

    private String batch(final String namespace, final Boolean enabled, final String... ids) {
        return "{\"ids\":[\"" + String.join("\",\"", ids) + "\"],"
                + (Objects.isNull(enabled) ? "" : "\"enabled\":" + enabled + ",")
                + "\"namespaceId\":\"" + namespace + "\"}";
    }

    private String nextName() {
        return PREFIX + sequence++;
    }

    private String idOf(final String table, final String name) {
        return jdbcTemplate.queryForObject("SELECT id FROM " + table + " WHERE " + table + "_name = ?", String.class, name);
    }

    private int count(final String table, final String name) {
        return jdbcTemplate.queryForObject("SELECT COUNT(*) FROM " + table + " WHERE " + table + "_name = ?", Integer.class, name);
    }

    private boolean exists(final String table, final String id) {
        return jdbcTemplate.queryForObject("SELECT COUNT(*) FROM " + table + " WHERE id = ?", Integer.class, id) > 0;
    }

    private boolean isEnabled(final String table, final String id) {
        return jdbcTemplate.queryForObject("SELECT COUNT(*) FROM " + table + " WHERE id = ? AND enabled = 1", Integer.class, id) > 0;
    }
}
