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
import org.apache.shenyu.admin.utils.ShenyuResultMessage;
import org.apache.shenyu.common.constant.AdminConstants;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.exception.CommonErrorCode;
import org.apache.shiro.web.servlet.AbstractShiroFilter;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.http.HttpMethod;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.mock.web.MockHttpServletResponse;
import org.springframework.mock.web.MockMultipartFile;
import org.springframework.test.context.TestPropertySource;
import org.springframework.test.web.servlet.MockMvc;
import org.springframework.test.web.servlet.request.MockMvcRequestBuilders;
import org.springframework.test.web.servlet.setup.MockMvcBuilders;
import org.springframework.web.context.WebApplicationContext;

import java.util.Objects;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.jsonPath;

/**
 * The operations on the resources of a namespace that are authorized in the service against the namespace
 * of the object, checked with the Shiro filter, a real login and the grants stored in the database.
 *
 * <p>The user of the scenario has no global role, an editor role bound in namespace A,
 * a read-only role bound in namespace B and no role in namespace C.
 *
 * <p>The white list of the test configuration leaves {@code /configs/**} to anonymous callers, which the
 * configuration the application ships does not, so it is narrowed here to the login.
 */
@TestPropertySource(properties = "shenyu.shiro.white-list[0]=/platform/login")
public final class NamespaceScopedResourcePermissionIntegrationTest extends AbstractSpringIntegrationTest {

    private static final String PREFIX = "ns-res-it-";

    private static final String NAMESPACE_A = PREFIX + "a";

    private static final String NAMESPACE_B = PREFIX + "b";

    private static final String NAMESPACE_C = PREFIX + "c";

    private static final String[] NAMESPACES = {NAMESPACE_A, NAMESPACE_B, NAMESPACE_C};

    private static final String PASSWORD = "123456";

    private static final String[] EDITOR_GRANTS = {"system:plugin:edit", "system:plugin:disable", "system:plugin:delete", "system:plugin:modify",
        "system:meta:add", "system:meta:edit", "system:meta:delete", "system:meta:disable", "system:meta:list", "system:meta:modify",
        "system:authen:add", "system:authen:edit", "system:authen:editResourceDetails", "system:authen:delete", "system:authen:disable",
        "system:authen:open", "system:authen:list", "system:authen:modify",
        "system:manager:exportConfig", "system:manager:importConfig"};

    private static final String[] READ_ONLY_GRANTS = {"system:plugin:list", "system:meta:list", "system:authen:list"};

    private static final String META_DATA_LIST = "/meta-data/queryList?currentPage=1&pageSize=10";

    private static final String APP_AUTH_LIST = "/appAuth/findPageByQuery?currentPage=1&pageSize=10";

    private static final String APP_AUTH_PATH = "/ns-res-it/auth-path";

    private static final String SCOPED_USER = PREFIX + "scoped";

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
            jdbcTemplate.update("INSERT INTO namespace (id, namespace_id, name, description) VALUES (?, ?, ?, ?)", namespace, namespace, namespace, namespace);
        }
        adminToken = login("admin");
    }

    @AfterEach
    public void cleanUp() {
        final String like = PREFIX + "%";
        jdbcTemplate.update("DELETE FROM namespace_plugin_rel WHERE namespace_id LIKE ?", like);
        jdbcTemplate.update("DELETE FROM meta_data WHERE namespace_id LIKE ?", like);
        jdbcTemplate.update("DELETE FROM auth_path WHERE auth_id IN (SELECT id FROM app_auth WHERE namespace_id LIKE ?)", like);
        jdbcTemplate.update("DELETE FROM auth_param WHERE auth_id IN (SELECT id FROM app_auth WHERE namespace_id LIKE ?)", like);
        jdbcTemplate.update("DELETE FROM app_auth WHERE namespace_id LIKE ?", like);
        jdbcTemplate.update("DELETE FROM discovery_upstream WHERE namespace_id LIKE ?", like);
        jdbcTemplate.update("DELETE FROM discovery_rel WHERE selector_id LIKE ?", like);
        jdbcTemplate.update("DELETE FROM discovery_handler WHERE discovery_id LIKE ?", like);
        jdbcTemplate.update("DELETE FROM discovery WHERE namespace_id LIKE ?", like);
        jdbcTemplate.update("DELETE FROM selector_condition WHERE selector_id LIKE ?", like);
        jdbcTemplate.update("DELETE FROM selector WHERE namespace_id LIKE ?", like);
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
    public void testNamespaceRolesAllowOperationsOnlyInTheirNamespace() throws Exception {
        final String token = loginAsEditorInAAndReaderInB();

        assertNamespacePluginOperationsAllowed(token, NAMESPACE_A);
        assertNamespacePluginOperationsDenied(token, NAMESPACE_B);
        assertNamespacePluginOperationsDenied(token, NAMESPACE_C);

        assertMetaDataOperationsAllowed(token, NAMESPACE_A);
        assertMetaDataWritesDenied(token, NAMESPACE_B);
        assertMetaDataWritesDenied(token, NAMESPACE_C);
        // the read-only role lists the namespace it is bound in, and nothing reaches the user in namespace C
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.GET, META_DATA_LIST + "&namespaceId=" + NAMESPACE_B, ""));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.GET, META_DATA_LIST + "&namespaceId=" + NAMESPACE_C, ""));
        assertMetaDataOperationsAcrossNamespaces(token, CommonErrorCode.TOKEN_NO_PERMISSION);

        assertAppAuthOperationsAllowed(token, NAMESPACE_A);
        assertAppAuthWritesDenied(token, NAMESPACE_B);
        assertAppAuthWritesDenied(token, NAMESPACE_C);
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.GET, APP_AUTH_LIST + "&namespaceId=" + NAMESPACE_B, ""));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.GET, APP_AUTH_LIST + "&namespaceId=" + NAMESPACE_C, ""));
        // the sync of the auths of every namespace keeps its annotation, so only a global role reaches it
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/appAuth/syncData", ""));

        assertDiscoveryOperationsAllowed(token, NAMESPACE_A);
        assertDiscoveryOperationsDenied(token, NAMESPACE_B);
        assertDiscoveryOperationsDenied(token, NAMESPACE_C);

        assertSelectorExportAllowed(token, SCOPED_USER, NAMESPACE_A);
        assertExportsDenied(token, NAMESPACE_B);
        assertExportsDenied(token, NAMESPACE_C);
        // the export of a namespace also exports global plugin templates, handles and dictionaries, so it is left to the global
        // roles with the export of every namespace and the import
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, export(token, HttpMethod.GET, "/configs/exportByNamespace?namespace=" + NAMESPACE_A, ""));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, export(token, HttpMethod.GET, "/configs/exportByNamespace", ""));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, export(token, HttpMethod.GET, "/configs/export", ""));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, importInto(token, NAMESPACE_A, new byte[] {1}));
    }

    @Test
    public void testUsersWithoutTheGrantsAreRefused() throws Exception {
        final String withoutRole = login(createUser("without-role"));
        final String reader = createUser("global-reader");
        bindGlobally(reader, createRole("reader", READ_ONLY_GRANTS));
        final String globalReader = login(reader);

        for (String token : new String[] {withoutRole, globalReader}) {
            assertNamespacePluginOperationsDenied(token, NAMESPACE_A);
            assertMetaDataWritesDenied(token, NAMESPACE_A);
        }
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(withoutRole, HttpMethod.GET, META_DATA_LIST + "&namespaceId=" + NAMESPACE_A, ""));
        assertMetaDataOperationsAcrossNamespaces(withoutRole, CommonErrorCode.TOKEN_NO_PERMISSION);
        for (String token : new String[] {withoutRole, globalReader}) {
            assertAppAuthWritesDenied(token, NAMESPACE_A);
        }
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(withoutRole, HttpMethod.GET, APP_AUTH_LIST + "&namespaceId=" + NAMESPACE_A, ""));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(withoutRole, HttpMethod.POST, "/appAuth/syncData", ""));
        for (String token : new String[] {withoutRole, globalReader}) {
            assertDiscoveryOperationsDenied(token, NAMESPACE_A);
            assertExportsDenied(token, NAMESPACE_A);
            assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, export(token, HttpMethod.GET, "/configs/export", ""));
            assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, importInto(token, NAMESPACE_A, new byte[] {1}));
        }
    }

    @Test
    public void testLegacyGlobalRoleStillOperatesEveryNamespace() throws Exception {
        final String user = createUser("global-editor");
        bindGlobally(user, createRole("editor", EDITOR_GRANTS));
        final String token = login(user);

        for (String namespace : NAMESPACES) {
            assertNamespacePluginOperationsAllowed(token, namespace);
            assertMetaDataOperationsAllowed(token, namespace);
        }
        assertNamespacePluginBatchOnlyTouchesTheRequestedNamespace(token);
        assertMetaDataBatchOnlyTouchesTheRequestedNamespace(token);
        assertMetaDataOperationsAcrossNamespaces(token, CommonErrorCode.SUCCESSFUL);
        for (String namespace : NAMESPACES) {
            assertAppAuthOperationsAllowed(token, namespace);
        }
        assertAppAuthBatchAcrossNamespacesAllowed(token);
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/appAuth/syncData", ""));
        for (String namespace : NAMESPACES) {
            assertDiscoveryOperationsAllowed(token, namespace);
            assertExportsAllowed(token, user, namespace);
        }
        assertExportOfEveryNamespaceAndImportAllowed(token);
    }

    @Test
    public void testAdminStillOperatesEveryNamespace() throws Exception {
        for (String namespace : NAMESPACES) {
            assertNamespacePluginOperationsAllowed(adminToken, namespace);
            assertMetaDataOperationsAllowed(adminToken, namespace);
        }
        assertNamespacePluginBatchOnlyTouchesTheRequestedNamespace(adminToken);
        assertMetaDataBatchOnlyTouchesTheRequestedNamespace(adminToken);
        assertMetaDataOperationsAcrossNamespaces(adminToken, CommonErrorCode.SUCCESSFUL);
        for (String namespace : NAMESPACES) {
            assertAppAuthOperationsAllowed(adminToken, namespace);
        }
        assertAppAuthBatchAcrossNamespacesAllowed(adminToken);
        assertEquals(CommonErrorCode.SUCCESSFUL, send(adminToken, HttpMethod.POST, "/appAuth/syncData", ""));
        for (String namespace : NAMESPACES) {
            assertDiscoveryOperationsAllowed(adminToken, namespace);
            assertExportsAllowed(adminToken, null, namespace);
        }
        assertExportOfEveryNamespaceAndImportAllowed(adminToken);
    }

    @Test
    public void testNamespacePluginReadsRequireListInTheRequestedNamespace() throws Exception {
        final String token = loginAsEditorInAAndReaderInB();
        createNamespacePlugin(NAMESPACE_B, dividePluginId);
        createNamespacePlugin(NAMESPACE_C, dividePluginId);

        assertNamespacePluginReads(token, NAMESPACE_B, CommonErrorCode.SUCCESSFUL);
        assertNamespacePluginReads(token, NAMESPACE_C, CommonErrorCode.TOKEN_NO_PERMISSION);
    }

    @Test
    public void testNamespacePluginPermissionLookupDoesNotConsumePage() throws Exception {
        final String token = loginAsEditorInAAndReaderInB();
        createNamespacePlugin(NAMESPACE_B, dividePluginId);
        createNamespacePlugin(NAMESPACE_B, grpcPluginId);

        assertListIsPaged(token, "/namespace-plugin?namespaceId=" + NAMESPACE_B, "namespace_plugin_rel", NAMESPACE_B);
    }

    @Test
    public void testNamespacePluginIsAuthorizedInTheNamespaceItIsStoredIn() throws Exception {
        final String token = loginAsEditorInAAndReaderInB();
        final String relationOfB = createNamespacePlugin(NAMESPACE_B, dividePluginId);

        // naming the namespace of the grant does not reach the relation of another namespace
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.PUT, "/namespace-plugin/" + relationOfB, namespacePlugin(NAMESPACE_A, dividePluginId)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.GET, "/namespace-plugin/" + relationOfB, ""));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.PUT, "/namespace-plugin/syncPluginData?id=" + relationOfB, ""));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.DELETE, "/namespace-plugin/batch", batch(NAMESPACE_B, null, relationOfB)));
        assertNamespacePluginBatchOnlyTouchesTheRequestedNamespace(token);
        assertTrue(exists("namespace_plugin_rel", relationOfB));
    }

    @Test
    public void testMetaDataIsAuthorizedInTheNamespaceItIsStoredIn() throws Exception {
        final String token = loginAsEditorInAAndReaderInB();
        final String metaDataOfA = createMetaData(NAMESPACE_A);
        final String metaDataOfB = createMetaData(NAMESPACE_B);
        final String pathOfA = jdbcTemplate.queryForObject("SELECT path FROM meta_data WHERE id = ?", String.class, metaDataOfA);
        final String pathOfB = jdbcTemplate.queryForObject("SELECT path FROM meta_data WHERE id = ?", String.class, metaDataOfB);

        // naming the namespace of the grant does not reach the metadata of another namespace
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/meta-data/createOrUpdate", metaData(metaDataOfB, NAMESPACE_A, pathOfB)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.GET, "/meta-data/" + metaDataOfB, ""));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.DELETE, "/meta-data/batchDeleted", batch(NAMESPACE_B, null, metaDataOfB)));
        // once authorized, an update naming another namespace is rejected
        for (String namespace : new String[] {NAMESPACE_B, "unknown-namespace"}) {
            assertMetaDataUpdateResult(token, metaData(metaDataOfA, namespace, "/" + nextName()),
                    HttpStatus.BAD_REQUEST.value(), ShenyuResultMessage.METADATA_NAMESPACE_MISMATCH);
        }
        assertEquals(pathOfA, jdbcTemplate.queryForObject("SELECT path FROM meta_data WHERE id = ?", String.class, metaDataOfA));
        assertMetaDataBatchOnlyTouchesTheRequestedNamespace(token);
        assertTrue(isEnabled("meta_data", metaDataOfB));
    }

    @Test
    public void testMissingMetaDataIsDisclosedOnlyAfterAuthorization() throws Exception {
        final String scoped = loginAsEditorInAAndReaderInB();
        final String existing = createMetaData(NAMESPACE_B);
        final String deleted = createMetaData(NAMESPACE_A);
        assertEquals(1, jdbcTemplate.update("DELETE FROM meta_data WHERE id = ?", deleted));
        final String path = "/" + nextName();
        for (String id : new String[] {existing, deleted}) {
            assertMetaDataUpdateResult(scoped, metaData(id, NAMESPACE_A, path),
                    CommonErrorCode.TOKEN_NO_PERMISSION, ShenyuResultMessage.TOKEN_HAS_NO_PERMISSION);
        }
        final String user = createUser("global-editor");
        bindGlobally(user, createRole("global-editor", "system:meta:edit"));
        assertMetaDataUpdateResult(login(user), metaData(deleted, NAMESPACE_A, path),
                CommonErrorCode.NOT_FOUND_EXCEPTION, AdminConstants.ID_NOT_EXIST);
        assertEquals(0, jdbcTemplate.queryForObject("SELECT COUNT(*) FROM meta_data WHERE path = ?", Integer.class, path));
        assertFalse(exists("meta_data", deleted));
    }

    private void assertMetaDataUpdateResult(final String token, final String body, final int code, final String message) throws Exception {
        mockMvc.perform(MockMvcRequestBuilders.post("/meta-data/createOrUpdate")
                        .header(Constants.X_ACCESS_TOKEN, token)
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(body))
                .andExpect(jsonPath("$.code").value(code))
                .andExpect(jsonPath("$.message").value(message));
    }

    @ParameterizedTest
    @ValueSource(strings = {"/appAuth/list/search", "/appAuth/list/search/adaptor"})
    public void testAppAuthSearchRequiresListPermission(final String path) throws Exception {
        final String token = loginAsEditorInAAndReaderInB();
        createAppAuth(NAMESPACE_C);
        final String body = "{\"pageNum\":1,\"pageSize\":1,\"condition\":%s}";
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, path, body.formatted("{\"namespaceId\":\"" + NAMESPACE_C + "\"}")));

        final String reader = createUser("global-reader");
        bindGlobally(reader, createRole("global-list", "system:authen:list"));
        final String globalToken = login(reader);
        for (String condition : new String[] {"{}", "{\"namespaceId\":null}", "{\"namespaceId\":\"\"}", "{\"namespaceId\":\" \"}"}) {
            assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, path, body.formatted(condition)));
            assertEquals(CommonErrorCode.SUCCESSFUL, send(globalToken, HttpMethod.POST, path, body.formatted(condition)));
        }
        assertEquals(CommonErrorCode.SUCCESSFUL, send(adminToken, HttpMethod.POST, path, body.formatted("{}")));
        // A request on the same thread must not inherit the previous administrator's permissions.
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, path, body.formatted("{}")));
    }

    @ParameterizedTest
    @CsvSource({
        "/appAuth/list/search, $.data.list, $.data.pageNum, $.data.total",
        "/appAuth/list/search/adaptor, $.data.dataList, $.data.page.currentPage, $.data.page.totalCount"
    })
    public void testAppAuthSearchPagesOnlyTheRequestedNamespace(final String path, final String list, final String page, final String total) throws Exception {
        final String token = loginAsEditorInAAndReaderInB();
        createAppAuth(NAMESPACE_B);
        createAppAuth(NAMESPACE_B);
        createAppAuth(NAMESPACE_C);

        mockMvc.perform(MockMvcRequestBuilders.post(path)
                        .header(Constants.X_ACCESS_TOKEN, token)
                        .contentType(MediaType.APPLICATION_JSON)
                        .content("{\"pageNum\":2,\"pageSize\":1,\"condition\":{\"namespaceId\":\"" + NAMESPACE_B + "\"}}"))
                .andExpect(jsonPath("$.code").value(CommonErrorCode.SUCCESSFUL))
                .andExpect(jsonPath(page).value(2))
                .andExpect(jsonPath(total).value(2))
                .andExpect(jsonPath(list + ".length()").value(1))
                .andExpect(jsonPath(list + "[0].namespaceId").value(NAMESPACE_B))
                .andExpect(jsonPath(list + "[0].appSecret").doesNotExist());
    }

    @Test
    public void testAppAuthIsAuthorizedInTheNamespaceItIsStoredIn() throws Exception {
        final String token = loginAsEditorInAAndReaderInB();
        final String authOfA = createAppAuth(NAMESPACE_A);
        final String authOfB = createAppAuth(NAMESPACE_B);

        // naming the namespace of the grant does not reach the auth of another namespace
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/appAuth/updateDetail", appAuthDetail(authOfB, NAMESPACE_A)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/appAuth/apply", appAuthApply(appKeyOf(authOfB), NAMESPACE_A, nextName())));
        // once authorized, an update naming another namespace is rejected, so it is neither written nor published to that namespace
        assertRejectedAfterAuthorization(send(token, HttpMethod.POST, "/appAuth/updateDetail", appAuthDetail(authOfA, NAMESPACE_B)));
        assertNotEquals("detail", jdbcTemplate.queryForObject("SELECT app_secret FROM app_auth WHERE id = ?", String.class, authOfA));
        // one auth outside the grant refuses the whole batch, and nothing of it is written
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/appAuth/batchEnabled", batch(NAMESPACE_A, false, authOfA, authOfB)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/appAuth/batchOpened", batch(NAMESPACE_A, false, authOfA, authOfB)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/appAuth/batchDelete", idList(authOfA, authOfB)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/appAuth/batchDelete", idList(authOfA, PREFIX + "missing")));
        for (String id : new String[] {authOfA, authOfB}) {
            assertTrue(isEnabled("app_auth", id), id);
            assertTrue(isOpen(id), id);
        }
    }

    @Test
    public void testDiscoveryIsAuthorizedInTheNamespaceItIsStoredIn() throws Exception {
        final String token = loginAsEditorInAAndReaderInB();
        final String discoveryOfA = createDiscovery(NAMESPACE_A);
        final String discoveryOfB = createDiscovery(NAMESPACE_B);

        // naming the namespace of the grant does not reach the discovery of another namespace
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/discovery/insertOrUpdate", discovery(discoveryOfB, NAMESPACE_A, nextName())));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.DELETE, "/discovery/" + discoveryOfB + "?namespaceId=" + NAMESPACE_A, ""));
        // once authorized, a delete naming another namespace is rejected as it was before, and an update now as well
        assertRejectedAfterAuthorization(send(token, HttpMethod.DELETE, "/discovery/" + discoveryOfA + "?namespaceId=" + NAMESPACE_B, ""));
        final String nameOfA = jdbcTemplate.queryForObject("SELECT discovery_name FROM discovery WHERE id = ?", String.class, discoveryOfA);
        assertRejectedAfterAuthorization(send(token, HttpMethod.POST, "/discovery/insertOrUpdate", discovery(discoveryOfA, NAMESPACE_B, nextName())));
        assertEquals(nameOfA, jdbcTemplate.queryForObject("SELECT discovery_name FROM discovery WHERE id = ?", String.class, discoveryOfA));
        assertTrue(exists("discovery", discoveryOfA));
        assertTrue(exists("discovery", discoveryOfB));
    }

    @Test
    public void testSelectorExportIsAuthorizedInTheNamespaceTheSelectorsAreStoredIn() throws Exception {
        final String token = loginAsEditorInAAndReaderInB();
        final String selectorOfA = createExportableSelector(NAMESPACE_A, SCOPED_USER);
        final String selectorOfB = createExportableSelector(NAMESPACE_B, SCOPED_USER);

        // naming the namespace of the grant does not reach the selector of another namespace
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, export(token, HttpMethod.POST, "/configs/exportBySelectors", selectorExport(NAMESPACE_A, selectorOfB)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, export(token, HttpMethod.POST, "/configs/exportBySelectors", selectorExport(NAMESPACE_A, selectorOfA, selectorOfB)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, export(token, HttpMethod.POST, "/configs/exportBySelectors", selectorExport(NAMESPACE_A, PREFIX + "missing")));
        assertEquals(CommonErrorCode.SUCCESSFUL, export(token, HttpMethod.POST, "/configs/exportBySelectors", selectorExport(NAMESPACE_A, selectorOfA)));
    }

    private static void assertRejectedAfterAuthorization(final int code) {
        assertNotEquals(CommonErrorCode.SUCCESSFUL, code);
        assertNotEquals(CommonErrorCode.TOKEN_NO_PERMISSION, code);
    }

    private String loginAsEditorInAAndReaderInB() throws Exception {
        final String user = createUser("scoped");
        bindInNamespace(user, NAMESPACE_A, createRole("editor", EDITOR_GRANTS));
        bindInNamespace(user, NAMESPACE_B, createRole("reader", READ_ONLY_GRANTS));
        return login(user);
    }

    private void assertNamespacePluginReads(final String token, final String namespace, final int expected) throws Exception {
        assertEquals(expected, send(token, HttpMethod.GET, "/namespace-plugin?currentPage=1&pageSize=10&namespaceId=" + namespace, ""));
        assertEquals(expected, send(token, HttpMethod.GET, "/namespace-plugin/all/" + namespace, ""));
        assertEquals(expected, send(token, HttpMethod.GET, "/namespace-plugin/snapshot/active?namespaceId=" + namespace, ""));
        assertEquals(expected, send(token, HttpMethod.GET, "/namespace-plugin/listByNamespace?namespace=" + namespace, ""));
    }

    private void assertNamespacePluginOperationsAllowed(final String token, final String namespace) throws Exception {
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/namespace-plugin/" + namespace + "/" + grpcPluginId, ""));
        final String id = namespacePluginId(namespace, grpcPluginId);
        final boolean enabled = isEnabled("namespace_plugin_rel", id);

        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.GET, "/namespace-plugin/" + id, ""));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.PUT, "/namespace-plugin/" + id, namespacePlugin(namespace, grpcPluginId)));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/namespace-plugin/enabled", batch(namespace, !enabled, id)));
        assertEquals(!enabled, isEnabled("namespace_plugin_rel", id));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/namespace-plugin/enabledByNamespace", batch(namespace, enabled, grpcPluginId)));
        assertEquals(enabled, isEnabled("namespace_plugin_rel", id));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/namespace-plugin/syncPluginAll", "{\"namespaceId\":\"" + namespace + "\"}"));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.PUT, "/namespace-plugin/syncPluginData?id=" + id, ""));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.DELETE, "/namespace-plugin/batch", batch(namespace, null, id)));
        assertFalse(exists("namespace_plugin_rel", id));
    }

    private void assertNamespacePluginOperationsDenied(final String token, final String namespace) throws Exception {
        final String id = createNamespacePlugin(namespace, dividePluginId);
        final boolean enabled = isEnabled("namespace_plugin_rel", id);

        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/namespace-plugin/" + namespace + "/" + grpcPluginId, ""));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.GET, "/namespace-plugin/" + id, ""));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.PUT, "/namespace-plugin/" + id, namespacePlugin(namespace, dividePluginId)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/namespace-plugin/enabled", batch(namespace, !enabled, id)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/namespace-plugin/enabledByNamespace", batch(namespace, !enabled, dividePluginId)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/namespace-plugin/syncPluginAll", "{\"namespaceId\":\"" + namespace + "\"}"));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.PUT, "/namespace-plugin/syncPluginData?id=" + id, ""));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.DELETE, "/namespace-plugin/batch", batch(namespace, null, id)));

        assertEquals(0, countNamespacePlugins(namespace, grpcPluginId));
        assertEquals(enabled, isEnabled("namespace_plugin_rel", id));
        jdbcTemplate.update("DELETE FROM namespace_plugin_rel WHERE id = ?", id);
    }

    /**
     * The behavior that existed before namespace roles: a batch only reaches the relations of the namespace
     * the request names, so that namespace is the one the user has to be permitted in.
     */
    private void assertNamespacePluginBatchOnlyTouchesTheRequestedNamespace(final String token) throws Exception {
        final String relationOfA = createNamespacePlugin(NAMESPACE_A, grpcPluginId);
        final String relationOfC = createNamespacePlugin(NAMESPACE_C, grpcPluginId);
        final boolean enabled = isEnabled("namespace_plugin_rel", relationOfC);

        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/namespace-plugin/enabled", batch(NAMESPACE_A, !enabled, relationOfA, relationOfC)));
        assertEquals(!enabled, isEnabled("namespace_plugin_rel", relationOfA));
        assertEquals(enabled, isEnabled("namespace_plugin_rel", relationOfC));
        // nothing of the request belongs to the namespace it names, which is reported as it was before
        final int nothingMatched = send(token, HttpMethod.POST, "/namespace-plugin/enabled", batch(NAMESPACE_A, !enabled, relationOfC));
        assertNotEquals(CommonErrorCode.SUCCESSFUL, nothingMatched);
        assertNotEquals(CommonErrorCode.TOKEN_NO_PERMISSION, nothingMatched);
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.DELETE, "/namespace-plugin/batch", batch(NAMESPACE_A, null, relationOfA, relationOfC)));
        assertFalse(exists("namespace_plugin_rel", relationOfA));
        assertEquals(enabled, isEnabled("namespace_plugin_rel", relationOfC));
        jdbcTemplate.update("DELETE FROM namespace_plugin_rel WHERE id = ?", relationOfC);
    }

    private String createNamespacePlugin(final String namespace, final String pluginId) throws Exception {
        assertEquals(CommonErrorCode.SUCCESSFUL, send(adminToken, HttpMethod.POST, "/namespace-plugin/" + namespace + "/" + pluginId, ""));
        return namespacePluginId(namespace, pluginId);
    }

    private String namespacePluginId(final String namespace, final String pluginId) {
        return jdbcTemplate.queryForObject("SELECT id FROM namespace_plugin_rel WHERE namespace_id = ? AND plugin_id = ?", String.class, namespace, pluginId);
    }

    private int countNamespacePlugins(final String namespace, final String pluginId) {
        return jdbcTemplate.queryForObject("SELECT COUNT(*) FROM namespace_plugin_rel WHERE namespace_id = ? AND plugin_id = ?", Integer.class, namespace, pluginId);
    }

    private String namespacePlugin(final String namespace, final String pluginId) {
        return "{\"pluginId\":\"" + pluginId + "\",\"name\":\"" + (pluginId.equals(grpcPluginId) ? "grpc" : "divide") + "\","
                + "\"sort\":1,\"enabled\":true,\"namespaceId\":\"" + namespace + "\"}";
    }

    private void assertMetaDataOperationsAllowed(final String token, final String namespace) throws Exception {
        final String path = "/" + nextName();
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/meta-data/createOrUpdate", metaData(null, namespace, path)));
        final String id = metaDataId(path);

        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.GET, META_DATA_LIST + "&namespaceId=" + namespace, ""));
        createMetaData(namespace);
        assertListIsPaged(token, "/meta-data/queryList?namespaceId=" + namespace, "meta_data", namespace);
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.GET, "/meta-data/" + id, ""));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/meta-data/createOrUpdate", metaData(id, namespace, path)));
        final String updatedPath = "/" + nextName();
        assertMetaDataUpdateResult(token, metaData(id, namespace, updatedPath), CommonErrorCode.SUCCESSFUL, ShenyuResultMessage.UPDATE_SUCCESS);
        assertEquals(id, metaDataId(updatedPath));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/meta-data/batchEnabled", batch(namespace, false, id)));
        assertFalse(isEnabled("meta_data", id));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.DELETE, "/meta-data/batchDeleted", batch(namespace, null, id)));
        assertFalse(exists("meta_data", id));
    }

    private void assertMetaDataWritesDenied(final String token, final String namespace) throws Exception {
        final String id = createMetaData(namespace);
        final String path = jdbcTemplate.queryForObject("SELECT path FROM meta_data WHERE id = ?", String.class, id);
        final String deniedPath = "/" + nextName();

        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/meta-data/createOrUpdate", metaData(null, namespace, deniedPath)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/meta-data/createOrUpdate", metaData(id, namespace, path)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.GET, "/meta-data/" + id, ""));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/meta-data/batchEnabled", batch(namespace, false, id)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.DELETE, "/meta-data/batchDeleted", batch(namespace, null, id)));

        assertEquals(0, jdbcTemplate.queryForObject("SELECT COUNT(*) FROM meta_data WHERE path = ?", Integer.class, deniedPath));
        assertTrue(isEnabled("meta_data", id));
    }

    /**
     * The endpoints that read or sync the metadata of every namespace keep their annotation, so only a global role reaches them.
     */
    private void assertMetaDataOperationsAcrossNamespaces(final String token, final int expected) throws Exception {
        assertEquals(expected, send(token, HttpMethod.GET, "/meta-data/findAll", ""));
        assertEquals(expected, send(token, HttpMethod.GET, "/meta-data/findAllGroup", ""));
        assertEquals(expected, send(token, HttpMethod.POST, "/meta-data/syncData", ""));
    }

    /**
     * The behavior that existed before namespace roles: a batch only reaches the metadata of the namespace
     * the request names, so that namespace is the one the user has to be permitted in.
     */
    private void assertMetaDataBatchOnlyTouchesTheRequestedNamespace(final String token) throws Exception {
        final String metaDataOfA = createMetaData(NAMESPACE_A);
        final String metaDataOfC = createMetaData(NAMESPACE_C);

        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/meta-data/batchEnabled", batch(NAMESPACE_A, false, metaDataOfA, metaDataOfC)));
        assertFalse(isEnabled("meta_data", metaDataOfA));
        assertTrue(isEnabled("meta_data", metaDataOfC));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.DELETE, "/meta-data/batchDeleted", batch(NAMESPACE_A, null, metaDataOfA, metaDataOfC)));
        assertFalse(exists("meta_data", metaDataOfA));
        assertTrue(isEnabled("meta_data", metaDataOfC));
    }

    private String createMetaData(final String namespace) throws Exception {
        final String path = "/" + nextName();
        assertEquals(CommonErrorCode.SUCCESSFUL, send(adminToken, HttpMethod.POST, "/meta-data/createOrUpdate", metaData(null, namespace, path)));
        return metaDataId(path);
    }

    private String metaDataId(final String path) {
        return jdbcTemplate.queryForObject("SELECT id FROM meta_data WHERE path = ?", String.class, path);
    }

    private String metaData(final String id, final String namespace, final String path) {
        return "{" + (Objects.isNull(id) ? "" : "\"id\":\"" + id + "\",")
                + "\"appName\":\"" + PREFIX + "app\",\"path\":\"" + path + "\",\"rpcType\":\"http\","
                + "\"serviceName\":\"" + path + "\",\"methodName\":\"method\",\"enabled\":true,\"namespaceId\":\"" + namespace + "\"}";
    }

    private void assertAppAuthOperationsAllowed(final String token, final String namespace) throws Exception {
        final String userId = nextName();
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/appAuth/apply", appAuthApply(null, namespace, userId)));
        final String id = appAuthIdOf(userId);

        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.GET, APP_AUTH_LIST + "&namespaceId=" + namespace, ""));
        createAppAuth(namespace);
        assertListIsPaged(token, "/appAuth/findPageByQuery?namespaceId=" + namespace, "app_auth", namespace);
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.GET, "/appAuth/detail?id=" + id, ""));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.GET, "/appAuth/detailPath?id=" + id, ""));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/appAuth/apply", appAuthApply(appKeyOf(id), namespace, userId)));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/appAuth/updateSk", appAuthSecret(id, "changed")));
        assertEquals("changed", jdbcTemplate.queryForObject("SELECT app_secret FROM app_auth WHERE id = ?", String.class, id));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/appAuth/updateDetail", appAuthDetail(id, namespace)));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/appAuth/updateDetailPath", appAuthPaths(id)));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/appAuth/batchEnabled", batch(namespace, false, id)));
        assertFalse(isEnabled("app_auth", id));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/appAuth/batchOpened", batch(namespace, false, id)));
        assertFalse(isOpen(id));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/appAuth/batchDelete", idList(id)));
        assertFalse(exists("app_auth", id));
    }

    private void assertAppAuthWritesDenied(final String token, final String namespace) throws Exception {
        final String id = createAppAuth(namespace);
        final String secret = jdbcTemplate.queryForObject("SELECT app_secret FROM app_auth WHERE id = ?", String.class, id);
        final String deniedUserId = nextName();

        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/appAuth/apply", appAuthApply(null, namespace, deniedUserId)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/appAuth/apply", appAuthApply(appKeyOf(id), namespace, deniedUserId)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/appAuth/updateSk", appAuthSecret(id, "changed")));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.GET, "/appAuth/detail?id=" + id, ""));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.GET, "/appAuth/detailPath?id=" + id, ""));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/appAuth/updateDetail", appAuthDetail(id, namespace)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/appAuth/updateDetailPath", appAuthPaths(id)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/appAuth/batchEnabled", batch(namespace, false, id)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/appAuth/batchOpened", batch(namespace, false, id)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/appAuth/batchDelete", idList(id)));

        assertEquals(0, jdbcTemplate.queryForObject("SELECT COUNT(*) FROM app_auth WHERE user_id = ?", Integer.class, deniedUserId));
        assertEquals(secret, jdbcTemplate.queryForObject("SELECT app_secret FROM app_auth WHERE id = ?", String.class, id));
        assertTrue(isEnabled("app_auth", id));
        assertTrue(isOpen(id));
    }

    /**
     * The behavior that existed before namespace roles: the batch operations of auths take ids of any namespace.
     */
    private void assertAppAuthBatchAcrossNamespacesAllowed(final String token) throws Exception {
        final String authOfA = createAppAuth(NAMESPACE_A);
        final String authOfC = createAppAuth(NAMESPACE_C);

        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/appAuth/batchEnabled", batch(NAMESPACE_A, false, authOfA, authOfC)));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/appAuth/batchOpened", batch(NAMESPACE_A, false, authOfA, authOfC)));
        for (String id : new String[] {authOfA, authOfC}) {
            assertFalse(isEnabled("app_auth", id), id);
            assertFalse(isOpen(id), id);
        }
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/appAuth/batchDelete", idList(authOfA, authOfC)));
        assertFalse(exists("app_auth", authOfA));
        assertFalse(exists("app_auth", authOfC));
    }

    private String createAppAuth(final String namespace) throws Exception {
        final String userId = nextName();
        assertEquals(CommonErrorCode.SUCCESSFUL, send(adminToken, HttpMethod.POST, "/appAuth/apply", appAuthApply(null, namespace, userId)));
        return appAuthIdOf(userId);
    }

    private String appAuthIdOf(final String userId) {
        final String id = jdbcTemplate.queryForObject("SELECT id FROM app_auth WHERE user_id = ?", String.class, userId);
        // /appAuth/updateSk validates its app key with a lookup by id, so it only accepts an app key that equals the id of an auth
        jdbcTemplate.update("UPDATE app_auth SET app_key = id WHERE id = ?", id);
        return id;
    }

    private String appKeyOf(final String id) {
        return jdbcTemplate.queryForObject("SELECT app_key FROM app_auth WHERE id = ?", String.class, id);
    }

    private boolean isOpen(final String id) {
        return jdbcTemplate.queryForObject("SELECT COUNT(*) FROM app_auth WHERE id = ? AND open = 1", Integer.class, id) > 0;
    }

    private String appAuthApply(final String appKey, final String namespace, final String userId) {
        return "{" + (Objects.isNull(appKey) ? "" : "\"appKey\":\"" + appKey + "\",")
                + "\"userId\":\"" + userId + "\",\"phone\":\"1234567\",\"appName\":\"orders\",\"open\":true,"
                + "\"pathList\":[\"" + APP_AUTH_PATH + "\"],\"namespaceId\":\"" + namespace + "\"}";
    }

    private String appAuthSecret(final String id, final String secret) {
        return "{\"appKey\":\"" + appKeyOf(id) + "\",\"appSecret\":\"" + secret + "\"}";
    }

    private String appAuthDetail(final String id, final String namespace) {
        return "{\"id\":\"" + id + "\",\"appKey\":\"" + appKeyOf(id) + "\",\"appSecret\":\"detail\",\"phone\":\"1234567\","
                + "\"open\":true,\"enabled\":true,\"namespaceId\":\"" + namespace + "\"}";
    }

    private String appAuthPaths(final String id) {
        return "{\"id\":\"" + id + "\",\"authPathDTOList\":[{\"appName\":\"orders\",\"path\":\"" + APP_AUTH_PATH + "\",\"enabled\":true}]}";
    }

    private String idList(final String... ids) {
        return "[\"" + String.join("\",\"", ids) + "\"]";
    }

    private void assertDiscoveryOperationsAllowed(final String token, final String namespace) throws Exception {
        final String name = nextName();
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/discovery/insertOrUpdate", discovery(null, namespace, name)));
        final String id = discoveryId(name);

        final String renamed = nextName();
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.POST, "/discovery/insertOrUpdate", discovery(id, namespace, renamed)));
        assertEquals(id, discoveryId(renamed));
        assertEquals(CommonErrorCode.SUCCESSFUL, send(token, HttpMethod.DELETE, "/discovery/" + id + "?namespaceId=" + namespace, ""));
        assertFalse(exists("discovery", id));
    }

    private void assertDiscoveryOperationsDenied(final String token, final String namespace) throws Exception {
        final String id = createDiscovery(namespace);
        final String name = jdbcTemplate.queryForObject("SELECT discovery_name FROM discovery WHERE id = ?", String.class, id);
        final String deniedName = nextName();

        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/discovery/insertOrUpdate", discovery(null, namespace, deniedName)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.POST, "/discovery/insertOrUpdate", discovery(id, namespace, deniedName)));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, send(token, HttpMethod.DELETE, "/discovery/" + id + "?namespaceId=" + namespace, ""));

        assertEquals(0, jdbcTemplate.queryForObject("SELECT COUNT(*) FROM discovery WHERE discovery_name = ?", Integer.class, deniedName));
        assertEquals(id, discoveryId(name));
    }

    private String createDiscovery(final String namespace) throws Exception {
        final String name = nextName();
        assertEquals(CommonErrorCode.SUCCESSFUL, send(adminToken, HttpMethod.POST, "/discovery/insertOrUpdate", discovery(null, namespace, name)));
        return discoveryId(name);
    }

    private String discoveryId(final String name) {
        return jdbcTemplate.queryForObject("SELECT id FROM discovery WHERE discovery_name = ?", String.class, name);
    }

    private String discovery(final String id, final String namespace, final String name) {
        return "{" + (Objects.isNull(id) ? "" : "\"id\":\"" + id + "\",")
                + "\"level\":\"1\",\"name\":\"" + name + "\",\"pluginName\":\"divide\",\"type\":\"local\","
                + "\"serverList\":\"\",\"props\":\"{}\",\"namespaceId\":\"" + namespace + "\"}";
    }

    private void assertExportsAllowed(final String token, final String userId, final String namespace) throws Exception {
        assertEquals(CommonErrorCode.SUCCESSFUL, export(token, HttpMethod.GET, "/configs/exportByNamespace?namespace=" + namespace, ""));
        assertSelectorExportAllowed(token, userId, namespace);
    }

    private void assertSelectorExportAllowed(final String token, final String userId, final String namespace) throws Exception {
        final String selectorId = createExportableSelector(namespace, userId);
        assertEquals(CommonErrorCode.SUCCESSFUL, export(token, HttpMethod.POST, "/configs/exportBySelectors", selectorExport(namespace, selectorId)));
        removeExportableSelectors(namespace);
    }

    private void assertExportsDenied(final String token, final String namespace) throws Exception {
        final String selectorId = createExportableSelector(namespace, null);
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, export(token, HttpMethod.GET, "/configs/exportByNamespace?namespace=" + namespace, ""));
        assertEquals(CommonErrorCode.TOKEN_NO_PERMISSION, export(token, HttpMethod.POST, "/configs/exportBySelectors", selectorExport(namespace, selectorId)));
        removeExportableSelectors(namespace);
    }

    /**
     * The export of every namespace and the import keep their annotation, so a global role reaches them as before.
     */
    private void assertExportOfEveryNamespaceAndImportAllowed(final String token) throws Exception {
        // only the authorization is asserted: the export reads every namespace of a database other test classes write to as well
        assertNotEquals(CommonErrorCode.TOKEN_NO_PERMISSION, export(token, HttpMethod.GET, "/configs/export", ""));
        final byte[] archive = mockMvc.perform(MockMvcRequestBuilders.get("/configs/exportByNamespace")
                        .header(Constants.X_ACCESS_TOKEN, token)
                        .param("namespace", NAMESPACE_A))
                .andReturn().getResponse().getContentAsByteArray();
        assertNotEquals(CommonErrorCode.TOKEN_NO_PERMISSION, importInto(token, NAMESPACE_C, archive));
    }

    /**
     * A divide selector with a local discovery, which is what the export of selected selectors supports,
     * readable by the user through a data permission as the selector detail requires.
     */
    private String createExportableSelector(final String namespace, final String userId) {
        final String id = nextName();
        if (countNamespacePlugins(namespace, dividePluginId) == 0) {
            jdbcTemplate.update("INSERT INTO namespace_plugin_rel (id, namespace_id, plugin_id, enabled, config) VALUES (?, ?, ?, true, '{}')", nextName(), namespace, dividePluginId);
        }
        jdbcTemplate.update("INSERT INTO selector (id, plugin_id, selector_name, match_mode, selector_type, sort_code, handle, enabled, logged, continued, match_restful, namespace_id) "
                + "VALUES (?, ?, ?, 0, 1, 1, '[]', true, false, false, false, ?)", id, dividePluginId, id, namespace);
        jdbcTemplate.update("INSERT INTO selector_condition (id, selector_id, param_type, operator, param_name, param_value) VALUES (?, ?, 'uri', 'match', '/', '/ns-res-it/**')",
                nextName(), id);
        jdbcTemplate.update("INSERT INTO discovery (id, discovery_name, discovery_level, plugin_name, namespace_id, discovery_type, props) VALUES (?, ?, '0', 'divide', ?, 'local', '{}')",
                id, id, namespace);
        jdbcTemplate.update("INSERT INTO discovery_handler (id, discovery_id, handler, props) VALUES (?, ?, '{}', '{}')", id, id);
        jdbcTemplate.update("INSERT INTO discovery_rel (id, plugin_name, discovery_handler_id, selector_id, proxy_selector_id) VALUES (?, 'divide', ?, ?, '')", id, id, id);
        jdbcTemplate.update("INSERT INTO discovery_upstream (id, discovery_handler_id, namespace_id, protocol, upstream_url, upstream_status, weight, props) "
                + "VALUES (?, ?, ?, 'http', '127.0.0.1:18080', 0, 50, '{}')", id, id, namespace);
        if (Objects.nonNull(userId)) {
            jdbcTemplate.update("INSERT INTO data_permission (id, user_id, data_id, data_type) VALUES (?, ?, ?, 0)", nextName(), userId, id);
        }
        return id;
    }

    private void removeExportableSelectors(final String namespace) {
        jdbcTemplate.update("DELETE FROM discovery_upstream WHERE namespace_id = ?", namespace);
        jdbcTemplate.update("DELETE FROM discovery_rel WHERE selector_id IN (SELECT id FROM selector WHERE namespace_id = ?)", namespace);
        jdbcTemplate.update("DELETE FROM discovery_handler WHERE discovery_id IN (SELECT id FROM discovery WHERE namespace_id = ?)", namespace);
        jdbcTemplate.update("DELETE FROM discovery WHERE namespace_id = ?", namespace);
        jdbcTemplate.update("DELETE FROM selector_condition WHERE selector_id IN (SELECT id FROM selector WHERE namespace_id = ?)", namespace);
        jdbcTemplate.update("DELETE FROM selector WHERE namespace_id = ?", namespace);
        jdbcTemplate.update("DELETE FROM namespace_plugin_rel WHERE namespace_id = ? AND plugin_id = ?", namespace, dividePluginId);
    }

    private String selectorExport(final String namespace, final String... selectorIds) {
        return "{\"namespace\":\"" + namespace + "\",\"selectorIds\":" + idList(selectorIds) + "}";
    }

    /**
     * An export answers with the archive, and with a result only when it is refused or fails.
     */
    private int export(final String token, final HttpMethod method, final String path, final String body) throws Exception {
        final MockHttpServletResponse response = mockMvc.perform(MockMvcRequestBuilders.request(method, path)
                        .header(Constants.X_ACCESS_TOKEN, token)
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(body))
                .andReturn().getResponse();
        if (Objects.nonNull(response.getHeader("Content-Disposition"))) {
            return CommonErrorCode.SUCCESSFUL;
        }
        return JsonPath.read(response.getContentAsString(), "$.code");
    }

    private int importInto(final String token, final String namespace, final byte[] archive) throws Exception {
        final String response = mockMvc.perform(MockMvcRequestBuilders.multipart("/configs/import")
                        .file(new MockMultipartFile("file", archive))
                        .param("namespace", namespace)
                        .header(Constants.X_ACCESS_TOKEN, token))
                .andReturn().getResponse().getContentAsString();
        return JsonPath.read(response, "$.code");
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

    private String batch(final String namespace, final Boolean enabled, final String... ids) {
        return "{\"ids\":[\"" + String.join("\",\"", ids) + "\"],"
                + (Objects.isNull(enabled) ? "" : "\"enabled\":" + enabled + ",")
                + "\"namespaceId\":\"" + namespace + "\"}";
    }

    private String nextName() {
        return PREFIX + sequence++;
    }

    private boolean exists(final String table, final String id) {
        return jdbcTemplate.queryForObject("SELECT COUNT(*) FROM " + table + " WHERE id = ?", Integer.class, id) > 0;
    }

    private boolean isEnabled(final String table, final String id) {
        return jdbcTemplate.queryForObject("SELECT COUNT(*) FROM " + table + " WHERE id = ? AND enabled = 1", Integer.class, id) > 0;
    }

    /**
     * The list is authorized before it is paged: a page of one row limits the rows listed,
     * and not the grants that are looked up to authorize the request.
     */
    private void assertListIsPaged(final String token, final String path, final String table, final String namespace) throws Exception {
        final int total = jdbcTemplate.queryForObject("SELECT COUNT(*) FROM " + table + " WHERE namespace_id = ?", Integer.class, namespace);
        assertTrue(total > 1, "a page of one row has to leave rows out");
        final String response = mockMvc.perform(MockMvcRequestBuilders.get(path + "&currentPage=1&pageSize=1")
                        .header(Constants.X_ACCESS_TOKEN, token))
                .andReturn().getResponse().getContentAsString();
        assertEquals(CommonErrorCode.SUCCESSFUL, JsonPath.<Integer>read(response, "$.code"));
        assertEquals(total, JsonPath.<Integer>read(response, "$.data.page.totalCount"));
        assertEquals(1, JsonPath.<Integer>read(response, "$.data.dataList.length()"));
    }
}
