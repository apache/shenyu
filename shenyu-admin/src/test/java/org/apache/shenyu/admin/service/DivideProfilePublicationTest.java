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
import org.apache.shenyu.admin.exception.ShenyuAdminException;
import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.model.custom.UserInfo;
import org.apache.shenyu.admin.model.dto.NamespacePluginDTO;
import org.apache.shenyu.admin.model.dto.PluginDTO;
import org.apache.shenyu.admin.model.dto.RuleDTO;
import org.apache.shenyu.admin.service.configs.ConfigsImportContext;
import org.apache.shenyu.admin.service.permission.NamespacePermissionResolver;
import org.apache.shenyu.admin.utils.SessionUtil;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shiro.authz.UnauthorizedException;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.context.event.ApplicationEvents;
import org.springframework.test.context.event.RecordApplicationEvents;

import java.util.List;
import java.util.concurrent.CyclicBarrier;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

@RecordApplicationEvents
class DivideProfilePublicationTest extends AbstractSpringIntegrationTest {

    private static final String OPERATOR = "profile-operator";

    private static final String OUTSIDER = "profile-outsider";

    private static final String NAMESPACE = "profile-test-namespace";

    private static final String RELATION = "profile-test-relation";

    private static final String SELECTOR = "profile-test-selector";

    private static final String CANARY = """
            {"canary":{"enabled":true,"canaryLabels":{"release":"canary"},"stableLabels":{"release":"stable"}}}
            """.strip();

    @Resource
    private NamespacePluginService plugins;

    @Resource
    private PluginService templates;

    @Resource
    private RuleService rules;

    @Resource
    private NamespacePermissionResolver permissions;

    @Resource
    private JdbcTemplate jdbc;

    @Resource
    private ApplicationEvents events;

    private String divide;

    @BeforeEach
    void createService() {
        createUserAndRole(OPERATOR, List.of("system:plugin:edit"));
        jdbc.update("INSERT INTO namespace_user_rel (id,namespace_id,user_id) VALUES (?,?,?)", RELATION, NAMESPACE, OPERATOR);
        jdbc.update("INSERT INTO namespace_user_role (id,namespace_id,user_id,role_id) VALUES (?,?,?,?)", RELATION, NAMESPACE, OPERATOR, OPERATOR);
        signIn(OPERATOR);
        divide = pluginId("divide");
        jdbc.update("INSERT INTO namespace_plugin_rel (id,namespace_id,plugin_id,config,sort,enabled) VALUES (?,?,?,?,?,?)",
                RELATION, NAMESPACE, divide, "{}", 1, 1);
        addSelector(SELECTOR, NAMESPACE, divide);
    }

    @AfterEach
    void cleanUp() {
        SessionUtil.clean();
        jdbc.update("DELETE FROM namespace_user_role WHERE id = ?", RELATION);
        jdbc.update("DELETE FROM namespace_user_rel WHERE id = ?", RELATION);
        jdbc.update("DELETE FROM user_role WHERE id = ?", OUTSIDER);
        jdbc.update("DELETE FROM permission WHERE object_id IN (?,?)", OPERATOR, OUTSIDER);
        jdbc.update("DELETE FROM role WHERE id IN (?,?)", OPERATOR, OUTSIDER);
        jdbc.update("DELETE FROM dashboard_user WHERE id IN (?,?)", OPERATOR, OUTSIDER);
        jdbc.update("DELETE FROM rule WHERE namespace_id = ?", NAMESPACE);
        jdbc.update("DELETE FROM selector WHERE id IN (?,?,?)", SELECTOR, SELECTOR + "-other", SELECTOR + "-foreign");
        jdbc.update("DELETE FROM namespace_plugin_rel WHERE id = ?", RELATION);
    }

    @Test
    void validatesBeforePublicationAndFullSyncReadsTheCommittedNamespaceConfiguration() {
        String config = policy(SELECTOR);
        update(config);
        assertEquals(List.of(config), published());
        assertEquals(config, snapshot());
        addSelector(SELECTOR + "-foreign", NAMESPACE + "-foreign", divide);
        addSelector(SELECTOR + "-other", NAMESPACE, pluginId("rewrite"));
        for (String invalid : List.of("missing", SELECTOR + "-foreign", SELECTOR + "-other")) {
            assertThrows(ShenyuAdminException.class, () -> update(policy(invalid)));
        }
        assertThrows(ShenyuAdminException.class, () -> update(config.replace("strict", "invalid")));
        assertThrows(ShenyuAdminException.class, () -> rules.create(canary()));
        assertEquals(0, jdbc.queryForObject("SELECT COUNT(*) FROM rule WHERE namespace_id = ?", Integer.class, NAMESPACE));
        assertEquals(List.of(config), published());
        assertEquals(config, snapshot());
        String shared = config.replace("strict", "shared");
        update(shared);
        update("{}");
        assertEquals(List.of(config, shared, "{}"), published());
        assertEquals("{}", snapshot());
        assertEquals(1, rules.create(canary()));
        assertThrows(ShenyuAdminException.class, () -> update(config));
        assertEquals(List.of(config, shared, "{}"), published());
        assertEquals("{}", snapshot());
    }

    @Test
    void namespaceImportRejectsCanaryOnTheMappedProfileSelector() {
        update(policy(SELECTOR));
        RuleDTO rule = canary();
        rule.setSelectorId("source-selector");
        ConfigsImportContext context = new ConfigsImportContext();
        context.getSelectorIdMapping().put(rule.getSelectorId(), SELECTOR);
        ShenyuAdminException conflict = assertThrows(ShenyuAdminException.class, () -> rules.importData(NAMESPACE, List.of(rule), context));
        assertTrue(conflict.getMessage().contains("Enabled canary conflicts"));
        assertEquals(0, jdbc.queryForObject("SELECT COUNT(*) FROM rule WHERE namespace_id = ?", Integer.class, NAMESPACE));
    }

    @Test
    void movingARuleWithAnOmittedHandleRetainsAndValidatesItsStoredCanary() {
        String source = SELECTOR + "-other";
        addSelector(source, NAMESPACE, divide);
        RuleDTO rule = canary();
        rule.setSelectorId(source);
        rule.setId("profile-test-moved-rule");
        assertEquals(1, rules.create(rule));
        update(policy(SELECTOR));
        rule.setSelectorId(SELECTOR);
        rule.setHandle(null);
        assertThrows(ShenyuAdminException.class, () -> rules.update(rule));
        assertEquals(source, jdbc.queryForObject("SELECT selector_id FROM rule WHERE id = ?", String.class, rule.getId()));
        update("{}");
        assertEquals(1, rules.update(rule));
        List<RuleData> updates = events.stream(DataChangedEvent.class).filter(event -> event.getGroupKey() == ConfigGroupEnum.RULE)
                .flatMap(event -> event.getSource().stream()).map(RuleData.class::cast)
                .filter(data -> rule.getId().equals(data.getId()) && SELECTOR.equals(data.getSelectorId())).toList();
        assertEquals(List.of(CANARY), updates.stream().map(RuleData::getHandle).toList());
    }

    @Test
    void requiresNamespaceMembershipToEnableRollBackOrDisableProfiles() {
        // Give the non-member every action permission so only the Divide membership check can deny these writes.
        List<String> grants = List.of("system:plugin:edit", "system:plugin:disable", "system:plugin:delete");
        createUserAndRole(OUTSIDER, grants);
        jdbc.update("INSERT INTO user_role (id,user_id,role_id) VALUES (?,?,?)", OUTSIDER, OUTSIDER, OUTSIDER);
        signIn(OUTSIDER);
        assertTrue(permissions.getEffectivePermissions(NAMESPACE).containsAll(grants));

        String config = policy(SELECTOR);
        assertThrows(UnauthorizedException.class, () -> update(config));
        assertEquals(List.of(), published());
        signIn(OPERATOR);
        update(config);
        signIn(OUTSIDER);
        assertThrows(UnauthorizedException.class, () -> update("{}"));
        assertThrows(UnauthorizedException.class, () -> plugins.enabled(List.of(RELATION), false, NAMESPACE));
        assertThrows(UnauthorizedException.class, () -> plugins.enabled(NAMESPACE, List.of(divide), false));
        assertThrows(UnauthorizedException.class, () -> plugins.delete(List.of(RELATION), NAMESPACE));
        assertEquals(List.of(config), published());
        assertEquals(config, snapshot());
        signIn("admin");
        update("{}");
        assertEquals(List.of(config, "{}"), published());
    }

    private void createUserAndRole(final String id, final List<String> grants) {
        jdbc.update("INSERT INTO dashboard_user (id,user_name,role,enabled) VALUES (?,?,0,1)", id, id);
        jdbc.update("INSERT INTO role (id,role_name) VALUES (?,?)", id, id);
        for (String grant : grants) {
            assertEquals(1, jdbc.update("INSERT INTO permission (id,object_id,resource_id) SELECT ?,?,id FROM resource WHERE perms = ?",
                    id + "-" + grant, id, grant), grant);
        }
    }

    private void signIn(final String name) {
        SessionUtil.setLocalVisitor(UserInfo.builder().userId(name).userName(name).build());
    }

    @Test
    void racingProfileAndCanaryWritesCommitExactlyOneRoutingPolicy() throws Exception {
        final String config = policy(SELECTOR);
        CyclicBarrier start = new CyclicBarrier(2);
        ExecutorService writers = Executors.newFixedThreadPool(2);
        try {
            Future<Boolean> profileWrite = writers.submit(() -> tryWrite(start, () -> update(config)));
            Future<Boolean> canaryWrite = writers.submit(() -> tryWrite(start, () -> rules.create(canary())));
            boolean profilesCommitted = profileWrite.get(10, TimeUnit.SECONDS);
            boolean canaryCommitted = canaryWrite.get(10, TimeUnit.SECONDS);
            assertNotEquals(profilesCommitted, canaryCommitted);
            assertEquals(profilesCommitted ? config : "{}", snapshot());
            assertEquals(canaryCommitted ? 1 : 0, jdbc.queryForObject("SELECT COUNT(*) FROM rule WHERE namespace_id = ?", Integer.class, NAMESPACE));
        } finally {
            writers.shutdownNow();
        }
    }

    @Test
    void racingAnOmittedHandleMoveAndAProfileEditCommitOnlyCompatibleState() throws Exception {
        String source = SELECTOR + "-other";
        addSelector(source, NAMESPACE, divide);
        RuleDTO rule = canary();
        rule.setId("profile-test-moved-rule");
        rule.setSelectorId(source);
        assertEquals(1, rules.create(rule));
        rule.setSelectorId(SELECTOR);
        rule.setHandle(null);

        String config = policy(SELECTOR);
        CyclicBarrier start = new CyclicBarrier(2);
        ExecutorService writers = Executors.newFixedThreadPool(2);
        try {
            Future<Boolean> move = writers.submit(() -> tryWrite(start, () -> rules.update(rule)));
            Future<Boolean> profile = writers.submit(() -> tryWrite(start, () -> update(config)));
            boolean moved = move.get(10, TimeUnit.SECONDS);
            boolean configured = profile.get(10, TimeUnit.SECONDS);
            assertNotEquals(moved, configured);
            assertEquals(configured ? config : "{}", snapshot());
            assertEquals(moved ? SELECTOR : source, jdbc.queryForObject("SELECT selector_id FROM rule WHERE id = ?", String.class, rule.getId()));
            assertEquals(CANARY, jdbc.queryForObject("SELECT handle FROM rule WHERE id = ?", String.class, rule.getId()));
        } finally {
            writers.shutdownNow();
        }
    }

    private boolean tryWrite(final CyclicBarrier start, final Runnable change) throws Exception {
        signIn(OPERATOR);
        try {
            start.await(10, TimeUnit.SECONDS);
            change.run();
            return true;
        } catch (ShenyuAdminException conflict) {
            assertTrue(conflict.getMessage().contains("Enabled canary conflicts"));
            return false;
        } finally {
            SessionUtil.clean();
        }
    }

    @Test
    void templatesCannotDistributeNamespaceSpecificAuthorizations() {
        PluginDTO template = new PluginDTO();
        template.setId(divide);
        template.setName("divide");
        template.setConfig(policy(SELECTOR));
        assertThrows(ShenyuAdminException.class, () -> templates.createOrUpdate(template));
        assertEquals(List.of(), published());
    }

    private void addSelector(final String id, final String namespace, final String plugin) {
        jdbc.update("INSERT INTO selector (id,namespace_id,plugin_id,selector_name,match_mode,selector_type,sort_code,"
                + "enabled,logged,continued,match_restful) VALUES (?,?,?,?,0,0,1,1,0,0,0)", id, namespace, plugin, id);
    }

    private String pluginId(final String name) {
        return jdbc.queryForObject("SELECT id FROM plugin WHERE name = ?", String.class, name);
    }

    private String policy(final String selectorId) {
        return """
                {"developerProfiles":{"selectors":{"%s":{"labelKey":"dev","sharedValue":"shared","fallback":"strict"}},
                "principals":{"alice@example.org":{"labelValue":"alice","selectors":["%s"]}}}}
                """.formatted(selectorId, selectorId).strip();
    }

    private RuleDTO canary() {
        return RuleDTO.builder().selectorId(SELECTOR).namespaceId(NAMESPACE).matchMode(0).name("profile-test-canary")
                .enabled(true).logged(false).matchRestful(false).sort(1).handle(CANARY).ruleConditions(List.of()).build();
    }

    private void update(final String config) {
        NamespacePluginDTO dto = new NamespacePluginDTO();
        dto.setId(RELATION);
        dto.setNamespaceId(NAMESPACE);
        dto.setPluginId(divide);
        dto.setName("divide");
        dto.setConfig(config);
        plugins.update(dto);
    }

    private List<String> published() {
        return events.stream(DataChangedEvent.class).filter(event -> event.getGroupKey() == ConfigGroupEnum.PLUGIN)
                .flatMap(event -> event.getSource().stream()).map(PluginData.class::cast)
                .filter(data -> NAMESPACE.equals(data.getNamespaceId()) && divide.equals(data.getId())).map(PluginData::getConfig).toList();
    }

    private String snapshot() {
        return plugins.listAll(NAMESPACE).stream().filter(data -> divide.equals(data.getId())).findFirst().orElseThrow().getConfig();
    }
}
