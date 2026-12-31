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
import org.apache.shenyu.admin.mapper.NamespacePluginRelMapper;
import org.apache.shenyu.admin.mapper.PluginMapper;
import org.apache.shenyu.admin.model.custom.UserInfo;
import org.apache.shenyu.admin.model.dto.NamespacePluginDTO;
import org.apache.shenyu.admin.model.entity.NamespacePluginRelDO;
import org.apache.shenyu.admin.model.entity.PluginDO;
import org.apache.shenyu.admin.model.vo.NamespacePluginVO;
import org.apache.shenyu.admin.service.configs.ConfigsImportContext;
import org.apache.shenyu.admin.utils.SessionUtil;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.jdbc.core.JdbcTemplate;

import java.sql.Timestamp;
import java.util.List;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Verify that cyclic namespace plugin anchors are rejected without persisting or publishing an invalid state.
 */
class NamespacePluginAnchorCycleValidationTest extends AbstractSpringIntegrationTest {

    private static final String NAMESPACE = "cycle-validation-ns";

    private static final String PREFIX = "ns-cycle-";

    private static final String EDITOR = PREFIX + "editor";

    @Resource
    private NamespacePluginService namespacePluginService;

    @Resource
    private NamespacePluginRelMapper namespacePluginRelMapper;

    @Resource
    private PluginMapper pluginMapper;

    @Resource
    private JdbcTemplate jdbcTemplate;

    @BeforeEach
    @AfterEach
    void cleanup() {
        SessionUtil.clean();
        jdbcTemplate.update("DELETE FROM namespace_user_role WHERE id = ?", EDITOR);
        jdbcTemplate.update("DELETE FROM permission WHERE id = ?", EDITOR);
        jdbcTemplate.update("DELETE FROM role WHERE id = ?", EDITOR);
        jdbcTemplate.update("DELETE FROM dashboard_user WHERE id = ?", EDITOR);
        jdbcTemplate.update("DELETE FROM namespace_plugin_rel WHERE namespace_id = ?", NAMESPACE);
        jdbcTemplate.update("DELETE FROM plugin WHERE name LIKE ?", PREFIX + "%");
    }

    @Test
    void createCycleIsRejectedWithoutPersistingOrPublishing() {
        signInNamespaceEditor();
        seedPlugin("a", 20, Set.of(), Set.of());
        seedPlugin("b", 0, Set.of(PREFIX + "a"), Set.of());
        seedPlugin("c", 0, Set.of(PREFIX + "b"), Set.of(PREFIX + "a"));
        seedRelation("a", 20, Set.of(), Set.of());
        seedRelation("b", 0, Set.of(PREFIX + "a"), Set.of());
        final int baselineRelations = relations().size();
        final int baselineLogs = logCount();

        ShenyuAdminException error = assertThrows(ShenyuAdminException.class,
                () -> namespacePluginService.create(NAMESPACE, pluginId("c")));
        assertTrue(error.getMessage().contains(PREFIX + "a"));
        assertEquals(baselineRelations, relations().size());
        assertNull(relationFor("c"));
        assertEquals(baselineLogs, logCount());
        assertEquals(baselineRelations, namespacePluginService.listAll(NAMESPACE).size());
    }

    @Test
    void importCycleRollsBackTheBatch() {
        seedPlugin("a", 20, Set.of(), Set.of());
        seedPlugin("b", 0, Set.of(PREFIX + "a"), Set.of());
        seedPlugin("c", 0, Set.of(PREFIX + "b"), Set.of(PREFIX + "a"));
        seedRelation("a", 20, Set.of(), Set.of());
        seedRelation("b", 0, Set.of(PREFIX + "a"), Set.of());
        final int baselineRelations = relations().size();
        NamespacePluginDTO candidate = dto("c", 0, Set.of(PREFIX + "b"), Set.of(PREFIX + "a"));
        ConfigsImportContext context = new ConfigsImportContext();
        context.getPluginTemplateIdMapping().put(candidate.getPluginId(), candidate.getPluginId());

        ShenyuAdminException error = assertThrows(ShenyuAdminException.class,
                () -> namespacePluginService.importData(NAMESPACE, List.of(candidate), context));
        assertTrue(error.getMessage().contains(PREFIX + "a"));
        assertEquals(baselineRelations, relations().size());
        assertNull(relationFor("c"));
        assertEquals(baselineRelations, namespacePluginService.listAll(NAMESPACE).size());
    }

    private void signInNamespaceEditor() {
        jdbcTemplate.update("INSERT INTO dashboard_user (id, user_name, role, enabled) VALUES (?, ?, 0, 1)", EDITOR, EDITOR);
        jdbcTemplate.update("INSERT INTO role (id, role_name) VALUES (?, ?)", EDITOR, EDITOR);
        assertEquals(1, jdbcTemplate.update("INSERT INTO permission (id, object_id, resource_id) SELECT ?, ?, id FROM resource WHERE perms = ?",
                EDITOR, EDITOR, "system:plugin:edit"));
        jdbcTemplate.update("INSERT INTO namespace_user_role (id, namespace_id, user_id, role_id) VALUES (?, ?, ?, ?)", EDITOR, NAMESPACE, EDITOR, EDITOR);
        SessionUtil.setLocalVisitor(UserInfo.builder().userId(EDITOR).userName(EDITOR).build());
    }

    private void seedPlugin(final String suffix, final Integer sort, final Set<String> sortAfter, final Set<String> sortBefore) {
        Timestamp now = new Timestamp(System.currentTimeMillis());
        pluginMapper.insert(PluginDO.builder()
                .id(pluginId(suffix))
                .name(PREFIX + suffix)
                .config("{}")
                .role("0")
                .enabled(true)
                .sort(sort)
                .sortAfter(sortAfter)
                .sortBefore(sortBefore)
                .dateCreated(now)
                .dateUpdated(now)
                .build());
    }

    private void seedRelation(final String suffix, final Integer sort, final Set<String> sortAfter, final Set<String> sortBefore) {
        Timestamp now = new Timestamp(System.currentTimeMillis());
        namespacePluginRelMapper.insertSelective(NamespacePluginRelDO.builder()
                .id(relationId(suffix))
                .namespaceId(NAMESPACE)
                .pluginId(pluginId(suffix))
                .config("{}")
                .enabled(true)
                .sort(sort)
                .sortAfter(sortAfter)
                .sortBefore(sortBefore)
                .dateCreated(now)
                .dateUpdated(now)
                .build());
    }

    private NamespacePluginDTO dto(final String suffix, final Integer sort, final Set<String> sortAfter, final Set<String> sortBefore) {
        NamespacePluginDTO dto = new NamespacePluginDTO();
        dto.setPluginId(pluginId(suffix));
        dto.setName(PREFIX + suffix);
        dto.setConfig("{}");
        dto.setEnabled(true);
        dto.setSort(sort);
        dto.setSortAfter(sortAfter);
        dto.setSortBefore(sortBefore);
        return dto;
    }

    private List<NamespacePluginVO> relations() {
        return namespacePluginRelMapper.selectAllByNamespaceId(NAMESPACE);
    }

    private NamespacePluginVO relationFor(final String suffix) {
        return relations().stream()
                .filter(row -> pluginId(suffix).equals(row.getPluginId()))
                .findFirst().orElse(null);
    }

    private String pluginId(final String suffix) {
        return PREFIX + suffix + "-plugin-id";
    }

    private String relationId(final String suffix) {
        return PREFIX + suffix + "-rel-id";
    }

    private int logCount() {
        return jdbcTemplate.queryForObject("SELECT COUNT(*) FROM operation_record_log", Integer.class);
    }
}
