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
import org.apache.shenyu.admin.mapper.PluginMapper;
import org.apache.shenyu.admin.model.dto.PluginDTO;
import org.apache.shenyu.admin.model.entity.PluginDO;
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
 * Verify that cyclic plugin anchors are rejected without persisting or publishing an invalid state.
 */
class PluginAnchorCycleValidationTest extends AbstractSpringIntegrationTest {

    private static final String PREFIX = "cycle-validation-";

    @Resource
    private PluginService pluginService;

    @Resource
    private PluginMapper pluginMapper;

    @Resource
    private JdbcTemplate jdbcTemplate;

    @BeforeEach
    @AfterEach
    void cleanup() {
        jdbcTemplate.update("DELETE FROM permission WHERE resource_id IN (SELECT id FROM resource WHERE name LIKE ?)", PREFIX + "%");
        jdbcTemplate.update("DELETE FROM resource WHERE name LIKE ?", PREFIX + "%");
        jdbcTemplate.update("DELETE FROM plugin WHERE name LIKE ?", PREFIX + "%");
    }

    @Test
    void createCycleIsRejectedWithoutPersistingOrPublishing() {
        seed("a", 20, Set.of(), Set.of());
        seed("b", 0, Set.of("cycle-validation-a"), Set.of());
        PluginDTO candidate = dto("c", 0, Set.of("cycle-validation-b"), Set.of("cycle-validation-a"));
        final int baseline = pluginMapper.selectAll().size();

        ShenyuAdminException error = assertThrows(ShenyuAdminException.class, () -> pluginService.createOrUpdate(candidate));
        assertTrue(error.getMessage().contains("cycle-validation-a"));
        assertEquals(baseline, pluginMapper.selectAll().size());
        assertNull(pluginMapper.selectByName("cycle-validation-c"));
        assertEquals(0, resourceCount("cycle-validation-c"));
        assertEquals(baseline, pluginService.listAll().size());
    }

    @Test
    void updateCycleRollsBackThePersistedChange() {
        seed("a", 20, Set.of(), Set.of());
        seed("b", 0, Set.of("cycle-validation-a"), Set.of());
        seed("c", 0, Set.of("cycle-validation-b"), Set.of());
        PluginDTO candidate = dto("a", 0, Set.of("cycle-validation-c"), Set.of());
        candidate.setId(id("a"));
        final int baseline = pluginMapper.selectAll().size();

        ShenyuAdminException error = assertThrows(ShenyuAdminException.class, () -> pluginService.createOrUpdate(candidate));
        assertTrue(error.getMessage().contains("cycle-validation-a"));
        PluginDO stored = pluginMapper.selectByName("cycle-validation-a");
        assertEquals(20, stored.getSort());
        assertTrue(stored.getSortAfter().isEmpty());
        assertEquals(baseline, pluginMapper.selectAll().size());
        assertEquals(baseline, pluginService.listAll().size());
    }

    @Test
    void importCycleRollsBackTheBatchAndPublishesNothing() {
        seed("a", 20, Set.of(), Set.of());
        seed("b", 0, Set.of("cycle-validation-a"), Set.of());
        PluginDTO candidate = dto("c", 0, Set.of("cycle-validation-b"), Set.of("cycle-validation-a"));
        final int baseline = pluginMapper.selectAll().size();

        ShenyuAdminException error = assertThrows(ShenyuAdminException.class, () -> pluginService.importData(List.of(candidate), null));
        assertTrue(error.getMessage().contains("cycle-validation-a"));
        assertEquals(baseline, pluginMapper.selectAll().size());
        assertNull(pluginMapper.selectByName("cycle-validation-c"));
        assertEquals(0, resourceCount("cycle-validation-c"));
        assertEquals(baseline, pluginService.listAll().size());
    }

    private void seed(final String suffix, final Integer sort, final Set<String> sortAfter, final Set<String> sortBefore) {
        Timestamp now = new Timestamp(System.currentTimeMillis());
        PluginDO row = PluginDO.builder()
                .id(id(suffix))
                .name(PREFIX + suffix)
                .config("{}")
                .role("0")
                .enabled(true)
                .sort(sort)
                .sortAfter(sortAfter)
                .sortBefore(sortBefore)
                .dateCreated(now)
                .dateUpdated(now)
                .build();
        pluginMapper.insert(row);
    }

    private PluginDTO dto(final String suffix, final Integer sort, final Set<String> sortAfter, final Set<String> sortBefore) {
        PluginDTO dto = new PluginDTO();
        dto.setName(PREFIX + suffix);
        dto.setConfig("{}");
        dto.setRole("0");
        dto.setEnabled(true);
        dto.setSort(sort);
        dto.setSortAfter(sortAfter);
        dto.setSortBefore(sortBefore);
        return dto;
    }

    private String id(final String suffix) {
        return PREFIX + suffix + "-id";
    }

    private int resourceCount(final String name) {
        return jdbcTemplate.queryForObject("SELECT COUNT(*) FROM resource WHERE name = ?", Integer.class, name);
    }
}
