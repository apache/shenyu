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

package org.apache.shenyu.admin.mapper;

import com.google.gson.reflect.TypeToken;
import org.apache.shenyu.admin.AbstractSpringIntegrationTest;
import org.apache.shenyu.admin.model.entity.NamespacePluginRelDO;
import org.apache.shenyu.admin.model.entity.PluginDO;
import org.apache.shenyu.admin.model.vo.NamespacePluginVO;
import org.apache.shenyu.common.utils.GsonUtils;
import org.junit.jupiter.api.Test;

import jakarta.annotation.Resource;
import org.springframework.jdbc.core.JdbcTemplate;
import java.sql.Timestamp;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Round-trip tests for JSON array anchor columns.
 */
class PluginAnchorMapperTest extends AbstractSpringIntegrationTest {

    @Resource
    private PluginMapper pluginMapper;

    @Resource
    private NamespacePluginRelMapper namespacePluginRelMapper;

    @Resource
    private JdbcTemplate jdbcTemplate;

    @Test
    void testPluginAnchorsRoundTripAsJsonArray() {
        PluginDO pluginDO = PluginDO.builder()
                .id("anchor-plugin-id").name("anchor-plugin").role("Proxy").enabled(true).sort(0)
                .sortAfter(Set.of("global", "redirect")).sortBefore(Set.of("sign"))
                .dateCreated(new Timestamp(System.currentTimeMillis()))
                .dateUpdated(new Timestamp(System.currentTimeMillis()))
                .build();
        pluginMapper.insert(pluginDO);

        PluginDO loaded = pluginMapper.selectById("anchor-plugin-id");
        assertEquals(Set.of("global", "redirect"), loaded.getSortAfter());
        assertEquals(Set.of("sign"), loaded.getSortBefore());
        String raw = jdbcTemplate.queryForObject("SELECT sort_after FROM plugin WHERE id = ?", String.class, "anchor-plugin-id");
        Set<String> parsed = GsonUtils.getGson().fromJson(raw, new TypeToken<Set<String>>() { }.getType());
        assertEquals(Set.of("global", "redirect"), parsed);
    }

    @Test
    void testNamespacePluginAnchorsRoundTrip() {
        String namespaceId = "anchor-namespace";
        NamespacePluginRelDO relDO = NamespacePluginRelDO.builder()
                .id("anchor-rel-id").namespaceId(namespaceId).pluginId("anchor-plugin-id")
                .config("{}").enabled(true).sort(0)
                .sortAfter(Set.of("global", "redirect")).sortBefore(Set.of("sign"))
                .dateCreated(new Timestamp(System.currentTimeMillis()))
                .dateUpdated(new Timestamp(System.currentTimeMillis()))
                .build();
        namespacePluginRelMapper.insertSelective(relDO);

        NamespacePluginVO loaded = namespacePluginRelMapper.selectAllByNamespaceId(namespaceId).stream()
                .filter(vo -> "anchor-rel-id".equals(vo.getId()))
                .findFirst().orElseThrow();
        assertEquals(Set.of("global", "redirect"), loaded.getSortAfter());
        assertEquals(Set.of("sign"), loaded.getSortBefore());
        String raw = jdbcTemplate.queryForObject("SELECT sort_before FROM namespace_plugin_rel WHERE id = ?", String.class, "anchor-rel-id");
        assertTrue(raw.contains("sign"));
    }
}
