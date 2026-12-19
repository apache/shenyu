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

import org.apache.shenyu.admin.model.entity.ResourceDO;
import org.apache.shenyu.admin.utils.ResourceUtil;
import org.h2.jdbcx.JdbcDataSource;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.core.io.ClassPathResource;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.jdbc.datasource.init.ResourceDatabasePopulator;

import java.nio.file.Files;
import java.nio.file.Path;
import java.sql.Connection;
import java.sql.Statement;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

class PromptRegistrySchemaTest {

    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    void freshAndUpgradedH2SupportRevisionCasAndGrantableActions(final boolean upgrade) throws Exception {
        JdbcDataSource source = new JdbcDataSource();
        source.setURL("jdbc:h2:mem:promptSchema" + upgrade + ";MODE=MySQL");
        try (Connection connection = source.getConnection(); Statement statement = connection.createStatement()) {
            JdbcTemplate jdbc = new JdbcTemplate(source);
            new ResourceDatabasePopulator(new ClassPathResource("sql-script/h2/schema.sql")).execute(source);
            if (upgrade) {
                statement.execute("DROP TABLE ai_prompt_registry");
                statement.execute("DELETE FROM plugin_handle WHERE field = 'registryAlias'");
                statement.execute("INSERT INTO resource(id, name, title, resource_type, sort, is_leaf, is_route, status)"
                        + " VALUES('existing-custom-id', 'aiPrompt', 'aiPrompt', 1, 0, 0, 0, 1)");
                Path root = Path.of(System.getProperty("user.dir")).toAbsolutePath();
                while (!Files.isDirectory(root.resolve("db/upgrade"))) {
                    root = root.getParent();
                }
                String script = Files.readString(root.resolve("db/upgrade/2.7.2-upgrade-2.7.3-h2.sql"));
                for (String sql : script.substring(script.indexOf("-- Versioned AI prompt manifests")).split(";")) {
                    if (!sql.isBlank()) {
                        statement.execute(sql);
                    }
                }
                assertEquals(4, jdbc.queryForObject("SELECT COUNT(*) FROM resource WHERE parent_id = 'existing-custom-id'", Integer.class));
                assertEquals(4, jdbc.queryForObject("SELECT COUNT(*) FROM permission g JOIN resource r ON g.resource_id = r.id"
                        + " WHERE g.object_id='1346358560427216896' AND r.parent_id='existing-custom-id'", Integer.class));
                assertEquals(List.of("plugin:aiPromptRegistry:edit", "plugin:aiPromptRegistry:evaluate",
                        "plugin:aiPromptRegistry:publish", "plugin:aiPromptRegistry:read"),
                        jdbc.queryForList("SELECT child.perms FROM resource child JOIN resource parent ON child.parent_id=parent.id"
                                + " JOIN permission g ON g.resource_id=child.id"
                                + " WHERE parent.name='aiPrompt' AND parent.resource_type=1 AND child.resource_type=2"
                                + " AND g.object_id='1346358560427216896' AND child.perms LIKE 'plugin:aiPromptRegistry:%'"
                                + " ORDER BY child.perms", String.class));
            } else {
                List<ResourceDO> generated = ResourceUtil.promptRegistryResources("generated-menu", "aiPrompt");
                assertEquals(List.of("plugin:aiPromptRegistry:read", "plugin:aiPromptRegistry:edit", "plugin:aiPromptRegistry:evaluate",
                        "plugin:aiPromptRegistry:publish"), generated.stream().map(ResourceDO::getPerms).toList());
            }
            assertEquals(1, jdbc.queryForObject("SELECT COUNT(*) FROM plugin_handle WHERE plugin_id='52' AND field='registryAlias' AND type=2", Integer.class));
            assertEquals(1, jdbc.queryForObject("SELECT COUNT(*) FROM plugin_handle h JOIN plugin p ON p.id=h.plugin_id"
                    + " WHERE p.name='aiPrompt' AND h.field='registryAlias' AND h.type=2", Integer.class));
            jdbc.update("INSERT INTO ai_prompt_registry(record_key,record_kind,generation,content) VALUES('scope','alias',1,?)", "draft");
            assertThrows(org.springframework.dao.DuplicateKeyException.class, () ->
                    jdbc.update("INSERT INTO ai_prompt_registry(record_key,record_kind,generation,content) VALUES('scope','alias',1,'conflict')"));
            assertEquals(1, jdbc.update("UPDATE ai_prompt_registry SET generation=2,content=? WHERE record_key='scope' AND generation=1", "manifest".repeat(10000)));
            assertEquals(0, jdbc.update("UPDATE ai_prompt_registry SET generation=2 WHERE record_key='scope' AND generation=1"));
            assertEquals("manifest".repeat(10000), jdbc.queryForObject("SELECT content FROM ai_prompt_registry WHERE record_key='scope'", String.class));
        }
    }
}
