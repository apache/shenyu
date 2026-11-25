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

package org.apache.shenyu.admin.spring;

import org.apache.shenyu.admin.config.properties.DataBaseProperties;
import org.apache.shenyu.common.exception.ShenyuException;
import org.h2.tools.RunScript;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.boot.autoconfigure.jdbc.DataSourceProperties;
import org.springframework.dao.DataIntegrityViolationException;
import org.springframework.dao.DuplicateKeyException;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.jdbc.datasource.DriverManagerDataSource;
import org.springframework.test.util.ReflectionTestUtils;

import java.io.StringReader;
import java.nio.file.Files;
import java.nio.file.Path;
import java.sql.Connection;
import java.sql.SQLException;
import java.util.List;

import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class LocalDataSourceLoaderTest {

    @TempDir
    private Path directory;

    private final LocalDataSourceLoader loader = new LocalDataSourceLoader();

    private final DataBaseProperties database = new DataBaseProperties();

    private final DataSourceProperties properties = new DataSourceProperties();

    private DriverManagerDataSource dataSource;

    private JdbcTemplate jdbc;

    @BeforeEach
    void setUp() {
        properties.setUrl("jdbc:h2:file:" + directory.resolve("admin") + ";MODE=MySQL");
        properties.setUsername("sa");
        properties.setPassword("");
        database.setInitScript("sql-script/h2/schema.sql");
        database.setInitEnable(true);
        ReflectionTestUtils.setField(loader, "dataBaseProperties", database);
        dataSource = new DriverManagerDataSource(properties.getUrl(), properties.getUsername(), properties.getPassword());
        jdbc = new JdbcTemplate(dataSource);
    }

    @Test
    void freshDatabaseEnforcesNamespaceOwnership() {
        startAdmin();
        addOwnerAndMember();
        assertNamespaceConstraints();
        assertGraphPermissions();
    }

    @Test
    void restartUpgradesExistingNamespaceTablesAndPreservesPublishedData() throws Exception {
        openDatabaseWithoutNamespaceConstraints();
        addOwnerAndMember();
        jdbc.execute("DROP TABLE plugin_graph_revision");
        jdbc.execute("DROP TABLE plugin_graph_draft");
        removeGraphPermissions();
        startAdmin();
        assertGraphPermissions();
        addPublishedGraph();
        startAdmin();
        runGraphUpgrade();
        assertPublishedGraph();
        assertNamespaceConstraints();
        assertGraphPermissions();
    }

    @ParameterizedTest
    @ValueSource(strings = {"sql-script/h2/schema.sql", "./sql-script/h2/schema.sql"})
    void duplicateBusinessIdsRequireAnOperatorDecision(final String initScript) throws Exception {
        openDatabaseWithoutNamespaceConstraints();
        addOwnerAndMember();
        jdbc.update("INSERT INTO namespace (id, namespace_id, name) VALUES ('second', 'accounts', 'Another owner')");
        database.setInitScript(initScript);
        assertTrue(assertThrows(ShenyuException.class, this::startAdmin).getMessage().contains("23505"));
        assertEquals("23505", assertThrows(SQLException.class, this::runGraphUpgrade).getSQLState());
        assertEquals(2, jdbc.queryForObject("SELECT COUNT(*) FROM namespace WHERE namespace_id = 'accounts'", Integer.class));
        assertEquals("alice", jdbc.queryForObject("SELECT user_id FROM namespace_user_rel WHERE id = 'member'", String.class));
        jdbc.update("DELETE FROM namespace WHERE id = 'second'");
        runGraphUpgrade();
        startAdmin();
        assertNamespaceConstraints();
    }

    @Test
    void failedRestartLeavesOrphansForTheRepeatableOfflineUpgrade() throws Exception {
        openDatabaseWithoutNamespaceConstraints();
        removeGraphPermissions();
        addOwnerAndMember();
        addPublishedGraph();
        jdbc.update("DELETE FROM namespace WHERE namespace_id = ?", SYS_DEFAULT_NAMESPACE_ID);
        jdbc.update("INSERT INTO namespace_user_rel (id, namespace_id, user_id) VALUES ('orphan', ?, 'bob')", SYS_DEFAULT_NAMESPACE_ID);

        assertTrue(assertThrows(ShenyuException.class, this::startAdmin).getMessage().contains("FK_NS_USER_NAMESPACE"));
        assertEquals(0, jdbc.queryForObject("SELECT COUNT(*) FROM namespace WHERE namespace_id = ?", Integer.class, SYS_DEFAULT_NAMESPACE_ID));
        assertEquals("bob", jdbc.queryForObject("SELECT user_id FROM namespace_user_rel WHERE id = 'orphan'", String.class));
        runGraphUpgrade();
        runGraphUpgrade();
        assertGraphPermissions();
        startAdmin();
        assertEquals(1, jdbc.queryForObject("SELECT COUNT(*) FROM namespace WHERE namespace_id = ?", Integer.class, SYS_DEFAULT_NAMESPACE_ID));
        assertEquals(0, jdbc.queryForObject("SELECT COUNT(*) FROM namespace_user_rel WHERE id = 'orphan'", Integer.class));
        assertPublishedGraph();
        assertNamespaceConstraints();
        assertGraphPermissions();
    }

    @Test
    void unrelatedDdlErrorsReportTheDatabaseFailure() {
        jdbc.execute("CREATE TABLE namespace (id INT PRIMARY KEY)");
        String failure = assertThrows(ShenyuException.class, this::startAdmin).getMessage();
        assertTrue(failure.contains("NAMESPACE_ID"));
        assertFalse(failure.contains("orphaned memberships"));
    }

    @Test
    void disabledInitializationLeavesTheDatabaseEmpty() {
        database.setInitEnable(false);
        startAdmin();
        assertEquals(0, jdbc.queryForObject("SELECT COUNT(*) FROM information_schema.tables WHERE table_schema = 'PUBLIC'", Integer.class));
    }

    @Test
    void customInitScriptsCanInitializeTheirOwnSchema() throws Exception {
        Path customScript = Files.writeString(directory.resolve("custom.sql"), "CREATE TABLE custom_table (id INT);");
        Path seed = Files.writeString(directory.resolve("seed.sql"), "INSERT INTO custom_table VALUES (7);");
        database.setInitScript("file:" + customScript + ";file:" + seed);
        startAdmin();
        assertEquals(7, jdbc.queryForObject("SELECT id FROM custom_table", Integer.class));
        assertEquals(0, jdbc.queryForObject("SELECT COUNT(*) FROM information_schema.tables WHERE table_name = 'NAMESPACE'", Integer.class));
    }

    private void startAdmin() {
        loader.postProcessAfterInitialization(properties, "dataSourceProperties");
    }

    private void openDatabaseWithoutNamespaceConstraints() {
        startAdmin();
        jdbc.execute("ALTER TABLE namespace_user_rel DROP CONSTRAINT fk_ns_user_namespace");
        jdbc.execute("ALTER TABLE namespace DROP CONSTRAINT uk_namespace_business_id");
    }

    private void addOwnerAndMember() {
        jdbc.update("INSERT INTO namespace (id, namespace_id, name) VALUES ('owner', 'accounts', 'Accounts')");
        jdbc.update("INSERT INTO namespace_user_rel (id, namespace_id, user_id) VALUES ('member', 'accounts', 'alice')");
    }

    private void addPublishedGraph() {
        jdbc.update("INSERT INTO plugin_graph_draft (namespace_pk, namespace_id, graph_id, draft_version, published_revision, draft_json)"
                + " VALUES ('owner', 'accounts', 'checkout', 2, 1, 'draft')");
        jdbc.update("INSERT INTO plugin_graph_revision (namespace_id, graph_id, revision, graph_json) VALUES ('accounts', 'checkout', 1, 'published')");
    }

    private void assertPublishedGraph() {
        assertEquals("draft", jdbc.queryForObject("SELECT draft_json FROM plugin_graph_draft WHERE namespace_id = 'accounts' AND graph_id = 'checkout'"
                + " AND draft_version = 2 AND published_revision = 1", String.class));
        assertEquals("published", jdbc.queryForObject("SELECT graph_json FROM plugin_graph_revision WHERE namespace_id = 'accounts' AND graph_id = 'checkout'"
                + " AND revision = 1", String.class));
    }

    private void assertNamespaceConstraints() {
        assertEquals("alice", jdbc.queryForObject("SELECT user_id FROM namespace_user_rel WHERE id = 'member'", String.class));
        assertThrows(DuplicateKeyException.class, () -> jdbc.update("INSERT INTO namespace (id, namespace_id, name) VALUES ('other', 'accounts', 'Other')"));
        assertThrows(DataIntegrityViolationException.class, () -> jdbc.update("INSERT INTO namespace_user_rel (id, namespace_id, user_id) VALUES ('bad', 'unknown', 'bob')"));
        jdbc.update("DELETE FROM namespace WHERE id = 'owner'");
        jdbc.update("INSERT INTO namespace (id, namespace_id, name) VALUES ('new-owner', 'accounts', 'New accounts')");
        assertEquals(0, jdbc.queryForObject("SELECT COUNT(*) FROM namespace_user_rel WHERE namespace_id = 'accounts'", Integer.class));
    }

    private void assertGraphPermissions() {
        List<String> expected = List.of("system:graph:edit", "system:graph:view");
        assertEquals(expected, jdbc.queryForList("SELECT perms FROM resource WHERE perms IN ('system:graph:view', 'system:graph:edit') ORDER BY perms", String.class));
        assertEquals(expected, jdbc.queryForList("SELECT r.perms FROM permission p JOIN resource r ON r.id = p.resource_id"
                + " WHERE p.object_id = '1346358560427216896' AND r.perms IN ('system:graph:view', 'system:graph:edit') ORDER BY r.perms", String.class));
    }

    private void removeGraphPermissions() {
        jdbc.update("DELETE FROM permission WHERE resource_id IN (SELECT id FROM resource WHERE perms IN ('system:graph:view', 'system:graph:edit'))");
        jdbc.update("DELETE FROM resource WHERE perms IN ('system:graph:view', 'system:graph:edit')");
    }

    private void runGraphUpgrade() throws Exception {
        Path root = Files.isDirectory(Path.of("db/upgrade")) ? Path.of("") : Path.of("..");
        String migration = Files.readString(root.resolve("db/upgrade/2.7.2-upgrade-2.7.3-h2.sql"));
        int graphSection = migration.indexOf("-- Plugin graph drafts, immutable publications and Admin permissions.");
        assertTrue(graphSection >= 0);
        try (Connection connection = dataSource.getConnection()) {
            RunScript.execute(connection, new StringReader(migration.substring(graphSection)));
        }
    }
}
