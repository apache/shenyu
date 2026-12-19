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

import com.github.pagehelper.Page;
import com.github.pagehelper.PageHelper;
import com.github.pagehelper.page.PageAutoDialect;
import org.apache.ibatis.exceptions.PersistenceException;
import org.apache.ibatis.plugin.Interceptor;
import org.apache.ibatis.session.SqlSession;
import org.apache.ibatis.session.SqlSessionFactory;
import org.apache.shenyu.admin.config.DataBaseConfiguration;
import org.apache.shenyu.admin.config.MapperConfig;
import org.apache.shenyu.admin.model.entity.AlertReceiverDO;
import org.apache.shenyu.admin.model.entity.AppAuthRequestDO;
import org.apache.shenyu.admin.model.entity.SelectorDO;
import org.apache.shenyu.admin.model.entity.TagDO;
import org.apache.shenyu.admin.model.query.SelectorQuery;
import org.apache.shenyu.admin.model.query.TagQuery;
import org.apache.shenyu.alert.model.AlertReceiverDTO;
import org.h2.tools.RunScript;
import org.junit.jupiter.api.Test;
import org.mybatis.spring.SqlSessionFactoryBean;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.config.YamlPropertiesFactoryBean;
import org.springframework.context.annotation.AnnotationConfigApplicationContext;
import org.springframework.core.env.MapPropertySource;
import org.springframework.core.io.FileSystemResource;
import org.springframework.core.io.Resource;
import org.springframework.core.io.support.PathMatchingResourcePatternResolver;
import org.springframework.jdbc.datasource.DataSourceTransactionManager;
import org.springframework.jdbc.datasource.DriverManagerDataSource;
import org.springframework.transaction.support.TransactionTemplate;

import javax.sql.DataSource;
import java.io.Reader;
import java.nio.file.Files;
import java.nio.file.Path;
import java.sql.Connection;
import java.sql.DatabaseMetaData;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.sql.Savepoint;
import java.sql.Statement;
import java.sql.Timestamp;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Properties;
import java.util.UUID;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/** Runs the same contract against a fresh H2 or a disposable native database initialized with the Admin schema. */
public class NativeMapperMatrixTest {

    private static final Logger LOG = LoggerFactory.getLogger(NativeMapperMatrixTest.class);

    private static final Path RESOURCES = Path.of("src/main/resources");

    private static final Timestamp TIMESTAMP = Timestamp.valueOf("2026-01-02 03:04:05");

    @Test
    public void verifyMapperContract() throws Exception {
        String profile = System.getenv().getOrDefault("SHENYU_MAPPER_PROFILE", "h2");
        assertTrue(List.of("h2", "mysql", "pg", "og", "ob", "oracle").contains(profile));
        YamlPropertiesFactoryBean yaml = new YamlPropertiesFactoryBean();
        yaml.setResources(resource("application.yml"), resource("application-" + profile + ".yml"));
        Properties properties = Objects.requireNonNull(yaml.getObject());
        String dialect = properties.getProperty("shenyu.database.dialect");
        DriverManagerDataSource source = new DriverManagerDataSource();
        source.setDriverClassName(properties.getProperty("spring.datasource.driver-class-name"));
        boolean embedded = "h2".equals(profile);
        source.setUrl(embedded ? "jdbc:h2:mem:" + UUID.randomUUID() + ";MODE=MySQL;DB_CLOSE_DELAY=-1" : System.getenv("SHENYU_MAPPER_URL"));
        source.setUsername(embedded ? "sa" : System.getenv("SHENYU_MAPPER_USER"));
        source.setPassword(embedded ? "" : System.getenv("SHENYU_MAPPER_PASSWORD"));
        try (Connection connection = source.getConnection()) {
            if (embedded) {
                try (Reader reader = Files.newBufferedReader(RESOURCES.resolve("sql-script/h2/schema.sql"))) {
                    RunScript.execute(connection, reader);
                }
            }
            describe(connection, dialect);
        }
        try (AnnotationConfigApplicationContext context = new AnnotationConfigApplicationContext()) {
            context.getEnvironment().getPropertySources().addFirst(new MapPropertySource("mapperMatrix", Map.of("shenyu.database.dialect", dialect)));
            context.register(MapperConfig.class);
            context.refresh();
            Interceptor[] plugins = context.getBeanProvider(Interceptor.class).orderedStream().toArray(Interceptor[]::new);
            Resource[] mappers = new PathMatchingResourcePatternResolver().getResources(properties.getProperty("mybatis.mapper-locations"));
            SqlSessionFactory factory = buildFactory(source, dialect, mappers, plugins, properties.getProperty("mybatis.type-handlers-package"));
            verifyFactory(factory, source, dialect, mappers.length);
            verifyTransactions(factory, source);
        }
    }

    protected SqlSessionFactory buildFactory(final DataSource source, final String dialect, final Resource[] mappers,
                                             final Interceptor[] plugins, final String handlers) throws Exception {
        SqlSessionFactoryBean factory = new SqlSessionFactoryBean();
        factory.setDataSource(source);
        factory.setDatabaseIdProvider(new DataBaseConfiguration().databaseIdProvider(dialect));
        factory.setConfigLocation(resource("mybatis/mybatis-config.xml"));
        factory.setTypeHandlersPackage(handlers);
        factory.setMapperLocations(mappers);
        factory.setPlugins(plugins);
        return Objects.requireNonNull(factory.getObject());
    }

    private static Resource resource(final String path) {
        return new FileSystemResource(RESOURCES.resolve(path));
    }

    private static void describe(final Connection connection, final String dialect) throws SQLException {
        DatabaseMetaData metadata = connection.getMetaData();
        String settings = Map.of("h2", "SELECT SETTING_VALUE FROM INFORMATION_SCHEMA.SETTINGS WHERE SETTING_NAME = 'MODE'",
                "mysql", "SELECT @@sql_mode", "postgresql", "SHOW server_version", "opengauss", "SHOW sql_compatibility",
                "oracle", "SELECT SYS_CONTEXT('USERENV','CON_NAME') FROM dual", "oceanbase", "SELECT @@ob_compatibility_mode").get(dialect);
        LOG.info("Mapper matrix {} | {} | {} | {} | {}", metadata.getDatabaseProductName(),
                metadata.getDatabaseProductVersion().replace('\n', ' '), metadata.getDriverName(), metadata.getDriverVersion(), scalar(connection, settings));
        if ("opengauss".equals(dialect) || "oceanbase".equals(dialect)) {
            LOG.info("Native server {}", scalar(connection, "SELECT version()"));
        }
    }

    private static String scalar(final Connection connection, final String sql) throws SQLException {
        try (Statement statement = connection.createStatement(); ResultSet rows = statement.executeQuery(sql)) {
            assertTrue(rows.next());
            return rows.getString(1);
        }
    }

    private static void verifyFactory(final SqlSessionFactory factory, final DataSource source, final String dialect, final int count) throws Exception {
        var configuration = factory.getConfiguration();
        long compiled = configuration.getMappedStatementNames().stream().filter(name -> name.contains(".")).count();
        try (var files = Files.list(RESOURCES.resolve("mappers"))) {
            assertEquals(files.filter(file -> file.toString().endsWith(".xml")).count(), (long) count);
        }
        assertEquals(dialect, configuration.getDatabaseId());
        assertEquals("oracle".equals(dialect) ? "oracle" : null,
                configuration.getMappedStatement(TagMapper.class.getName() + ".existed").getDatabaseId());
        String variant = List.of("postgresql", "opengauss", "oracle").contains(dialect) ? dialect : null;
        assertEquals(variant, configuration.getMappedStatement(AppAuthRequestMapper.class.getName() + ".reserveIfAbsent").getDatabaseId());
        String vendor = new DataBaseConfiguration().databaseIdProvider("").getDatabaseId(source);
        try (Connection connection = source.getConnection()) {
            String alias = PageAutoDialect.fromJdbcUrl(connection.getMetaData().getURL());
            LOG.info("Mapper factory {} XML | {} statements | {} configured | {} by vendor | {} pagination", count, compiled, dialect,
                    vendor, PageAutoDialect.resloveDialectClass(alias).getSimpleName());
        }
    }

    private void verifyTransactions(final SqlSessionFactory factory, final DataSource source) {
        TransactionTemplate transaction = new TransactionTemplate(new DataSourceTransactionManager(source));
        transaction.executeWithoutResult(status -> {
            try (SqlSession session = factory.openSession(false)) {
                verifyTag(session);
                verifySelector(session.getMapper(SelectorMapper.class));
                verifyReservation(session.getMapper(AppAuthRequestMapper.class));
                verifyAlertReceiver(session.getMapper(AlertReceiverMapper.class));
                MapperDialectContract.verify(session, factory.getConfiguration().getDatabaseId());
            } catch (SQLException exception) {
                throw new IllegalStateException(exception);
            } finally {
                status.setRollbackOnly();
            }
        });
        try (SqlSession session = factory.openSession(false)) {
            assertNull(session.getMapper(TagMapper.class).selectByPrimaryKey("matrix-tag"));
            SelectorQuery query = new SelectorQuery();
            query.setNamespaceId("matrix-a");
            assertEquals(0, session.getMapper(SelectorMapper.class).countByQuery(query));
            assertNull(session.getMapper(AppAuthRequestMapper.class).selectByKey("matrix-caller", "matrix-a", "matrix-request"));
            assertNull(session.getMapper(AlertReceiverMapper.class).selectByPrimaryKey("matrix-receiver"));
        }
    }

    protected void verifyTag(final SqlSession session) throws SQLException {
        final TagMapper tags = session.getMapper(TagMapper.class);
        TagDO tag = new TagDO();
        tag.setId("matrix-tag");
        tag.setName("matrix-name");
        tag.setParentTagId("matrix-parent");
        tag.setTagDesc("description");
        tag.setExt("original");
        tag.setDateCreated(TIMESTAMP);
        tag.setDateUpdated(TIMESTAMP);
        assertEquals(1, tags.insert(tag));
        assertEquals(Boolean.TRUE, tags.existed(tag.getId()));
        TagDO stored = tags.selectByPrimaryKey(tag.getId());
        assertEquals(TIMESTAMP, stored.getDateCreated());
        TagQuery query = new TagQuery();
        query.setTagName(tag.getTagName());
        query.setParentTagId(tag.getParentTagId());
        assertEquals(List.of(tag.getId()), tags.selectByQuery(query).stream().map(TagDO::getId).toList());
        TagDO patch = new TagDO();
        patch.setId(tag.getId());
        patch.setTagDesc("updated");
        assertEquals(1, tags.updateByPrimaryKeySelective(patch));
        assertEquals("original", tags.selectByPrimaryKey(tag.getId()).getExt());
        final Savepoint savepoint = session.getConnection().setSavepoint();
        tag.setExt(null);
        PersistenceException rejected = assertThrows(PersistenceException.class, () -> tags.updateByPrimaryKey(tag));
        Throwable cause = rejected.getCause();
        assertTrue(cause instanceof SQLException);
        SQLException sql = (SQLException) cause;
        assertTrue(sql.getSQLState().startsWith("23") || sql.getErrorCode() == 1407 || sql.getErrorCode() == 1400, sql.getMessage());
        session.getConnection().rollback(savepoint);
        assertEquals(1, tags.deleteByPrimaryKey(tag.getId()));
        assertEquals(0, tags.deleteByPrimaryKey(tag.getId()));
        tag.setExt("restored");
        assertEquals(1, tags.insert(tag));
    }

    private static void verifySelector(final SelectorMapper mapper) {
        assertEquals(1, mapper.insert(selector("matrix-a1", "matrix-a")));
        assertEquals(1, mapper.insert(selector("matrix-a2", "matrix-a")));
        assertEquals(1, mapper.insert(selector("matrix-b1", "matrix-b")));
        SelectorQuery query = new SelectorQuery();
        query.setNamespaceId("matrix-a");
        query.setName("same-name");
        query.setPluginIds(List.of("matrix-plugin"));
        assertEquals(2, mapper.countByQuery(query));
        List<SelectorDO> selected = mapper.selectByQuery(query);
        assertEquals(2, selected.size());
        assertTrue(selected.stream().allMatch(row -> "matrix-a".equals(row.getNamespaceId())));
        query.setFilterIds(List.of());
        assertEquals(0, mapper.countByQuery(query));
        assertTrue(mapper.selectByQuery(query).isEmpty());
        query.setFilterIds(List.of("matrix-a2", "matrix-b1"));
        assertEquals(1, mapper.countByQuery(query));
        assertEquals(List.of("matrix-a2"), mapper.selectByQuery(query).stream().map(SelectorDO::getId).toList());
        List<String> filterIds = new ArrayList<>(Collections.nCopies(999, "unmatched"));
        filterIds.add("matrix-a1");
        query.setFilterIds(filterIds);
        assertEquals(1, mapper.countByQuery(query));
        assertEquals("matrix-a1", mapper.selectByQuery(query).get(0).getId());
        SelectorDO change = mapper.selectByIdForUpdate("matrix-a1");
        change.setHandle(null);
        assertEquals(1, mapper.update(change));
        assertNull(mapper.selectById("matrix-a1").getHandle());
        query.setFilterIds(null);
        try (Page<Object> page = PageHelper.startPage(2, 1)) {
            assertEquals(1, mapper.selectByQuery(query).size());
            assertEquals(2L, page.getTotal());
        }
    }

    private static SelectorDO selector(final String id, final String namespace) {
        SelectorDO value = new SelectorDO();
        value.setId(id);
        value.setPluginId("matrix-plugin");
        value.setSelectorName("matrix-same-name");
        value.setNamespaceId(namespace);
        value.setHandle("{}");
        value.setMatchMode(0);
        value.setSelectorType(0);
        value.setSortCode(1);
        value.setEnabled(true);
        value.setLogged(false);
        value.setContinued(false);
        value.setMatchRestful(false);
        value.setDateCreated(TIMESTAMP);
        value.setDateUpdated(TIMESTAMP);
        return value;
    }

    private static void verifyAlertReceiver(final AlertReceiverMapper mapper) {
        AlertReceiverDO receiver = new AlertReceiverDO();
        receiver.setId("matrix-receiver");
        receiver.setName("matrix-receiver");
        receiver.setEnable(true);
        receiver.setType((byte) 5);
        receiver.setMatchAll(false);
        receiver.setAccessToken("matrix-token");
        receiver.setLevels(List.of((byte) 0, (byte) 1));
        receiver.setLabels(Map.of("service", "order"));
        receiver.setNamespaceId("matrix-a");
        receiver.setDateCreated(TIMESTAMP);
        receiver.setDateUpdated(TIMESTAMP);
        assertEquals(1, mapper.insert(receiver));
        // The dispatch queries must return the filters as stored under each profile's own type handler registration.
        for (List<AlertReceiverDTO> receivers : List.of(mapper.selectByNamespaceId("matrix-a"), mapper.selectAll())) {
            AlertReceiverDTO stored = receivers.stream().filter(row -> receiver.getId().equals(row.getId())).findFirst().orElseThrow();
            assertEquals(receiver.getLevels(), stored.getLevels());
            assertEquals(receiver.getLabels(), stored.getLabels());
            assertEquals(Boolean.TRUE, stored.getEnable());
            assertEquals(Boolean.FALSE, stored.getMatchAll());
            assertEquals("matrix-a", stored.getNamespaceId());
            assertEquals("matrix-token", stored.getAccessToken());
        }
    }

    private static void verifyReservation(final AppAuthRequestMapper mapper) {
        AppAuthRequestDO row = new AppAuthRequestDO();
        row.setId("matrix-reservation");
        row.setCallerKey("matrix-caller");
        row.setNamespaceId("matrix-a");
        row.setRequestId("matrix-request");
        row.setRequestHash("matrix-hash");
        row.setState("CREATED");
        mapper.reserveIfAbsent(row);
        assertNotNull(mapper.selectByKeyForUpdate(row.getCallerKey(), row.getNamespaceId(), row.getRequestId()));
        mapper.reserveIfAbsent(row);
        assertEquals(1, mapper.completeCreated(row.getId(), "matrix-auth", "CREATED"));
        assertEquals(0, mapper.completeCreated(row.getId(), "second-auth", "CREATED"));
        assertEquals("matrix-auth", mapper.selectByKey(row.getCallerKey(), row.getNamespaceId(), row.getRequestId()).getAuthId());
    }
}
