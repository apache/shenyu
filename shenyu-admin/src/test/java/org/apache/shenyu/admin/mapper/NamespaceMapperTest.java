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

import org.apache.ibatis.builder.xml.XMLMapperBuilder;
import org.apache.ibatis.mapping.Environment;
import org.apache.ibatis.session.Configuration;
import org.apache.ibatis.session.SqlSession;
import org.apache.ibatis.session.SqlSessionFactoryBuilder;
import org.apache.ibatis.transaction.jdbc.JdbcTransactionFactory;
import org.apache.shenyu.admin.model.entity.NamespaceDO;
import org.apache.shenyu.admin.model.query.NamespaceQuery;
import org.junit.jupiter.api.Test;
import org.springframework.core.io.ClassPathResource;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.jdbc.datasource.DriverManagerDataSource;
import org.springframework.jdbc.datasource.init.ResourceDatabasePopulator;

import javax.sql.DataSource;
import java.io.InputStream;
import java.sql.Timestamp;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests for namespace name filtering and namespace scope.
 */
public final class NamespaceMapperTest {

    @Test
    public void testNameFilteringAndNamespaceScope() throws Exception {
        JdbcTemplate jdbc = newDataSource("namespace-filter");

        try {
            String insertSql = "INSERT INTO namespace (id, namespace_id, name) VALUES (?, ?, ?)";
            jdbc.update(insertSql, "test-foo", "ns-foo", "pr7703-foo");
            jdbc.update(insertSql, "test-prod-foo", "ns-prod-foo", "prod-pr7703-foo");
            jdbc.update(insertSql, "test-bar", "ns-bar", "pr7703-bar");

            try (SqlSession session = openSession(jdbc.getDataSource())) {
                NamespaceMapper mapper = session.getMapper(NamespaceMapper.class);
                NamespaceQuery query = new NamespaceQuery();
                query.setName("pr7703-foo");

                assertEquals(Set.of("ns-foo", "ns-prod-foo"),
                        namespaceIds(mapper.selectByQuery(query)));

                List<String> allowedNamespaces = List.of("ns-foo", "ns-bar");
                assertEquals(Set.of("ns-foo"), namespaceIds(
                        mapper.selectByNamespaceIdsAndName(allowedNamespaces, "pr7703-foo")));

                query.setName("pr7703-missing");
                assertTrue(mapper.selectByQuery(query).isEmpty());

                Set<String> allNamespaces = namespaceIds(mapper.selectAll());
                for (String name : new String[]{null, ""}) {
                    query.setName(name);
                    assertEquals(allNamespaces, namespaceIds(mapper.selectByQuery(query)));
                    assertEquals(Set.of("ns-foo", "ns-bar"), namespaceIds(
                            mapper.selectByNamespaceIdsAndName(allowedNamespaces, name)));
                }
            }
        } finally {
            jdbc.execute("SHUTDOWN");
        }
    }

    @Test
    public void testInsertSelectiveWritesTheGivenTimestamps() throws Exception {
        JdbcTemplate jdbc = newDataSource("namespace-insert-selective");
        try (SqlSession session = openSession(jdbc.getDataSource())) {
            NamespaceDO created = new NamespaceDO();
            created.setId("test-timestamps");
            created.setNamespaceId("ns-timestamps");
            created.setName("timestamps");
            Timestamp dateCreated = Timestamp.valueOf("2026-01-02 03:04:05");
            Timestamp dateUpdated = Timestamp.valueOf("2026-01-02 03:04:06");
            created.setDateCreated(dateCreated);
            created.setDateUpdated(dateUpdated);
            NamespaceMapper mapper = session.getMapper(NamespaceMapper.class);

            assertEquals(1, mapper.insertSelective(created));
            NamespaceDO stored = mapper.selectByNamespaceId("ns-timestamps");
            assertEquals(dateCreated, stored.getDateCreated());
            assertEquals(dateUpdated, stored.getDateUpdated());
        } finally {
            jdbc.execute("SHUTDOWN");
        }
    }

    @Test
    public void testInsertSelectiveWithoutTimestampsLeavesThemToTheColumnDefaults() throws Exception {
        JdbcTemplate jdbc = newDataSource("namespace-insert-selective-defaults");
        try (SqlSession session = openSession(jdbc.getDataSource())) {
            NamespaceDO created = new NamespaceDO();
            created.setId("test-defaults");
            created.setNamespaceId("ns-defaults");
            created.setName("defaults");
            NamespaceMapper mapper = session.getMapper(NamespaceMapper.class);

            assertEquals(1, mapper.insertSelective(created));
            NamespaceDO stored = mapper.selectByNamespaceId("ns-defaults");
            assertEquals("defaults", stored.getName());
            assertTrue(Objects.nonNull(stored.getDateCreated()));
            assertTrue(Objects.nonNull(stored.getDateUpdated()));
        } finally {
            jdbc.execute("SHUTDOWN");
        }
    }

    @Test
    public void testUpdateWritesEveryColumn() throws Exception {
        JdbcTemplate jdbc = newDataSource("namespace-update");
        try (SqlSession session = openSession(jdbc.getDataSource())) {
            NamespaceDO created = new NamespaceDO();
            created.setId("test-update");
            created.setNamespaceId("ns-update");
            created.setName("created");
            // the full insert writes the two timestamp columns, which the schema does not allow to be null
            created.setDateCreated(Timestamp.valueOf("2026-01-01 00:00:00"));
            created.setDateUpdated(Timestamp.valueOf("2026-01-01 00:00:00"));
            NamespaceMapper mapper = session.getMapper(NamespaceMapper.class);
            assertEquals(1, mapper.insert(created));
            Timestamp dateCreated = Timestamp.valueOf("2026-02-03 04:05:06");
            Timestamp dateUpdated = Timestamp.valueOf("2026-02-03 04:05:07");
            NamespaceDO changed = new NamespaceDO();
            changed.setNamespaceId("ns-update");
            changed.setName("renamed");
            changed.setDescription("described");
            changed.setDateCreated(dateCreated);
            changed.setDateUpdated(dateUpdated);

            assertEquals(1, mapper.update(changed));
            NamespaceDO stored = mapper.selectByNamespaceId("ns-update");
            assertEquals("renamed", stored.getName());
            assertEquals("described", stored.getDescription());
            assertEquals(dateCreated, stored.getDateCreated());
            assertEquals(dateUpdated, stored.getDateUpdated());
        } finally {
            jdbc.execute("SHUTDOWN");
        }
    }

    private JdbcTemplate newDataSource(final String name) {
        DriverManagerDataSource dataSource = new DriverManagerDataSource(
                "jdbc:h2:mem:" + name + "-" + UUID.randomUUID() + ";DB_CLOSE_DELAY=-1;MODE=MySQL", "sa", "");
        new ResourceDatabasePopulator(
                new ClassPathResource("sql-script/h2/schema.sql")).execute(dataSource);
        return new JdbcTemplate(dataSource);
    }

    private SqlSession openSession(final DataSource dataSource) throws Exception {
        Configuration configuration = new Configuration(
                new Environment("test", new JdbcTransactionFactory(), dataSource));
        configuration.setMapUnderscoreToCamelCase(true);
        String mapperResource = "mappers/namespace-sqlmap.xml";
        try (InputStream input = new ClassPathResource(mapperResource).getInputStream()) {
            new XMLMapperBuilder(input, configuration, mapperResource,
                    configuration.getSqlFragments()).parse();
        }
        return new SqlSessionFactoryBuilder().build(configuration).openSession();
    }

    private Set<String> namespaceIds(final List<NamespaceDO> namespaces) {
        return namespaces.stream()
                .map(NamespaceDO::getNamespaceId)
                .collect(Collectors.toSet());
    }
}
