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
import org.apache.shenyu.admin.model.query.ProxyApiKeyQuery;
import org.apache.shenyu.admin.model.vo.ProxyApiKeyVO;
import org.junit.jupiter.api.Test;
import org.springframework.core.io.ClassPathResource;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.jdbc.datasource.DriverManagerDataSource;
import org.springframework.jdbc.datasource.init.ResourceDatabasePopulator;

import javax.sql.DataSource;
import java.io.InputStream;
import java.util.List;
import java.util.Map;
import java.util.UUID;
import java.util.function.Function;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;

/**
 * Regression test for the selectByCondition column list: the query must select selector_id,
 * otherwise ProxyApiKeyVO.selectorId stays null and the list page fails inside the
 * real-key resolver (Caffeine throws NPE on a null key).
 */
public final class AiProxyApiKeyMapperTest {

    @Test
    public void selectByConditionPopulatesSelectorIdForEachRow() throws Exception {
        JdbcTemplate jdbc = newDataSource("ai-proxy-api-key-select");

        try {
            String insertSql = "INSERT INTO proxy_api_key_mapping"
                    + " (id, proxy_api_key, description, enabled, namespace_id, selector_id, date_created, date_updated)"
                    + " VALUES (?, ?, ?, ?, ?, ?, ?, ?)";
            jdbc.update(insertSql, "test-row-1", "key-1", "first", 1, "ns-1", "selector-1",
                    "2026-01-01 00:00:00", "2026-01-02 00:00:00");
            jdbc.update(insertSql, "test-row-2", "key-2", "second", 1, "ns-1", "selector-2",
                    "2026-01-01 00:00:00", "2026-01-03 00:00:00");

            try (SqlSession session = openSession(jdbc.getDataSource())) {
                AiProxyApiKeyMapper mapper = session.getMapper(AiProxyApiKeyMapper.class);

                List<ProxyApiKeyVO> rows = mapper.selectByCondition(new ProxyApiKeyQuery());

                assertEquals(2, rows.size());
                rows.forEach(row -> assertNotNull(row.getSelectorId(), "selectorId must be mapped"));
                Map<String, String> selectorIdById = rows.stream()
                        .collect(Collectors.toMap(ProxyApiKeyVO::getId, ProxyApiKeyVO::getSelectorId, (a, b) -> a));
                assertEquals("selector-1", selectorIdById.get("test-row-1"));
                assertEquals("selector-2", selectorIdById.get("test-row-2"));

                // the row-shaping contract the list page relies on
                Function<String, ProxyApiKeyVO> byId = id -> rows.stream()
                        .filter(row -> id.equals(row.getId())).findFirst().orElseThrow();
                assertEquals("key-1", byId.apply("test-row-1").getProxyApiKey());
                assertEquals(Boolean.TRUE, byId.apply("test-row-1").getEnabled());
                assertEquals("ns-1", byId.apply("test-row-1").getNamespaceId());
            }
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
        String mapperResource = "mappers/ai-proxy-api-key-sqlmap.xml";
        try (InputStream input = new ClassPathResource(mapperResource).getInputStream()) {
            new XMLMapperBuilder(input, configuration, mapperResource,
                    configuration.getSqlFragments()).parse();
        }
        return new SqlSessionFactoryBuilder().build(configuration).openSession();
    }
}
