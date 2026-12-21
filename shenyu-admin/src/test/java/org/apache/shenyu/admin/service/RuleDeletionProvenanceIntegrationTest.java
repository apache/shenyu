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

import org.apache.ibatis.session.SqlSessionFactory;
import org.apache.shenyu.admin.mapper.AgentGatewayImportMapper;
import org.apache.shenyu.admin.mapper.PluginMapper;
import org.apache.shenyu.admin.mapper.RuleConditionMapper;
import org.apache.shenyu.admin.mapper.RuleMapper;
import org.apache.shenyu.admin.mapper.SelectorMapper;
import org.apache.shenyu.admin.mapper.ShenyuDictMapper;
import org.apache.shenyu.admin.model.entity.AgentGatewayImportDO;
import org.apache.shenyu.admin.model.entity.SelectorDO;
import org.apache.shenyu.admin.model.event.selector.BatchSelectorDeletedEvent;
import org.apache.shenyu.admin.service.impl.RuleServiceImpl;
import org.apache.shenyu.admin.service.permission.PluginDataPermissionChecker;
import org.apache.shenyu.admin.service.publish.RuleEventPublisher;
import org.apache.shenyu.admin.validation.validator.DivideProfileValidator;
import org.junit.jupiter.api.Test;
import org.mybatis.spring.SqlSessionFactoryBean;
import org.mybatis.spring.SqlSessionTemplate;
import org.mybatis.spring.transaction.SpringManagedTransactionFactory;
import org.springframework.aop.framework.ProxyFactory;
import org.springframework.core.io.ClassPathResource;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.jdbc.datasource.DataSourceTransactionManager;
import org.springframework.jdbc.datasource.DriverManagerDataSource;
import org.springframework.jdbc.datasource.init.ResourceDatabasePopulator;
import org.springframework.transaction.annotation.AnnotationTransactionAttributeSource;
import org.springframework.transaction.interceptor.TransactionInterceptor;

import java.sql.Timestamp;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.UUID;

import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.AdditionalAnswers.delegatesTo;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;

/** Integration tests for atomic rule and OpenAPI import provenance deletion. */
class RuleDeletionProvenanceIntegrationTest {

    private static final String SELECTOR_ID = "selector";

    private static final Timestamp CREATED = Timestamp.valueOf("2026-12-16 00:00:00");

    @Test
    void deletingRulesRemovesOnlyMatchingNamespaceProvenance() throws Exception {
        TestDatabase database = new TestDatabase();
        database.insertRule("default-rule", SYS_DEFAULT_NAMESPACE_ID);
        database.insertProvenance("default-rule", SYS_DEFAULT_NAMESPACE_ID);
        database.insertRule("other-rule", "other-namespace");
        database.insertProvenance("other-rule", "other-namespace");
        database.insertRule("rule-without-provenance", SYS_DEFAULT_NAMESPACE_ID);

        assertEquals(2, database.ruleService.deleteByIdsAndNamespaceId(
                Arrays.asList("default-rule", "other-rule", "rule-without-provenance"), SYS_DEFAULT_NAMESPACE_ID));

        assertEquals(0, database.countRule("default-rule"));
        assertEquals(0, database.countProvenance("default-rule", SYS_DEFAULT_NAMESPACE_ID));
        assertEquals(0, database.countRule("rule-without-provenance"));
        assertEquals(0, database.countProvenance("rule-without-provenance", SYS_DEFAULT_NAMESPACE_ID));
        assertEquals(1, database.countRule("other-rule"));
        assertEquals(1, database.countProvenance("other-rule", "other-namespace"));
    }

    @Test
    void deletingSelectorRemovesRuleAndProvenanceForEveryRuleNamespace() throws Exception {
        TestDatabase database = new TestDatabase();
        database.insertRule("default-rule", SYS_DEFAULT_NAMESPACE_ID);
        database.insertProvenance("default-rule", SYS_DEFAULT_NAMESPACE_ID);
        database.insertRule("other-rule", "other-namespace");
        database.insertProvenance("other-rule", "other-namespace");
        SelectorDO selector = SelectorDO.builder().id(SELECTOR_ID).namespaceId(SYS_DEFAULT_NAMESPACE_ID).build();
        BatchSelectorDeletedEvent event = new BatchSelectorDeletedEvent(Collections.singletonList(selector), "admin", Collections.emptyList());

        database.ruleService.onSelectorDeleted(event);

        assertEquals(0, database.countRule("default-rule"));
        assertEquals(0, database.countProvenance("default-rule", SYS_DEFAULT_NAMESPACE_ID));
        assertEquals(0, database.countRule("other-rule"));
        assertEquals(0, database.countProvenance("other-rule", "other-namespace"));
    }

    @Test
    void partialBatchDeletionPreservesProvenanceForSurvivingRules() throws Exception {
        TestDatabase database = new TestDatabase(false, true);
        database.insertRule("deleted-rule", SYS_DEFAULT_NAMESPACE_ID);
        database.insertProvenance("deleted-rule", SYS_DEFAULT_NAMESPACE_ID);
        database.insertRule("surviving-rule", SYS_DEFAULT_NAMESPACE_ID);
        database.insertProvenance("surviving-rule", SYS_DEFAULT_NAMESPACE_ID);

        assertEquals(1, database.ruleService.deleteByIdsAndNamespaceId(
                Arrays.asList("deleted-rule", "surviving-rule"), SYS_DEFAULT_NAMESPACE_ID));

        assertEquals(0, database.countRule("deleted-rule"));
        assertEquals(0, database.countProvenance("deleted-rule", SYS_DEFAULT_NAMESPACE_ID));
        assertEquals(1, database.countRule("surviving-rule"));
        assertEquals(1, database.countProvenance("surviving-rule", SYS_DEFAULT_NAMESPACE_ID));
    }

    @Test
    void provenanceCleanupFailureRollsBackRuleDeletion() throws Exception {
        TestDatabase database = new TestDatabase(true);
        database.insertRule("default-rule", SYS_DEFAULT_NAMESPACE_ID);
        database.insertProvenance("default-rule", SYS_DEFAULT_NAMESPACE_ID);
        doThrow(new IllegalStateException("simulated provenance cleanup failure"))
                .when(database.failingImportMapper).deleteByRuleId(anyString(), anyString());

        assertThrows(IllegalStateException.class,
                () -> database.ruleService.deleteByIdsAndNamespaceId(Collections.singletonList("default-rule"), SYS_DEFAULT_NAMESPACE_ID));

        assertEquals(1, database.countRule("default-rule"));
        assertEquals(1, database.countProvenance("default-rule", SYS_DEFAULT_NAMESPACE_ID));
    }

    @Test
    void selectorCascadeFailureRollsBackRuleDeletion() throws Exception {
        TestDatabase database = new TestDatabase();
        database.insertRule("default-rule", SYS_DEFAULT_NAMESPACE_ID);
        database.insertProvenance("default-rule", SYS_DEFAULT_NAMESPACE_ID);
        doThrow(new IllegalStateException("simulated event failure"))
                .when(database.eventPublisher).onDeleted(anyList(), any(BatchSelectorDeletedEvent.class));
        SelectorDO selector = SelectorDO.builder().id(SELECTOR_ID).namespaceId(SYS_DEFAULT_NAMESPACE_ID).build();
        BatchSelectorDeletedEvent event = new BatchSelectorDeletedEvent(Collections.singletonList(selector), "admin", Collections.emptyList());

        assertThrows(IllegalStateException.class, () -> database.ruleService.onSelectorDeleted(event));

        assertEquals(1, database.countRule("default-rule"));
        assertEquals(1, database.countProvenance("default-rule", SYS_DEFAULT_NAMESPACE_ID));
    }

    private static final class TestDatabase {

        private final JdbcTemplate jdbc;

        private final AgentGatewayImportMapper importMapper;

        private final AgentGatewayImportMapper failingImportMapper;

        private final RuleEventPublisher eventPublisher = mock(RuleEventPublisher.class);

        private final RuleServiceImpl ruleService;

        private TestDatabase() throws Exception {
            this(false, false);
        }

        private TestDatabase(final boolean failProvenanceCleanup) throws Exception {
            this(failProvenanceCleanup, false);
        }

        private TestDatabase(final boolean failProvenanceCleanup, final boolean deleteOnlyFirstRule) throws Exception {
            DriverManagerDataSource dataSource = new DriverManagerDataSource("jdbc:h2:mem:rule-delete-" + UUID.randomUUID()
                    + ";MODE=MySQL;DB_CLOSE_DELAY=-1", "sa", "");
            new ResourceDatabasePopulator(new ClassPathResource("sql-script/h2/schema.sql")).execute(dataSource);
            jdbc = new JdbcTemplate(dataSource);
            SqlSessionFactory factory = sessionFactory(dataSource);
            SqlSessionTemplate sessions = new SqlSessionTemplate(factory);
            importMapper = sessions.getMapper(AgentGatewayImportMapper.class);
            failingImportMapper = mock(AgentGatewayImportMapper.class, delegatesTo(importMapper));
            AgentGatewayImportMapper serviceImportMapper = failProvenanceCleanup ? failingImportMapper : importMapper;
            RuleMapper ruleMapper = sessions.getMapper(RuleMapper.class);
            if (deleteOnlyFirstRule) {
                final RuleMapper delegate = ruleMapper;
                RuleMapper partialRuleMapper = mock(RuleMapper.class, delegatesTo(ruleMapper));
                doAnswer(invocation -> delegate.deleteByIdsAndNamespaceId(
                        Collections.singletonList(invocation.<List<String>>getArgument(0).get(0)), invocation.getArgument(1)))
                        .when(partialRuleMapper).deleteByIdsAndNamespaceId(anyList(), anyString());
                ruleMapper = partialRuleMapper;
            }
            RuleServiceImpl target = new RuleServiceImpl(ruleMapper, sessions.getMapper(RuleConditionMapper.class),
                    mock(SelectorMapper.class), mock(PluginMapper.class), eventPublisher, mock(ShenyuDictMapper.class), serviceImportMapper,
                    mock(DataPermissionChecker.class), mock(PluginDataPermissionChecker.class), mock(DivideProfileValidator.class));
            ProxyFactory proxy = new ProxyFactory(target);
            proxy.setProxyTargetClass(true);
            proxy.addAdvice(new TransactionInterceptor(new DataSourceTransactionManager(dataSource), new AnnotationTransactionAttributeSource()));
            ruleService = (RuleServiceImpl) proxy.getProxy();
        }

        private void insertRule(final String id, final String namespaceId) {
            jdbc.update("INSERT INTO rule (id, selector_id, match_mode, rule_name, enabled, logged, match_restful, namespace_id, sort_code, handle) "
                    + "VALUES (?, ?, 0, ?, 1, 0, 0, ?, 0, '{}')", id, SELECTOR_ID, id, namespaceId);
        }

        private void insertProvenance(final String ruleId, final String namespaceId) {
            AgentGatewayImportDO record = new AgentGatewayImportDO();
            record.setId("import-" + ruleId);
            record.setRuleId(ruleId);
            record.setNamespaceId(namespaceId);
            record.setManifest("{}");
            record.setDateCreated(CREATED);
            record.setDateUpdated(CREATED);
            importMapper.insertSelective(record);
        }

        private int countRule(final String id) {
            return jdbc.queryForObject("SELECT COUNT(*) FROM rule WHERE id = ?", Integer.class, id);
        }

        private int countProvenance(final String ruleId, final String namespaceId) {
            return jdbc.queryForObject("SELECT COUNT(*) FROM agent_gateway_import WHERE rule_id = ? AND namespace_id = ?",
                    Integer.class, ruleId, namespaceId);
        }

        private SqlSessionFactory sessionFactory(final DriverManagerDataSource dataSource) throws Exception {
            SqlSessionFactoryBean factory = new SqlSessionFactoryBean();
            factory.setDataSource(dataSource);
            factory.setTransactionFactory(new SpringManagedTransactionFactory());
            org.apache.ibatis.session.Configuration configuration = new org.apache.ibatis.session.Configuration();
            configuration.setMapUnderscoreToCamelCase(true);
            factory.setConfiguration(configuration);
            factory.setMapperLocations(new ClassPathResource("mappers/rule-sqlmap.xml"), new ClassPathResource("mappers/rule-condition-sqlmap.xml"),
                    new ClassPathResource("mappers/agent-gateway-import-sqlmap.xml"));
            return factory.getObject();
        }
    }
}
