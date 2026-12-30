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

package org.apache.shenyu.admin.mapper.pilot;

import com.baomidou.mybatisplus.annotation.IdType;
import com.baomidou.mybatisplus.annotation.TableName;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.config.GlobalConfig;
import com.baomidou.mybatisplus.core.mapper.BaseMapper;
import com.baomidou.mybatisplus.spring.MybatisSqlSessionFactoryBean;
import com.github.pagehelper.PageInterceptor;
import org.apache.ibatis.exceptions.PersistenceException;
import org.apache.ibatis.plugin.Interceptor;
import org.apache.ibatis.session.SqlSession;
import org.apache.ibatis.session.SqlSessionFactory;
import org.apache.shenyu.admin.config.DataBaseConfiguration;
import org.apache.shenyu.admin.mapper.TagMapper;
import org.apache.shenyu.admin.model.entity.BaseDO;
import org.apache.shenyu.admin.model.entity.TagDO;
import org.springframework.core.io.ClassPathResource;
import org.springframework.core.io.Resource;

import javax.sql.DataSource;
import java.sql.Savepoint;
import java.sql.SQLException;
import java.sql.Timestamp;
import java.util.List;
import java.util.Objects;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Profile-only alternative session factory and real Mapper comparison for the global API-document tag table.
 */
public final class TagMapperPilot {

    private TagMapperPilot() {
    }

    /**
     * Load the production XML, type handlers and dialect interceptors before adding one generated Mapper.
     *
     * @param source database under test
     * @param dialect configured Admin dialect
     * @param mapperXmls all Admin mapper XML resources
     * @param interceptors production dialect interceptors from MapperConfig
     * @param typeHandlersPackage package selected by the active Admin database profile
     * @return experiment session factory
     * @throws Exception on invalid configuration
     */
    public static SqlSessionFactory buildFactory(final DataSource source, final String dialect, final Resource[] mapperXmls,
                                                  final Interceptor[] interceptors, final String typeHandlersPackage) throws Exception {
        MybatisSqlSessionFactoryBean factory = new MybatisSqlSessionFactoryBean();
        factory.setDataSource(source);
        factory.setConfigLocation(new ClassPathResource("mybatis/mybatis-config.xml"));
        factory.setMapperLocations(mapperXmls);
        factory.setDatabaseIdProvider(new DataBaseConfiguration().databaseIdProvider(dialect));
        factory.setTypeHandlersPackage(typeHandlersPackage);
        factory.setPlugins(interceptors);
        factory.setGlobalConfig(new GlobalConfig().setBanner(false).setDbConfig(new GlobalConfig.DbConfig().setIdType(IdType.INPUT)));
        final SqlSessionFactory sessions = factory.getObject();
        assertNotNull(sessions);
        sessions.getConfiguration().addMapper(PilotTagMapper.class);
        assertEquals(1, sessions.getConfiguration().getInterceptors().stream().filter(PageInterceptor.class::isInstance).count());
        return sessions;
    }

    /**
     * Compare generated single-table operations with the retained XML mapper in the caller's transaction.
     *
     * @param session real transactional session
     * @throws SQLException on database errors
     */
    public static void verifyCrud(final SqlSession session) throws SQLException {
        final PilotTagMapper generated = session.getMapper(PilotTagMapper.class);
        final TagMapper xml = session.getMapper(TagMapper.class);
        final Savepoint start = session.getConnection().setSavepoint();
        final PilotTag row = new PilotTag();
        final String id = "8162-tag-generated";
        final Timestamp timestamp = Timestamp.valueOf("2026-01-02 03:04:05.123");
        row.setId(id);
        row.setDateCreated(timestamp);
        row.setDateUpdated(timestamp);
        row.tagName = "8162-generated-name";
        row.tagDesc = "original description";
        row.parentTagId = "8162-generated-parent";
        row.ext = "original extension";
        assertEquals(1, generated.insert(row));
        assertEquals(id, row.getId());
        assertEquals(timestamp, generated.selectById(id).getDateCreated());
        assertEquals(timestamp, xml.selectByPrimaryKey(id).getDateUpdated());

        final LambdaQueryWrapper<PilotTag> names = new LambdaQueryWrapper<PilotTag>().eq(PilotTag::getTagName, row.tagName);
        assertEquals(List.of(id), generated.selectList(names).stream().map(PilotTag::getId).toList());
        assertEquals(List.of(id), xml.selectByParentTagIds(List.of(row.parentTagId)).stream().map(TagDO::getId).toList());

        final PilotTag patch = new PilotTag();
        patch.setId(id);
        patch.tagDesc = "new description";
        assertEquals(1, generated.updateById(patch));
        final TagDO updated = xml.selectByPrimaryKey(id);
        assertEquals(row.tagName, updated.getTagName());
        assertEquals(row.ext, updated.getExt());
        assertEquals(patch.tagDesc, updated.getTagDesc());
        updated.setTagDesc("explicit replacement");
        assertEquals(1, xml.updateByPrimaryKey(updated));
        assertEquals(updated.getTagDesc(), generated.selectById(id).tagDesc);
        assertFullUpdateNullContract(session, xml, updated);
        assertEquals(1, generated.deleteById(id));
        assertEquals(0, generated.deleteById(id));
        assertEquals(0, generated.updateById(patch));
        assertEquals(1, generated.insert(row));
        session.getConnection().rollback(start);
        session.clearCache();
        assertNull(generated.selectById(id));
    }

    private static void assertFullUpdateNullContract(final SqlSession session, final TagMapper xml, final TagDO row) throws SQLException {
        final Savepoint before = session.getConnection().setSavepoint();
        row.setExt(null);
        final PersistenceException failure = assertThrows(PersistenceException.class, () -> xml.updateByPrimaryKey(row));
        Throwable cause = failure;
        while (Objects.nonNull(cause.getCause()) && !(cause instanceof SQLException)) {
            cause = cause.getCause();
        }
        final SQLException sql = assertInstanceOf(SQLException.class, cause);
        final boolean constraintState = Objects.nonNull(sql.getSQLState()) && sql.getSQLState().startsWith("23");
        assertTrue(constraintState || sql.getErrorCode() == 1407 || sql.getErrorCode() == 1400, sql::getMessage);
        session.getConnection().rollback(before);
        session.clearCache();
        assertEquals("original extension", xml.selectByPrimaryKey(row.getId()).getExt());
    }

    interface PilotTagMapper extends BaseMapper<PilotTag> {
    }

    @TableName("tag")
    static final class PilotTag extends BaseDO {

        private static final long serialVersionUID = 1L;

        private String tagName;

        private String tagDesc;

        private String parentTagId;

        private String ext;

        public String getTagName() {
            return tagName;
        }
    }
}
