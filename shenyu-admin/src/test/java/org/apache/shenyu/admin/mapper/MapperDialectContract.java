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
import org.apache.ibatis.session.SqlSession;
import org.apache.shenyu.admin.model.entity.DataPermissionDO;
import org.apache.shenyu.admin.model.entity.MockRequestRecordDO;
import org.apache.shenyu.admin.model.entity.ResourceDO;
import org.apache.shenyu.admin.model.entity.SelectorDO;
import org.apache.shenyu.admin.model.entity.ShenyuDictDO;
import org.apache.shenyu.admin.model.query.NamespacePluginQuery;
import org.apache.shenyu.admin.model.vo.NamespacePluginVO;
import org.apache.shenyu.common.constant.Constants;

import java.sql.Timestamp;
import java.util.List;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/** Exercises representative vendor-sensitive mapper paths in the matrix transaction. */
final class MapperDialectContract {

    private MapperDialectContract() {
    }

    static void verify(final SqlSession session, final String dialect) {
        verifySelectorValues(session.getMapper(SelectorMapper.class), dialect);
        verifyLongHeader(session.getMapper(MockRequestRecordMapper.class));
        verifyBatch(session.getMapper(DataPermissionMapper.class));
        verifyReservedColumns(session);
        verifyJoinPagination(session.getMapper(NamespacePluginRelMapper.class));
    }

    private static void verifySelectorValues(final SelectorMapper mapper, final String dialect) {
        final SelectorDO selector = mapper.selectById("matrix-a1");
        assertNull(selector.getHandle());
        assertTrue(selector.getEnabled());
        assertFalse(selector.getLogged());
        selector.setEnabled(false);
        selector.setLogged(true);
        selector.setHandle("x".repeat(1024));
        assertEquals(1, mapper.update(selector));
        final SelectorDO stored = mapper.selectById(selector.getId());
        assertEquals(selector.getHandle(), stored.getHandle());
        assertFalse(stored.getEnabled());
        assertTrue(stored.getLogged());
        selector.setHandle("");
        assertEquals(1, mapper.update(selector));
        assertEquals("oracle".equals(dialect) ? null : "", mapper.selectById(selector.getId()).getHandle());
    }

    private static void verifyLongHeader(final MockRequestRecordMapper mapper) {
        final Timestamp time = Timestamp.valueOf("2026-01-02 03:04:05");
        final String header = "{\"matrix\":\"" + "a".repeat(8192) + "\"}";
        final MockRequestRecordDO record = MockRequestRecordDO.builder().id("matrix-header").apiId("matrix-api")
                .host("localhost").port(80).url("/matrix").pathVariable("path").query("query").header(header)
                .dateCreated(time).dateUpdated(time).build();
        assertEquals(1, mapper.insert(record));
        assertEquals(header, mapper.queryById(record.getId()).getHeader());
        final MockRequestRecordDO filter = new MockRequestRecordDO();
        filter.setId(record.getId());
        filter.setHeader(header);
        assertEquals(1, mapper.count(filter));
        filter.setHeader(header + "x");
        assertEquals(0, mapper.count(filter));
    }

    private static void verifyBatch(final DataPermissionMapper mapper) {
        final String user = "matrix-reader";
        final List<String> ids = List.of("matrix-a1", "matrix-a2");
        assertEquals(2, mapper.insertBatch(ids.stream().map(id -> DataPermissionDO.buildCreatePermissionDO(id, user, 0)).toList()));
        assertEquals(Set.copyOf(ids), Set.copyOf(mapper.selectDataIds(ids, user, 0)));
    }

    private static void verifyReservedColumns(final SqlSession session) {
        final ShenyuDictDO dict = session.getMapper(ShenyuDictMapper.class).selectByDictCodeAndDictName("MATCH_MODE", "and");
        assertEquals("matchMode", dict.getType());
        assertEquals("and", dict.getDesc());
        final List<ResourceDO> resources = session.getMapper(ResourceMapper.class).selectByPerms(List.of("system:authen:lifecycleRevoke"));
        assertEquals(1, resources.size());
        assertEquals(1, resources.get(0).getStatus());
    }

    private static void verifyJoinPagination(final NamespacePluginRelMapper mapper) {
        // Name filtering makes the joined plugin table necessary to both the data query and the count.
        final NamespacePluginQuery query = new NamespacePluginQuery("ai", null, null, Constants.SYS_DEFAULT_NAMESPACE_ID);
        final List<NamespacePluginVO> all = mapper.selectByQuery(query);
        assertTrue(all.size() >= 2);
        try (Page<Object> page = PageHelper.startPage(2, 1)) {
            final List<NamespacePluginVO> found = mapper.selectByQuery(query);
            assertEquals(all.size(), page.getTotal());
            assertEquals(1, found.size());
            assertEquals(all.get(1).getPluginId(), found.get(0).getPluginId());
            assertEquals(Constants.SYS_DEFAULT_NAMESPACE_ID, found.get(0).getNamespaceId());
        }
    }
}
