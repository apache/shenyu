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

import jakarta.annotation.Resource;
import org.apache.shenyu.admin.AbstractSpringIntegrationTest;
import org.apache.shenyu.admin.model.entity.SelectorDO;
import org.apache.shenyu.admin.model.page.PageParameter;
import org.apache.shenyu.admin.model.query.SelectorQuery;
import org.apache.shenyu.common.utils.UUIDUtils;
import org.junit.jupiter.api.Test;
import org.springframework.transaction.annotation.Transactional;

import java.sql.Timestamp;
import java.util.Collections;
import java.util.List;
import java.util.Set;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.hasItems;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * Test Cases for SelectorMapper.
 */
public final class SelectorMapperTest extends AbstractSpringIntegrationTest {

    @Resource
    private SelectorMapper selectorMapper;

    @Test
    public void testSelectById() {
        SelectorDO selectorDO = buildSelectorDO();
        int insert = selectorMapper.insert(selectorDO);
        assertEquals(1, insert);

        SelectorDO selector = selectorMapper.selectById(selectorDO.getId());
        assertNotNull(selector);
        assertEquals(selectorDO.getId(), selector.getId());
        assertEquals(selectorDO.getContinued(), selector.getContinued());

        int delete = selectorMapper.delete(selectorDO.getId());
        assertEquals(1, delete);
    }

    @Test
    public void testSelectNamespaceIdById() {
        SelectorDO selectorDO = buildSelectorDO();
        assertEquals(1, selectorMapper.insert(selectorDO));

        assertEquals(SYS_DEFAULT_NAMESPACE_ID, selectorMapper.selectNamespaceIdById(selectorDO.getId()));
        assertNull(selectorMapper.selectNamespaceIdById("missing-selector"));

        assertEquals(1, selectorMapper.delete(selectorDO.getId()));
    }

    @Test
    public void testSelectByIdList() {

        SelectorDO selectorDO1 = buildSelectorDO();
        int insert1 = selectorMapper.insert(selectorDO1);
        assertEquals(1, insert1);

        SelectorDO selectorDO = buildSelectorDO();
        int insert = selectorMapper.insert(selectorDO);
        assertEquals(1, insert);

        Set<String> idSet = Stream.of(selectorDO1.getId(), selectorDO.getId()).collect(Collectors.toSet());
        List<SelectorDO> selectorList = selectorMapper.selectByIdSet(idSet);
        assertNotNull(selectorList);
        assertThat(selectorList, hasItems(selectorDO1, selectorDO));

    }

    @Test
    public void testSelectByIdSetAndNamespaceId() {
        SelectorDO defaultSelector = buildSelectorDO();
        SelectorDO otherNamespaceSelector = buildSelectorDO();
        otherNamespaceSelector.setNamespaceId("other-namespace");
        assertEquals(1, selectorMapper.insert(defaultSelector));
        assertEquals(1, selectorMapper.insert(otherNamespaceSelector));

        Set<String> idSet = Stream.of(defaultSelector.getId(), otherNamespaceSelector.getId()).collect(Collectors.toSet());
        List<SelectorDO> selectorList = selectorMapper.selectByIdSetAndNamespaceId(idSet, SYS_DEFAULT_NAMESPACE_ID);
        assertEquals(1, selectorList.size());
        assertEquals(defaultSelector.getId(), selectorList.get(0).getId());

        assertEquals(1, selectorMapper.delete(defaultSelector.getId()));
        assertEquals(1, selectorMapper.delete(otherNamespaceSelector.getId()));
    }

    @Test
    public void testDeleteByIdsAndNamespaceId() {
        SelectorDO defaultSelector = buildSelectorDO();
        SelectorDO otherNamespaceSelector = buildSelectorDO();
        otherNamespaceSelector.setNamespaceId("other-namespace");
        assertEquals(1, selectorMapper.insert(defaultSelector));
        assertEquals(1, selectorMapper.insert(otherNamespaceSelector));

        List<String> ids = Stream.of(defaultSelector.getId(), otherNamespaceSelector.getId()).collect(Collectors.toList());
        assertEquals(1, selectorMapper.deleteByIdsAndNamespaceId(ids, SYS_DEFAULT_NAMESPACE_ID));
        assertNull(selectorMapper.selectById(defaultSelector.getId()));
        assertNotNull(selectorMapper.selectById(otherNamespaceSelector.getId()));

        assertEquals(1, selectorMapper.delete(otherNamespaceSelector.getId()));
    }

    @Test
    public void testSelectByQuery() {
        SelectorDO selectorDO = buildSelectorDO();
        int insert = selectorMapper.insert(selectorDO);
        assertEquals(1, insert);

        SelectorQuery query = new SelectorQuery(selectorDO.getPluginId(), selectorDO.getSelectorName(), new PageParameter(), SYS_DEFAULT_NAMESPACE_ID);
        List<SelectorDO> list = selectorMapper.selectByQuery(query);
        assertNotNull(list);
        assertEquals(list.size(), 1);
        assertNotNull(selectorDO.getPluginId(), list.get(0).getPluginId());

        int delete = selectorMapper.delete(selectorDO.getId());
        assertEquals(1, delete);
    }

    @Test
    public void testFindByPluginId() {
        SelectorDO selectorDO = buildSelectorDO();
        int insert = selectorMapper.insert(selectorDO);
        assertEquals(1, insert);

        List<SelectorDO> list = selectorMapper.findByPluginIdAndNamespaceId(selectorDO.getPluginId(), selectorDO.getNamespaceId());
        assertNotNull(list);
        assertEquals(list.size(), 1);
        assertNotNull(selectorDO.getPluginId(), list.get(0).getPluginId());

        int delete = selectorMapper.delete(selectorDO.getId());
        assertEquals(1, delete);
    }

    @Test
    public void testSelectByName() {
        SelectorDO selectorDO = buildSelectorDO();
        int insert = selectorMapper.insert(selectorDO);
        assertEquals(1, insert);
        List<SelectorDO> doList = selectorMapper.selectByNameAndNamespaceId(selectorDO.getSelectorName(), SYS_DEFAULT_NAMESPACE_ID);
        assertEquals(doList.size(), 1);
        assertNotNull(doList.get(0));
        assertEquals(selectorDO.getSelectorName(), doList.get(0).getSelectorName());

        int delete = selectorMapper.delete(selectorDO.getId());
        assertEquals(1, delete);
    }

    @Test
    public void testCountByQuery() {
        SelectorDO selectorDO = buildSelectorDO();
        int insert = selectorMapper.insert(selectorDO);
        assertEquals(1, insert);

        SelectorQuery query = new SelectorQuery(selectorDO.getPluginId(), selectorDO.getSelectorName(), new PageParameter(), SYS_DEFAULT_NAMESPACE_ID);
        Integer count = selectorMapper.countByQuery(query);
        assertNotNull(count);
        assertEquals(Integer.valueOf(1), count);

        int delete = selectorMapper.delete(selectorDO.getId());
        assertEquals(1, delete);
    }

    @Test
    public void testInsert() {
        SelectorDO selectorDO = buildSelectorDO();
        int insert = selectorMapper.insert(selectorDO);
        assertEquals(1, insert);

        int delete = selectorMapper.delete(selectorDO.getId());
        assertEquals(1, delete);
    }

    @Test
    public void testInsertSelective() {
        SelectorDO selectorDO = buildSelectorDO();
        int insert = selectorMapper.insertSelective(selectorDO);
        assertEquals(1, insert);

        int delete = selectorMapper.delete(selectorDO.getId());
        assertEquals(1, delete);
    }

    @Test
    public void testUpdate() {
        SelectorDO selectorDO = buildSelectorDO();
        int insert = selectorMapper.insert(selectorDO);
        assertEquals(1, insert);

        selectorDO.setHandle("handle-test");
        int count = selectorMapper.update(selectorDO);
        assertEquals(1, count);

        int delete = selectorMapper.delete(selectorDO.getId());
        assertEquals(1, delete);
    }

    @Test
    public void testUpdateSelective() {
        SelectorDO selectorDO = buildSelectorDO();
        int insert = selectorMapper.insert(selectorDO);
        assertEquals(1, insert);

        selectorDO.setHandle("handle-test");
        int count = selectorMapper.updateSelective(selectorDO);
        assertEquals(1, count);

        int delete = selectorMapper.delete(selectorDO.getId());
        assertEquals(1, delete);
    }

    @Test
    public void testDelete() {
        SelectorDO selectorDO = buildSelectorDO();
        int insert = selectorMapper.insert(selectorDO);
        assertEquals(1, insert);

        int count = selectorMapper.delete(selectorDO.getId());
        assertEquals(1, count);
    }

    @Test
    public void testDeleteByPluginId() {
        SelectorDO selectorDO = buildSelectorDO();
        int insert = selectorMapper.insert(selectorDO);
        assertEquals(1, insert);

        int count = selectorMapper.deleteByPluginId(selectorDO.getPluginId());
        assertEquals(1, count);
    }

    @Test
    public void testSelectAll() {
        SelectorDO selectorDO = buildSelectorDO();
        int insert = selectorMapper.insert(selectorDO);
        assertEquals(1, insert);

        List<SelectorDO> list = selectorMapper.selectAll();
        assertNotNull(list);
        assertEquals(list.size(), 1);
        assertNotNull(selectorDO.getPluginId(), list.get(0).getPluginId());

        int delete = selectorMapper.delete(selectorDO.getId());
        assertEquals(1, delete);
    }

    @Test
    @Transactional
    public void testCountMatchesFilteredList() {
        SelectorDO first = buildSelectorDO();
        first.setSelectorName("permission-keyword-first");
        SelectorDO second = buildSelectorDO();
        second.setSelectorName("permission-keyword-second");
        SelectorDO otherNamespace = buildSelectorDO();
        otherNamespace.setSelectorName("permission-keyword-other");
        otherNamespace.setNamespaceId("other-namespace");
        SelectorDO otherPlugin = buildSelectorDO();
        otherPlugin.setSelectorName("permission-keyword-plugin");
        otherPlugin.setPluginId("other-plugin");
        List<SelectorDO> selectors = List.of(first, second, otherNamespace, otherPlugin);
        selectors.forEach(selectorMapper::insert);
        SelectorQuery query = new SelectorQuery(List.of(first.getPluginId()), "keyword", new PageParameter(), SYS_DEFAULT_NAMESPACE_ID);
        query.setFilterIds(selectors.stream().map(SelectorDO::getId).collect(Collectors.toList()));
        assertEquals(2, selectorMapper.countByQuery(query));
        assertEquals(selectorMapper.selectByQuery(query).size(), selectorMapper.countByQuery(query));
        query.setName(first.getSelectorName());
        assertEquals(1, selectorMapper.countByQuery(query));
        query.setName("missing-keyword");
        assertEquals(0, selectorMapper.countByQuery(query));
    }

    @Test
    @Transactional
    public void testEmptyPermissionFilterMatchesNothing() {
        SelectorDO selectorDO = buildSelectorDO();
        selectorMapper.insert(selectorDO);
        SelectorQuery query = new SelectorQuery(selectorDO.getPluginId(), null, new PageParameter(), SYS_DEFAULT_NAMESPACE_ID);
        query.setFilterIds(Collections.emptyList());

        assertEquals(0, selectorMapper.countByQuery(query));
        assertEquals(0, selectorMapper.selectByQuery(query).size());

        query.setFilterIds(null);
        assertEquals(1, selectorMapper.countByQuery(query));
        assertEquals(1, selectorMapper.selectByQuery(query).size());
    }

    private SelectorDO buildSelectorDO() {
        Timestamp currentTime = new Timestamp(System.currentTimeMillis());
        return SelectorDO.builder()
                .id(UUIDUtils.getInstance().generateShortUuid())
                .dateCreated(currentTime)
                .dateUpdated(currentTime)
                .pluginId("test-plugin-id")
                .selectorName("test-name")
                .matchMode(1)
                .selectorType(1)
                .sortCode(1)
                .enabled(Boolean.TRUE)
                .logged(Boolean.TRUE)
                .matchRestful(false)
                .continued(Boolean.TRUE)
                .handle("handle")
                .namespaceId(SYS_DEFAULT_NAMESPACE_ID)
                .build();
    }
}
