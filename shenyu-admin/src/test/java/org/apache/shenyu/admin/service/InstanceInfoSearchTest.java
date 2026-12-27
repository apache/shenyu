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

import com.github.pagehelper.PageHelper;
import com.github.pagehelper.PageInfo;
import jakarta.annotation.Resource;
import org.apache.shenyu.admin.AbstractSpringIntegrationTest;
import org.apache.shenyu.admin.mapper.InstanceInfoMapper;
import org.apache.shenyu.admin.model.entity.InstanceInfoDO;
import org.apache.shenyu.admin.model.page.CommonPager;
import org.apache.shenyu.admin.model.page.PageCondition;
import org.apache.shenyu.admin.model.query.InstanceQueryCondition;
import org.apache.shenyu.admin.model.vo.InstanceInfoVO;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.sql.Timestamp;
import java.util.List;
import java.util.Set;
import java.util.stream.Collectors;
import java.util.stream.IntStream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Test cases for the paged search of instances.
 */
public final class InstanceInfoSearchTest extends AbstractSpringIntegrationTest {

    private static final String NAMESPACE_ID = "instance-search";

    @Resource
    private InstanceInfoService instanceInfoService;

    @Resource
    private InstanceInfoMapper instanceInfoMapper;

    @BeforeEach
    void setUp() {
        IntStream.rangeClosed(1, 15).forEach(index -> insert(index, NAMESPACE_ID, index <= 12 ? "10.0.0." + index : "10.0.1." + index, index % 5 == 0 ? 2 : 1));
        insert(16, "instance-search-other", "10.0.0.16", 1);
    }

    @AfterEach
    void tearDown() {
        IntStream.rangeClosed(1, 16).forEach(index -> instanceInfoMapper.delete("instance-search-" + index));
    }

    @Test
    void testSearchReturnsThePageAndTheTotal() {
        PageInfo<InstanceInfoVO> second = instanceInfoService.searchByPage(page(2, 10, new InstanceQueryCondition()));

        assertEquals(15, second.getTotal());
        assertEquals(5, second.getList().size());
        assertEquals(Set.of(NAMESPACE_ID), second.getList().stream().map(InstanceInfoVO::getNamespaceId).collect(Collectors.toSet()));
        CommonPager<InstanceInfoVO> pager = instanceInfoService.searchByPageToPager(page(1, 10, new InstanceQueryCondition()));
        assertEquals(15, pager.getPage().getTotalCount());
        assertEquals(10, pager.getDataList().size());
        assertEquals("{\"cpu\":4}", pager.getDataList().get(0).getInstanceInfo());
    }

    @Test
    void testSearchAppliesTheKeywordAndTheStatus() {
        InstanceQueryCondition keyword = new InstanceQueryCondition();
        keyword.setKeyword("10.0.1.");
        assertEquals(Set.of("10.0.1.13", "10.0.1.14", "10.0.1.15"), search(keyword));

        InstanceQueryCondition excluded = new InstanceQueryCondition();
        excluded.setKeyword("10.0.1.!10.0.1.14");
        assertEquals(Set.of("10.0.1.13", "10.0.1.15"), search(excluded));

        InstanceQueryCondition port = new InstanceQueryCondition();
        port.setKeyword("18007");
        assertEquals(Set.of("10.0.0.7"), search(port));

        InstanceQueryCondition offline = new InstanceQueryCondition();
        offline.setSwitchStatus(false);
        assertEquals(Set.of("10.0.0.5", "10.0.0.10", "10.0.1.15"), search(offline));

        InstanceQueryCondition online = new InstanceQueryCondition();
        online.setSwitchStatus(true);
        assertEquals(12, search(online).size());
    }

    @Test
    void testSearchByConditionDoesNotChangeThePreparedCondition() {
        InstanceQueryCondition condition = page(1, 20, new InstanceQueryCondition()).getCondition();
        condition.setKeyword("10.0.1.!10.0.1.14");
        instanceInfoService.doConditionPreProcessing(condition);

        // a second parse of the keyword would drop the excluded part
        assertEquals(2, instanceInfoService.searchByCondition(condition).size());
        assertEquals(2, instanceInfoService.searchByCondition(condition).size());
    }

    @Test
    void testSearchWithoutANamespaceReturnsNoInstance() {
        PageCondition<InstanceQueryCondition> pageCondition = page(1, 10, new InstanceQueryCondition());
        pageCondition.getCondition().setNamespaceId(null);

        assertEquals(0, instanceInfoService.searchByPage(pageCondition).getTotal());
    }

    @Test
    void testAPageWithoutAQueryDoesNotLimitTheNextQuery() {
        PageService<InstanceQueryCondition, InstanceInfoVO> withoutQuery = new PageService<>() {
        };

        assertEquals(0, withoutQuery.searchByPage(page(2, 10, new InstanceQueryCondition())).getTotal());

        assertNull(PageHelper.getLocalPage());
        List<InstanceInfoDO> all = instanceInfoMapper.findAllByNamespaceId(NAMESPACE_ID);
        assertEquals(15, all.size());
    }

    @Test
    void testAPageOfAFailedSearchDoesNotLimitTheNextQuery() {
        PageService<InstanceQueryCondition, InstanceInfoVO> failing = new PageService<>() {
            @Override
            public List<InstanceInfoVO> searchByCondition(final InstanceQueryCondition condition) {
                throw new IllegalStateException("before the query");
            }
        };

        assertThrows(IllegalStateException.class, () -> failing.searchByPage(page(2, 10, new InstanceQueryCondition())));

        assertNull(PageHelper.getLocalPage());
    }

    private Set<String> search(final InstanceQueryCondition condition) {
        return instanceInfoService.searchByPage(page(1, 20, condition)).getList().stream()
                .map(InstanceInfoVO::getInstanceIp).collect(Collectors.toSet());
    }

    private PageCondition<InstanceQueryCondition> page(final int pageNum, final int pageSize, final InstanceQueryCondition condition) {
        condition.setNamespaceId(NAMESPACE_ID);
        PageCondition<InstanceQueryCondition> pageCondition = new PageCondition<>();
        pageCondition.setPageNum(pageNum);
        pageCondition.setPageSize(pageSize);
        pageCondition.setCondition(condition);
        return pageCondition;
    }

    private void insert(final int index, final String namespaceId, final String ip, final int state) {
        Timestamp now = new Timestamp(1700000000000L + index * 1000L);
        InstanceInfoDO instance = new InstanceInfoDO();
        instance.setId("instance-search-" + index);
        instance.setDateCreated(now);
        instance.setDateUpdated(now);
        instance.setInstanceIp(ip);
        instance.setInstancePort(Integer.toString(18000 + index));
        instance.setInstanceType("bootstrap");
        // the form that an earlier version stored
        instance.setInstanceInfo("\"{\\\"cpu\\\":4}\"");
        instance.setInstanceState(state);
        instance.setNamespaceId(namespaceId);
        instanceInfoMapper.insert(instance);
    }
}
