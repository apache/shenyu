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

import org.apache.shenyu.admin.AbstractSpringIntegrationTest;
import org.apache.shenyu.admin.discovery.DiscoveryDataChangedEventSyncListener;
import org.apache.shenyu.admin.discovery.listener.DiscoveryDataChangedEvent;
import org.apache.shenyu.admin.discovery.parse.CustomDiscoveryUpstreamParser;
import org.apache.shenyu.admin.model.entity.DiscoveryUpstreamDO;
import org.apache.shenyu.admin.transfer.DiscoveryTransfer;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.UUIDUtils;
import org.apache.shenyu.registry.api.entity.InstanceEntity;
import org.apache.shenyu.registry.api.path.InstancePathConstants;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import jakarta.annotation.Resource;
import java.sql.Timestamp;
import java.util.Collections;
import java.util.List;

import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;

class DiscoveryUpstreamMapperTest extends AbstractSpringIntegrationTest {

    @Resource
    private DiscoveryUpstreamMapper discoveryUpstreamMapper;

    private final DiscoveryUpstreamDO discoveryUpstreamDO = build();

    @BeforeEach
    void setUp() {

        insert();
    }

    @AfterEach
    void remove() {
        discoveryUpstreamMapper.deleteByIds(Collections.singletonList(discoveryUpstreamDO.getId()));
    }

    @Test
    void selectPageUpstreams() {
        assertEquals(discoveryUpstreamDO.getId(), discoveryUpstreamMapper.selectByDiscoveryHandlerIds(Collections.singletonList(discoveryUpstreamDO.getDiscoveryHandlerId())).get(0).getId());
        assertEquals(0, discoveryUpstreamMapper.selectByDiscoveryHandlerIds(Collections.emptyList()).size());
        assertEquals(0, discoveryUpstreamMapper.selectByDiscoveryHandlerIds(Collections.singletonList("missing")).size());
    }

    @Test
    void existed() {

        Boolean b = discoveryUpstreamMapper.existed(discoveryUpstreamDO.getId());
        assertEquals(true, b);
    }

    @Test
    void selectByIds() {

        List<DiscoveryUpstreamDO> dos = discoveryUpstreamMapper.selectByIds(Collections.singletonList(discoveryUpstreamDO.getId()));
        assertEquals(1, dos.size());
        assertEquals("1", dos.get(0).getDiscoveryHandlerId());
    }

    void insert() {

        int count = discoveryUpstreamMapper.insert(discoveryUpstreamDO);
        assertEquals(1, count);
    }

    @Test
    void update() {

        discoveryUpstreamDO.setDiscoveryHandlerId("2");
        discoveryUpstreamMapper.update(discoveryUpstreamDO);
        List<DiscoveryUpstreamDO> dos = discoveryUpstreamMapper.selectByIds(Collections.singletonList(discoveryUpstreamDO.getId()));
        assertEquals("2", dos.get(0).getDiscoveryHandlerId());
    }

    @Test
    void updateDiscoveryHandlerIdAndUrlWithoutDatabaseId() {
        DiscoveryUpstreamData upstreamData = GsonUtils.getInstance().fromJson(
                "{\"url\":\"test\",\"protocol\":\"https://\",\"status\":0,\"weight\":50,\"props\":\"{}\"}", DiscoveryUpstreamData.class);
        DiscoveryUpstreamDO updated = DiscoveryTransfer.INSTANCE.mapToDo(upstreamData);
        assertNull(updated.getId());
        updated.setDiscoveryHandlerId(discoveryUpstreamDO.getDiscoveryHandlerId());
        updated.setDateUpdated(new Timestamp(System.currentTimeMillis()));

        assertEquals(1, discoveryUpstreamMapper.updateDiscoveryHandlerIdAndUrl(updated));

        DiscoveryUpstreamDO stored = discoveryUpstreamMapper.selectByDiscoveryHandlerIdAndUrl(updated.getDiscoveryHandlerId(), updated.getUpstreamUrl());
        assertEquals(discoveryUpstreamDO.getId(), stored.getId());
        assertEquals("https://", stored.getProtocol());
        assertEquals(0, stored.getUpstreamStatus());
        assertEquals(50, stored.getWeight());
        assertEquals("{}", stored.getProps());
        assertEquals(discoveryUpstreamDO.getDateCreated(), stored.getDateCreated());
        assertEquals(updated.getDateUpdated(), stored.getDateUpdated());
    }

    @Test
    void deleteByIds() {

        discoveryUpstreamMapper.deleteByIds(Collections.singletonList(discoveryUpstreamDO.getId()));
        List<DiscoveryUpstreamDO> dos = discoveryUpstreamMapper.selectByIds(Collections.singletonList(discoveryUpstreamDO.getId()));
        assertEquals(0, dos.size());
    }

    @Test
    void deleteRemovesThePersistedUpstreamForAnInstancePayload() {
        InstanceEntity instance = new InstanceEntity("orders", "127.0.0.1", 8081);
        DiscoveryUpstreamDO target = build();
        target.setUpstreamUrl("127.0.0.1:8081");
        assertEquals(1, discoveryUpstreamMapper.insert(target));
        try {
            DiscoverySyncData context = new DiscoverySyncData();
            context.setSelectorId("orders-selector");
            context.setDiscoveryHandlerId(target.getDiscoveryHandlerId());
            context.setNamespaceId(SYS_DEFAULT_NAMESPACE_ID);
            context.setPluginName("divide");
            DiscoveryDataChangedEventSyncListener listener = new DiscoveryDataChangedEventSyncListener(
                    event -> { }, discoveryUpstreamMapper, new CustomDiscoveryUpstreamParser(Collections.emptyMap()), context, "etcd", null);
            String node = InstancePathConstants.buildRealNode(InstancePathConstants.buildInstanceParentPath(instance.getAppName()), target.getUpstreamUrl());
            listener.onChange(new DiscoveryDataChangedEvent(node, GsonUtils.getInstance().toJson(instance), DiscoveryDataChangedEvent.Event.DELETED));

            assertNull(discoveryUpstreamMapper.selectByDiscoveryHandlerIdAndUrl(target.getDiscoveryHandlerId(), target.getUpstreamUrl()));
            assertEquals(discoveryUpstreamDO.getId(), discoveryUpstreamMapper.selectByDiscoveryHandlerIdAndUrl(
                    discoveryUpstreamDO.getDiscoveryHandlerId(), discoveryUpstreamDO.getUpstreamUrl()).getId());
        } finally {
            discoveryUpstreamMapper.deleteByIds(Collections.singletonList(target.getId()));
        }
    }

    private DiscoveryUpstreamDO build() {

        DiscoveryUpstreamDO discoveryUpstreamDO = new DiscoveryUpstreamDO();
        discoveryUpstreamDO.setId(UUIDUtils.getInstance().generateShortUuid());
        discoveryUpstreamDO.setDiscoveryHandlerId("1");
        discoveryUpstreamDO.setUpstreamStatus(1);
        discoveryUpstreamDO.setWeight(1);
        discoveryUpstreamDO.setProps("test");
        discoveryUpstreamDO.setUpstreamUrl("test");
        discoveryUpstreamDO.setProtocol("test");
        discoveryUpstreamDO.setNamespaceId(SYS_DEFAULT_NAMESPACE_ID);
        discoveryUpstreamDO.setDateCreated(new Timestamp(System.currentTimeMillis()));
        discoveryUpstreamDO.setDateUpdated(new Timestamp(System.currentTimeMillis()));
        return discoveryUpstreamDO;
    }
}
