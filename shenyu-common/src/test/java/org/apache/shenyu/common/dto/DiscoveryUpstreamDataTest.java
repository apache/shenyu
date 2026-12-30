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

package org.apache.shenyu.common.dto;

import org.apache.shenyu.common.dto.convert.selector.DiscoveryUpstream;
import org.junit.jupiter.api.Test;

import java.sql.Timestamp;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link DiscoveryUpstreamData}, {@link DiscoverySyncData}, and {@link DiscoveryUpstream}.
 */
final class DiscoveryUpstreamDataTest {

    @Test
    void testBuilderAccessorsEqualsAndHashCode() {
        Timestamp created = Timestamp.valueOf("2026-01-01 08:00:00");
        Timestamp updated = Timestamp.valueOf("2026-01-01 09:00:00");

        DiscoveryUpstreamData first = DiscoveryUpstreamData.builder()
                .id("up-1")
                .dateCreated(created)
                .dateUpdated(updated)
                .discoveryHandlerId("dh-1")
                .protocol("http://")
                .url("10.0.0.1:8080")
                .status(0)
                .weight(50)
                .props("{\"warmup\":10}")
                .namespaceId("ns-default")
                .build();

        final DiscoveryUpstreamData second = DiscoveryUpstreamData.Builder.builder()
                .id("up-1")
                .dateCreated(created)
                .dateUpdated(updated)
                .discoveryHandlerId("dh-1")
                .protocol("http://")
                .url("10.0.0.1:8080")
                .status(0)
                .weight(50)
                .props("{\"warmup\":10}")
                .namespaceId("ns-default")
                .build();

        assertEquals("up-1", first.getId());
        assertEquals(created, first.getDateCreated());
        assertEquals(updated, first.getDateUpdated());
        assertEquals("dh-1", first.getDiscoveryHandlerId());
        assertEquals("http://", first.getProtocol());
        assertEquals("10.0.0.1:8080", first.getUrl());
        assertEquals(0, first.getStatus());
        assertEquals(50, first.getWeight());
        assertEquals("{\"warmup\":10}", first.getProps());
        assertEquals("ns-default", first.getNamespaceId());

        assertEquals(first, first);
        assertEquals(first, second);
        assertEquals(first.hashCode(), second.hashCode());
        assertNotEquals(first, null);
        assertNotEquals(first, "other");

        second.setWeight(100);
        assertNotEquals(first, second);
        second.setWeight(50);
        second.setStatus(1);
        assertNotEquals(first, second);
    }

    @Test
    void testDiscoverySyncDataAndSelectorDiscoveryUpstream() {
        DiscoveryUpstreamData upstreamData = DiscoveryUpstreamData.builder()
                .id("up-2")
                .url("10.0.0.2:8080")
                .weight(80)
                .build();

        DiscoverySyncData syncData = new DiscoverySyncData();
        syncData.setSelectorId("sel-1");
        syncData.setSelectorName("/order");
        syncData.setPluginName("divide");
        syncData.setNamespaceId("ns-prod");
        syncData.setDiscoveryHandlerId("dh-2");
        syncData.setUpstreamDataList(List.of(upstreamData));

        assertEquals("sel-1", syncData.getSelectorId());
        assertEquals("/order", syncData.getSelectorName());
        assertEquals("divide", syncData.getPluginName());
        assertEquals("ns-prod", syncData.getNamespaceId());
        assertEquals("dh-2", syncData.getDiscoveryHandlerId());
        assertEquals(1, syncData.getUpstreamDataList().size());

        DiscoveryUpstream selectorUpstream = new DiscoveryUpstream();
        selectorUpstream.setProtocol("https://");
        selectorUpstream.setUpstreamHost("order.internal");
        selectorUpstream.setUpstreamUrl("10.0.0.2:8443");
        selectorUpstream.setStatus(true);
        selectorUpstream.setTimestamp(1700000000L);
        selectorUpstream.setWeight(75);
        selectorUpstream.setProp("{\"zone\":\"az1\"}");

        assertEquals("https://", selectorUpstream.getProtocol());
        assertEquals("order.internal", selectorUpstream.getUpstreamHost());
        assertEquals("10.0.0.2:8443", selectorUpstream.getUpstreamUrl());
        assertTrue(selectorUpstream.isStatus());
        assertEquals(1700000000L, selectorUpstream.getTimestamp());
        assertEquals(75, selectorUpstream.getWeight());
        assertEquals("{\"zone\":\"az1\"}", selectorUpstream.getProp());
    }
}
