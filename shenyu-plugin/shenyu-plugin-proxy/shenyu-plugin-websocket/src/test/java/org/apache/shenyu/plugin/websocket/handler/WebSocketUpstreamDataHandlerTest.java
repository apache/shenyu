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

package org.apache.shenyu.plugin.websocket.handler;

import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.UpstreamCheckUtils;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamKey;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.MockedStatic;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;

import java.sql.Timestamp;
import java.util.List;
import java.util.Objects;
import java.util.Properties;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.when;

/**
 * Test case for {@link WebSocketUpstreamDataHandler}.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public class WebSocketUpstreamDataHandlerTest {

    private DiscoverySyncData discoverySyncData;

    private WebSocketUpstreamDataHandler webSocketUpstreamDataHandler;

    private MockedStatic<UpstreamCheckUtils> mockCheckUtils;

    @BeforeEach
    public void setUp() {
        this.webSocketUpstreamDataHandler = new WebSocketUpstreamDataHandler();
        List<DiscoveryUpstreamData> upstreamList = Stream.of(3)
                .map(weight -> DiscoveryUpstreamData.builder()
                        .url("mock-" + weight)
                        .dateUpdated(new Timestamp(System.currentTimeMillis()))
                        .build())
                .collect(Collectors.toList());
        this.discoverySyncData = mock(DiscoverySyncData.class);
        when(discoverySyncData.getSelectorId()).thenReturn("handler");
        when(discoverySyncData.getUpstreamDataList()).thenReturn(upstreamList);

        // mock static
        mockCheckUtils = mockStatic(UpstreamCheckUtils.class);
        mockCheckUtils.when(() -> UpstreamCheckUtils.checkUrl(anyString(), anyInt())).thenReturn(true);
    }

    @AfterEach
    public void tearDown() {
        UpstreamCacheManager.getInstance().removeByKey("handler");
        mockCheckUtils.close();
    }

    /**
     * Handler discovery upstream data test.
     */
    @Test
    public void handlerDiscoveryUpstreamDataTest() {
        webSocketUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);
        List<Upstream> result = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler");
        assertEquals(discoverySyncData.getUpstreamDataList().get(0).getUrl(), result.get(0).getUrl());
        DiscoverySyncData emptySyncData = new DiscoverySyncData();
        emptySyncData.setSelectorId(null);
        webSocketUpstreamDataHandler.handlerDiscoveryUpstreamData(emptySyncData);
    }

    /**
     * Handler discovery upstream props test.
     */
    @Test
    public void handlerDiscoveryUpstreamDataWithPropsTest() {
        Properties properties = new Properties();
        properties.setProperty("warmup", "20");
        properties.setProperty("healthCheckEnabled", "false");
        Timestamp created = Timestamp.valueOf("2025-01-02 03:04:05");
        DiscoveryUpstreamData discoveryUpstreamData = DiscoveryUpstreamData.builder()
                .url("mock-props")
                .status(0)
                .weight(10)
                .props(GsonUtils.getInstance().toJson(properties))
                .dateCreated(created)
                .build();
        when(discoverySyncData.getUpstreamDataList()).thenReturn(List.of(discoveryUpstreamData));

        webSocketUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);

        Upstream upstream = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler").get(0);
        assertEquals(20, upstream.getWarmup());
        assertEquals(created.getTime(), upstream.getTimestamp());
        assertFalse(upstream.isHealthCheckEnabled());
    }

    @Test
    public void handlerDiscoveryUpdatesProtocolAndPropsTest() {
        final DiscoveryUpstreamData original = DiscoveryUpstreamData.builder().url("mock-update:8080").protocol("ws://").status(0).weight(10)
                .props("{\"warmup\":\"10\",\"healthCheckEnabled\":\"false\"}").build();
        when(discoverySyncData.getUpstreamDataList()).thenReturn(List.of(original));
        webSocketUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);
        final Upstream cached = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler").get(0);
        final DiscoveryUpstreamData updated = DiscoveryUpstreamData.builder().url(original.getUrl()).protocol("wss://").status(0).weight(20)
                .props("{\"warmup\":\"30\",\"healthCheckEnabled\":\"false\"}").build();
        when(discoverySyncData.getUpstreamDataList()).thenReturn(List.of(updated));

        webSocketUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);

        final List<Upstream> after = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler");
        assertEquals(1, after.size());
        assertSame(cached, after.get(0));
        assertEquals("wss://mock-update:8080", cached.buildDomain());
        assertEquals(20, cached.getWeight());
        assertEquals(30, cached.getWarmup());
    }

    /**
     * Not-ready instances must not be selectable until an explicit ready sync.
     */
    @Test
    public void notReadyUpstreamIsNotSelectable() {
        DiscoveryUpstreamData notReady = DiscoveryUpstreamData.builder()
                .url("mock-not-ready")
                .status(0)
                .weight(10)
                .props("{\"notReady\":true}")
                .dateCreated(new Timestamp(System.currentTimeMillis()))
                .build();
        when(discoverySyncData.getUpstreamDataList()).thenReturn(List.of(notReady));

        webSocketUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);

        List<Upstream> excluded = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler");
        assertTrue(Objects.isNull(excluded) || excluded.isEmpty());

        DiscoveryUpstreamData ready = DiscoveryUpstreamData.builder()
                .url("mock-not-ready")
                .status(0)
                .weight(10)
                .props("{}")
                .dateCreated(new Timestamp(System.currentTimeMillis()))
                .build();
        when(discoverySyncData.getUpstreamDataList()).thenReturn(List.of(ready));

        webSocketUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);

        assertEquals(1, UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler").size());
    }

    /**
     * Remove discovery upstream data test.
     */
    @Test
    public void removeDiscoveryUpstreamDataTest() {
        webSocketUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);
        assertNotNull(UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler"));

        webSocketUpstreamDataHandler.removeDiscoveryUpstreamData(DiscoveryUpstreamKey.from(discoverySyncData));

        assertNull(UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler"));
    }

    /**
     * Plugin name test.
     */
    @Test
    public void pluginNameTest() {
        assertEquals(PluginEnum.WEB_SOCKET.getName(), webSocketUpstreamDataHandler.pluginName());
    }

    @Test
    public void testInstanceIdPropagatesFromProps() {
        DiscoveryUpstreamData podUpstream = DiscoveryUpstreamData.builder()
                .url("ws-reused:8080")
                .status(0)
                .weight(10)
                .props("{\"instanceId\":\"ws-pod-uid-1\"}")
                .dateCreated(new Timestamp(System.currentTimeMillis()))
                .build();
        when(discoverySyncData.getUpstreamDataList()).thenReturn(List.of(podUpstream));

        webSocketUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);

        List<Upstream> upstreams = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler");
        assertEquals(1, upstreams.size());
        assertEquals("ws-pod-uid-1", upstreams.get(0).getInstanceId());
    }
}
