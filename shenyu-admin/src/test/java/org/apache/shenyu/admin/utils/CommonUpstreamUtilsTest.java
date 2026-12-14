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

package org.apache.shenyu.admin.utils;

import org.apache.shenyu.admin.model.dto.DiscoveryUpstreamDTO;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.convert.selector.CommonUpstream;
import org.apache.shenyu.common.dto.convert.selector.DivideUpstream;
import org.apache.shenyu.common.dto.convert.selector.DubboUpstream;
import org.apache.shenyu.common.dto.convert.selector.GrpcUpstream;
import org.apache.shenyu.common.dto.convert.selector.TarsUpstream;
import org.apache.shenyu.common.dto.convert.selector.WebSocketUpstream;
import org.apache.shenyu.register.common.enums.EventType;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.List;

import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;

/**
 * Test case for {@link CommonUpstreamUtils}.
 */
public final class CommonUpstreamUtilsTest {

    private static final String HOST = "127.0.0.1";

    private static final Integer PORT = 8888;

    @Test
    public void buildDefaultDivideUpstreamWithHostAndPort() {
        DivideUpstream divideUpstream = CommonUpstreamUtils.buildDefaultDivideUpstream(HOST, PORT, SYS_DEFAULT_NAMESPACE_ID);
        Assertions.assertNotNull(divideUpstream);
        Assertions.assertEquals(HOST + ":" + PORT, divideUpstream.getUpstreamUrl());
        Assertions.assertEquals(divideUpstream.getUpstreamHost(), "localhost");
    }

    @Test
    public void buildDefaultDivideUpstreamWithPort() {
        DivideUpstream divideUpstream = CommonUpstreamUtils.buildDefaultAliveDivideUpstream(HOST);
        Assertions.assertNotNull(divideUpstream);
        Assertions.assertEquals(HOST, divideUpstream.getUpstreamUrl());
        Assertions.assertEquals(divideUpstream.getUpstreamHost(), "localhost");
    }

    @Test
    public void buildDivideUpstream() {
        DivideUpstream divideUpstream = CommonUpstreamUtils.buildDivideUpstream("http", HOST, PORT, SYS_DEFAULT_NAMESPACE_ID, EventType.REGISTER);
        Assertions.assertNotNull(divideUpstream);
        Assertions.assertEquals(HOST + ":" + PORT, divideUpstream.getUpstreamUrl());
        Assertions.assertEquals("http", divideUpstream.getProtocol());
    }

    @Test
    public void buildAliveDivideUpstream() {
        DivideUpstream divideUpstream = CommonUpstreamUtils.buildAliveDivideUpstream("http", HOST);
        Assertions.assertNotNull(divideUpstream);
        Assertions.assertEquals(HOST, divideUpstream.getUpstreamUrl());
        Assertions.assertEquals("http", divideUpstream.getProtocol());
    }

    @Test
    public void buildWebSocketUpstream() {
        WebSocketUpstream webSocketUpstream = CommonUpstreamUtils.buildWebSocketUpstream("tcp", HOST, PORT, SYS_DEFAULT_NAMESPACE_ID);
        Assertions.assertNotNull(webSocketUpstream);
        Assertions.assertEquals(HOST + ":" + PORT, webSocketUpstream.getUpstreamUrl());
        Assertions.assertEquals("tcp", webSocketUpstream.getProtocol());
    }

    @Test
    public void buildDefaultDubboUpstream() {
        DubboUpstream dubboUpstream = CommonUpstreamUtils.buildDefaultDubboUpstream(HOST, PORT);
        Assertions.assertNotNull(dubboUpstream);
        Assertions.assertEquals(HOST + ":" + PORT, dubboUpstream.getUpstreamUrl());
        Assertions.assertEquals("dubbo://", dubboUpstream.getProtocol());
    }

    @Test
    public void buildAliveDubboUpstream() {
        DubboUpstream dubboUpstream = CommonUpstreamUtils.buildAliveDubboUpstream(HOST);
        Assertions.assertNotNull(dubboUpstream);
        Assertions.assertEquals(HOST, dubboUpstream.getUpstreamUrl());
        Assertions.assertEquals("dubbo://", dubboUpstream.getProtocol());
    }

    @Test
    public void buildDefaultGrpcUpstream() {
        GrpcUpstream grpcUpstream = CommonUpstreamUtils.buildDefaultGrpcUpstream(HOST, PORT, SYS_DEFAULT_NAMESPACE_ID);
        Assertions.assertNotNull(grpcUpstream);
        Assertions.assertEquals(HOST + ":" + PORT, grpcUpstream.getUpstreamUrl());
        Assertions.assertNull(grpcUpstream.getProtocol());
    }

    @Test
    public void buildAliveGrpcUpstream() {
        GrpcUpstream grpcUpstream = CommonUpstreamUtils.buildAliveGrpcUpstream(HOST);
        Assertions.assertNotNull(grpcUpstream);
        Assertions.assertEquals(HOST, grpcUpstream.getUpstreamUrl());
        Assertions.assertNull(grpcUpstream.getProtocol());
    }

    @Test
    public void convertCommonUpstreamList() {
        List<DivideUpstream> existDivideUpstreams = new ArrayList<>();
        DivideUpstream divideUpstream = CommonUpstreamUtils.buildDivideUpstream("http", HOST, PORT, SYS_DEFAULT_NAMESPACE_ID, EventType.REGISTER);
        existDivideUpstreams.add(divideUpstream);

        List<CommonUpstream> commonUpstreams = CommonUpstreamUtils.convertCommonUpstreamList(existDivideUpstreams);
        Assertions.assertNotNull(commonUpstreams);
        Assertions.assertEquals(1, commonUpstreams.size());
        Assertions.assertEquals("http", commonUpstreams.get(0).getProtocol());
        Assertions.assertEquals(HOST + ":" + PORT, commonUpstreams.get(0).getUpstreamUrl());
        Assertions.assertNotNull(CommonUpstreamUtils.convertCommonUpstreamList(null));
        Assertions.assertNotNull(CommonUpstreamUtils.convertCommonUpstreamList(new ArrayList<>()));
    }

    @Test
    public void buildUrl() {
        String url = CommonUpstreamUtils.buildUrl(HOST, PORT);
        Assertions.assertEquals(HOST + ":" + PORT, url);
    }

    @Test
    public void testBuildDefaultDivideUpstreamWithNullPort() {
        // Test case: null port - should mark status as false
        DivideUpstream result = CommonUpstreamUtils.buildDefaultDivideUpstream(HOST, null, SYS_DEFAULT_NAMESPACE_ID);
        Assertions.assertNotNull(result);
        Assertions.assertFalse(result.isStatus());
        Assertions.assertEquals("localhost", result.getUpstreamHost());
        Assertions.assertEquals("http://", result.getProtocol());
    }

    @Test
    public void testBuildDefaultDivideUpstreamWithBlankHost() {
        // Test case: blank host - should mark status as false
        DivideUpstream result = CommonUpstreamUtils.buildDefaultDivideUpstream("", PORT, SYS_DEFAULT_NAMESPACE_ID);
        Assertions.assertNotNull(result);
        Assertions.assertFalse(result.isStatus());
    }

    @Test
    public void testBuildDefaultDivideUpstreamWithNullHostAndPort() {
        // Test case: null host and port
        DivideUpstream result = CommonUpstreamUtils.buildDefaultDivideUpstream(null, null, SYS_DEFAULT_NAMESPACE_ID);
        Assertions.assertNotNull(result);
        Assertions.assertFalse(result.isStatus());
    }

    @Test
    public void testBuildDefaultDiscoveryUpstreamDTO() {
        // Test case: normal case
        String protocol = "http";
        DiscoveryUpstreamDTO result = CommonUpstreamUtils.buildDefaultDiscoveryUpstreamDTO(HOST, PORT, protocol, SYS_DEFAULT_NAMESPACE_ID);
        Assertions.assertNotNull(result);
        Assertions.assertEquals(HOST + ":" + PORT, result.getUrl());
        Assertions.assertEquals(protocol, result.getProtocol());
        Assertions.assertEquals(0, result.getStatus());
        Assertions.assertEquals(Long.valueOf(50), Long.valueOf(result.getWeight()));
        Assertions.assertEquals(SYS_DEFAULT_NAMESPACE_ID, result.getNamespaceId());
        Assertions.assertNotNull(result.getProps());
    }

    @Test
    public void testBuildDefaultDiscoveryUpstreamDTOWithGrpcProtocol() {
        // Test case: grpc protocol
        String protocol = "grpc";
        DiscoveryUpstreamDTO result = CommonUpstreamUtils.buildDefaultDiscoveryUpstreamDTO(HOST, PORT, protocol, SYS_DEFAULT_NAMESPACE_ID);
        Assertions.assertNotNull(result);
        Assertions.assertEquals(protocol, result.getProtocol());
    }

    @Test
    public void testBuildDivideUpstreamWithDeletedEvent() {
        // Test case: DELETED event - should mark status as false
        DivideUpstream result = CommonUpstreamUtils.buildDivideUpstream("http://", HOST, PORT, SYS_DEFAULT_NAMESPACE_ID, EventType.DELETED);
        Assertions.assertNotNull(result);
        Assertions.assertFalse(result.isStatus());
    }

    @Test
    public void testBuildDivideUpstreamWithOfflineEvent() {
        // Test case: OFFLINE event - should mark status as false
        DivideUpstream result = CommonUpstreamUtils.buildDivideUpstream("http://", HOST, PORT, SYS_DEFAULT_NAMESPACE_ID, EventType.OFFLINE);
        Assertions.assertNotNull(result);
        Assertions.assertFalse(result.isStatus());
    }

    @Test
    public void testBuildDivideUpstreamWithIgnoredEvent() {
        // Test case: IGNORED event - should mark status as false
        DivideUpstream result = CommonUpstreamUtils.buildDivideUpstream("http://", HOST, PORT, SYS_DEFAULT_NAMESPACE_ID, EventType.IGNORED);
        Assertions.assertNotNull(result);
        Assertions.assertFalse(result.isStatus());
    }

    @Test
    public void testBuildDivideUpstreamWithNullPort() {
        // Test case: null port - should mark status as false
        DivideUpstream result = CommonUpstreamUtils.buildDivideUpstream("http://", HOST, null, SYS_DEFAULT_NAMESPACE_ID, EventType.REGISTER);
        Assertions.assertNotNull(result);
        Assertions.assertFalse(result.isStatus());
    }

    @Test
    public void testBuildDivideUpstreamWithBlankHost() {
        // Test case: blank host - should mark status as false
        DivideUpstream result = CommonUpstreamUtils.buildDivideUpstream("http://", "", PORT, SYS_DEFAULT_NAMESPACE_ID, EventType.REGISTER);
        Assertions.assertNotNull(result);
        Assertions.assertFalse(result.isStatus());
    }

    @Test
    public void testBuildWebSocketUpstreamWithNullPort() {
        // Test case: null port - should mark status as false
        WebSocketUpstream result = CommonUpstreamUtils.buildWebSocketUpstream("ws://", HOST, null, SYS_DEFAULT_NAMESPACE_ID);
        Assertions.assertNotNull(result);
        Assertions.assertFalse(result.isStatus());
        Assertions.assertEquals("localhost", result.getHost());
    }

    @Test
    public void testBuildWebSocketUpstreamWithBlankHost() {
        // Test case: blank host - should mark status as false
        WebSocketUpstream result = CommonUpstreamUtils.buildWebSocketUpstream("ws://", "", PORT, SYS_DEFAULT_NAMESPACE_ID);
        Assertions.assertNotNull(result);
        Assertions.assertFalse(result.isStatus());
    }

    @Test
    public void testBuildDefaultDubboUpstreamWithNullPort() {
        // Test case: null port - should mark status as false
        DubboUpstream result = CommonUpstreamUtils.buildDefaultDubboUpstream(HOST, null);
        Assertions.assertNotNull(result);
        Assertions.assertFalse(result.isStatus());
        Assertions.assertEquals("dubbo://", result.getProtocol());
    }

    @Test
    public void testBuildDefaultDubboUpstreamWithBlankHost() {
        // Test case: blank host - should mark status as false
        DubboUpstream result = CommonUpstreamUtils.buildDefaultDubboUpstream("", PORT);
        Assertions.assertNotNull(result);
        Assertions.assertFalse(result.isStatus());
    }

    @Test
    public void testBuildDefaultGrpcUpstreamWithNullPort() {
        // Test case: null port - should mark status as false
        GrpcUpstream result = CommonUpstreamUtils.buildDefaultGrpcUpstream(HOST, null, SYS_DEFAULT_NAMESPACE_ID);
        Assertions.assertNotNull(result);
        Assertions.assertFalse(result.isStatus());
    }

    @Test
    public void testBuildDefaultGrpcUpstreamWithBlankHost() {
        // Test case: blank host - should mark status as false
        GrpcUpstream result = CommonUpstreamUtils.buildDefaultGrpcUpstream("", PORT, SYS_DEFAULT_NAMESPACE_ID);
        Assertions.assertNotNull(result);
        Assertions.assertFalse(result.isStatus());
    }

    @Test
    public void testBuildDefaultTarsUpstream() {
        // Test case: valid data
        TarsUpstream result = CommonUpstreamUtils.buildDefaultTarsUpstream(HOST, PORT);
        Assertions.assertNotNull(result);
        Assertions.assertEquals(HOST + ":" + PORT, result.getUpstreamUrl());
        Assertions.assertEquals(Long.valueOf(50), Long.valueOf(result.getWeight()));
        Assertions.assertEquals(Long.valueOf(Constants.WARMUP_TIME), Long.valueOf(result.getWarmup()));
        Assertions.assertTrue(result.isStatus());
    }

    @Test
    public void testBuildDefaultTarsUpstreamWithNullPort() {
        // Test case: null port - should mark status as false
        TarsUpstream result = CommonUpstreamUtils.buildDefaultTarsUpstream(HOST, null);
        Assertions.assertNotNull(result);
        Assertions.assertFalse(result.isStatus());
    }

    @Test
    public void testBuildAliveTarsUpstream() {
        // Test case: normal case
        String upstreamUrl = HOST + ":" + PORT;
        TarsUpstream result = CommonUpstreamUtils.buildAliveTarsUpstream(upstreamUrl);
        Assertions.assertNotNull(result);
        Assertions.assertEquals(upstreamUrl, result.getUpstreamUrl());
        Assertions.assertEquals(Long.valueOf(50), Long.valueOf(result.getWeight()));
    }

    @Test
    public void testConvertCommonUpstreamListWithHealthCheck() {
        // Test case: list with health check enabled
        WebSocketUpstream upstream = WebSocketUpstream.builder()
                .protocol("ws://")
                .host("localhost")
                .upstreamUrl("ws://localhost:8080")
                .status(true)
                .timestamp(System.currentTimeMillis())
                .build();
        upstream.setHealthCheckEnabled(true);

        List<WebSocketUpstream> upstreamList = new ArrayList<>();
        upstreamList.add(upstream);

        List<CommonUpstream> result = CommonUpstreamUtils.convertCommonUpstreamList(upstreamList);
        Assertions.assertNotNull(result);
        Assertions.assertEquals(1, result.size());
        Assertions.assertTrue(result.get(0).isHealthCheckEnabled());
    }

    @Test
    public void testBuildDefaultAliveDivideUpstream() {
        // Test case: normal case
        DivideUpstream result = CommonUpstreamUtils.buildDefaultAliveDivideUpstream(HOST);
        Assertions.assertNotNull(result);
        Assertions.assertEquals("localhost", result.getUpstreamHost());
        Assertions.assertEquals("http://", result.getProtocol());
        Assertions.assertEquals(HOST, result.getUpstreamUrl());
        Assertions.assertEquals(Long.valueOf(50), Long.valueOf(result.getWeight()));
    }

    @Test
    public void testBuildUrlWithZeroPort() {
        // Test case: zero port
        String url = CommonUpstreamUtils.buildUrl(HOST, 0);
        Assertions.assertEquals(HOST + ":0", url);
    }

    @Test
    public void testBuildDefaultDivideUpstreamTimestamp() {
        // Test case: verify timestamp is set
        long beforeTime = System.currentTimeMillis();
        DivideUpstream result = CommonUpstreamUtils.buildDefaultDivideUpstream(HOST, PORT, SYS_DEFAULT_NAMESPACE_ID);
        long afterTime = System.currentTimeMillis();

        Assertions.assertNotNull(result);
        Assertions.assertTrue(result.getTimestamp() >= beforeTime);
        Assertions.assertTrue(result.getTimestamp() <= afterTime);
    }
}
