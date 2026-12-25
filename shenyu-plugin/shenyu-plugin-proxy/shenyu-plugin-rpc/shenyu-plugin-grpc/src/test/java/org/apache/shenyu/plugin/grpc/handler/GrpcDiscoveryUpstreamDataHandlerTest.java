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

package org.apache.shenyu.plugin.grpc.handler;

import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.dto.convert.selector.GrpcUpstream;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamKey;
import org.apache.shenyu.plugin.grpc.cache.ApplicationConfigCache;
import org.apache.shenyu.plugin.grpc.cache.GrpcClientCache;
import org.apache.shenyu.plugin.grpc.client.GrpcClientBuilder;
import org.apache.shenyu.plugin.grpc.client.ShenyuGrpcClient;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;

import java.sql.Timestamp;
import java.util.Collections;
import java.util.List;
import java.util.UUID;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;

public final class GrpcDiscoveryUpstreamDataHandlerTest {

    private String selectorId;

    @BeforeEach
    public void setUp() {
        selectorId = UUID.randomUUID().toString();
    }

    @AfterEach
    public void tearDown() {
        ApplicationConfigCache.getInstance().invalidate(selectorId);
    }

    @Test
    public void testHandlerDiscoveryUpstreamData() {
        Timestamp created = Timestamp.valueOf("2025-01-02 03:04:05");
        DiscoveryUpstreamData discoveryUpstreamData = DiscoveryUpstreamData.builder()
                .dateCreated(created)
                .protocol("grpc://")
                .url("127.0.0.1:9090")
                .weight(100)
                .status(0)
                .props("{\"healthCheckEnabled\":\"false\"}")
                .build();
        DiscoverySyncData discoverySyncData = new DiscoverySyncData();
        discoverySyncData.setSelectorId(selectorId);
        discoverySyncData.setUpstreamDataList(Collections.singletonList(discoveryUpstreamData));

        new GrpcDiscoveryUpstreamDataHandler().handlerDiscoveryUpstreamData(discoverySyncData);

        List<GrpcUpstream> upstreamList = ApplicationConfigCache.getInstance().getGrpcUpstreamListCache(selectorId);
        assertEquals(1, upstreamList.size());
        assertEquals("grpc://", upstreamList.get(0).getProtocol());
        assertEquals(created.getTime(), upstreamList.get(0).getTimestamp());
        assertFalse(upstreamList.get(0).isHealthCheckEnabled());
        assertNotNull(GrpcClientCache.getGrpcClient(selectorId));
    }

    @Test
    public void testCachedClientReceivesAddedUpstreamAfterRefresh() {
        ApplicationConfigCache cache = ApplicationConfigCache.getInstance();
        ShenyuGrpcClient client = mock(ShenyuGrpcClient.class);
        ShenyuGrpcClient duplicate = mock(ShenyuGrpcClient.class);
        AtomicReference<List<String>> received = new AtomicReference<>();
        try (MockedStatic<GrpcClientBuilder> builder = mockStatic(GrpcClientBuilder.class)) {
            builder.when(() -> GrpcClientBuilder.buildClient(selectorId)).thenAnswer(invocation -> {
                cache.watch(selectorId, ignored -> received.set(cache.getGrpcUpstreamListCache(selectorId)
                        .stream().map(GrpcUpstream::getUpstreamUrl).toList()));
                return client;
            }).thenAnswer(invocation -> {
                cache.watch(selectorId, ignored -> { });
                return duplicate;
            });

            DiscoveryUpstreamData first = DiscoveryUpstreamData.builder().url("127.0.0.1:50051").build();
            DiscoverySyncData update = new DiscoverySyncData();
            update.setSelectorId(selectorId);
            update.setUpstreamDataList(List.of(first));
            GrpcDiscoveryUpstreamDataHandler handler = new GrpcDiscoveryUpstreamDataHandler();
            handler.handlerDiscoveryUpstreamData(update);
            handler.handlerDiscoveryUpstreamData(update);
            DiscoveryUpstreamData second = DiscoveryUpstreamData.builder().url("127.0.0.1:50052").build();
            update.setUpstreamDataList(List.of(first, second));
            handler.handlerDiscoveryUpstreamData(update);

            assertSame(client, GrpcClientCache.getGrpcClient(selectorId));
            assertEquals(List.of("127.0.0.1:50051", "127.0.0.1:50052"), received.get());
        }
    }

    @Test
    public void testRemoveDiscoveryUpstreamData() {
        GrpcClientCache.initGrpcClient(selectorId);
        assertNotNull(GrpcClientCache.getGrpcClient(selectorId));
        new GrpcDiscoveryUpstreamDataHandler().removeDiscoveryUpstreamData(new DiscoveryUpstreamKey("grpc", selectorId, null));

        assertNull(GrpcClientCache.getGrpcClient(selectorId));
    }

    @Test
    public void testEmptyDiscoveryDoesNotImmediatelyRecreateClient() {
        GrpcClientCache.initGrpcClient(selectorId);
        assertNotNull(GrpcClientCache.getGrpcClient(selectorId));
        DiscoverySyncData discovery = new DiscoverySyncData();
        discovery.setSelectorId(selectorId);
        discovery.setUpstreamDataList(Collections.emptyList());

        new GrpcDiscoveryUpstreamDataHandler().handlerDiscoveryUpstreamData(discovery);

        assertNull(GrpcClientCache.getGrpcClient(selectorId));
    }
}
