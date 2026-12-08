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

package org.apache.shenyu.protocol.tcp.connection;

import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.loadbalancer.factory.LoadBalancerFactory;
import org.apache.shenyu.protocol.tcp.UpstreamProvider;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;

import java.net.URI;
import java.sql.Timestamp;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mockStatic;

/**
 * Test cases for {@link DefaultConnectionConfigProvider}.
 */
public final class DefaultConnectionConfigProviderTest {

    private static final String SELECTOR = "tcp-selector";

    private static final String CLIENT_IP = "127.0.0.1";

    private static final String UPSTREAM_URL = "127.0.0.1:20000";

    private static final URI EXPECTED_URI = URI.create("tcp://127.0.0.1:20000");

    private static final int DEFAULT_WARMUP = 10;

    private static final int ZERO_WARMUP = 0;

    private static final int CUSTOM_WARMUP = 3000;

    @AfterEach
    public void cleanUpstreams() {
        UpstreamProvider.getSingleton().createUpstreams(SELECTOR, Collections.emptyList());
    }

    @Test
    public void getProxiedServiceShouldBuildUriFromSelectedUpstream() {
        DiscoveryUpstreamData upstream = DiscoveryUpstreamData.builder()
                .protocol("tcp")
                .url("127.0.0.1:20000")
                .status(0)
                .weight(1)
                .props("{\"warmupTime\":0}")
                .dateCreated(new Timestamp(System.currentTimeMillis()))
                .build();
        UpstreamProvider.getSingleton().createUpstreams(SELECTOR, Collections.singletonList(upstream));
        DefaultConnectionConfigProvider provider =
                new DefaultConnectionConfigProvider("random", SELECTOR);

        URI proxiedService = provider.getProxiedService("127.0.0.1");

        assertEquals(URI.create("tcp://127.0.0.1:20000"), proxiedService);
    }

    @Test
    public void getProxiedServiceShouldThrowWhenNoUpstreamExists() {
        UpstreamProvider.getSingleton().createUpstreams(SELECTOR, Collections.emptyList());
        DefaultConnectionConfigProvider provider =
                new DefaultConnectionConfigProvider("random", SELECTOR);

        ShenyuException exception =
                assertThrows(ShenyuException.class, () -> provider.getProxiedService("127.0.0.1"));

        assertTrue(exception.getMessage().contains("don't have any upstream"));
    }

    /**
     * Verify admin-formatted props with nested labels and string gray do not throw NPE.
     */
    @Test
    public void getProxiedServiceShouldHandleAdminFormattedProps() {
        registerUpstream("{\"labels\":{\"release\":\"canary\"},\"warmupTime\":10,\"gray\":\"false\"}");
        DefaultConnectionConfigProvider provider = new DefaultConnectionConfigProvider("random", SELECTOR);

        URI proxiedService = provider.getProxiedService(CLIENT_IP);

        assertEquals(EXPECTED_URI, proxiedService);
    }

    /**
     * Verify missing or invalid warmupTime values fall back without throwing.
     */
    @Test
    public void getProxiedServiceShouldHandleMissingOrInvalidWarmupProps() {
        List<String> propsList = Arrays.asList(
                null,
                "{}",
                "null",
                "{\"healthCheckEnabled\":\"true\"}",
                "{\"warmupTime\":\"abc\"}"
        );
        DefaultConnectionConfigProvider provider = new DefaultConnectionConfigProvider("random", SELECTOR);
        for (String props : propsList) {
            registerUpstream(props);
            assertEquals(EXPECTED_URI, provider.getProxiedService(CLIENT_IP));
        }
    }

    /**
     * Verify parsed warmup values across numeric, string, nested-object, and missing cases.
     */
    @Test
    public void getProxiedServiceShouldParseExpectedWarmupValues() {
        assertParsedWarmup("{\"warmupTime\":\"10\",\"gray\":\"false\"}", DEFAULT_WARMUP);
        assertParsedWarmup("{\"warmupTime\":0,\"gray\":\"false\"}", ZERO_WARMUP);
        assertParsedWarmup("{\"warmupTime\":3000,\"labels\":{\"release\":\"canary\"}}", CUSTOM_WARMUP);
        assertParsedWarmup("{\"gray\":\"false\"}", DEFAULT_WARMUP);
    }

    /**
     * Verify warmup forms the former Integer-map parse accepted keep their value.
     */
    @Test
    public void getProxiedServiceShouldKeepPreviouslyAcceptedWarmupForms() {
        assertParsedWarmup("{\"warmupTime\":\" 3000 \"}", CUSTOM_WARMUP);
        assertParsedWarmup("{\"warmupTime\":3000.0}", CUSTOM_WARMUP);
        assertParsedWarmup("{\"warmupTime\":\"3000\"}", CUSTOM_WARMUP);
        assertParsedWarmup("{\"warmupTime\":3000.0,\"labels\":{\"release\":\"canary\"},\"gray\":\"false\"}", CUSTOM_WARMUP);
    }

    private void assertParsedWarmup(final String props, final int expectedWarmup) {
        registerUpstream(props);
        DefaultConnectionConfigProvider provider = new DefaultConnectionConfigProvider("random", SELECTOR);
        try (MockedStatic<LoadBalancerFactory> factoryMock = mockStatic(LoadBalancerFactory.class)) {
            factoryMock.when(() -> LoadBalancerFactory.selector(anyList(), anyString(), any()))
                    .thenAnswer(invocation -> {
                        List<Upstream> upstreams = invocation.getArgument(0);
                        Upstream selected = upstreams.get(0);
                        assertEquals(expectedWarmup, selected.getWarmup());
                        return selected;
                    });
            assertEquals(EXPECTED_URI, provider.getProxiedService(CLIENT_IP));
        }
    }

    private void registerUpstream(final String props) {
        DiscoveryUpstreamData upstream = DiscoveryUpstreamData.builder()
                .protocol("tcp")
                .url(UPSTREAM_URL)
                .status(0)
                .weight(1)
                .props(props)
                .dateCreated(new Timestamp(System.currentTimeMillis()))
                .build();
        UpstreamProvider.getSingleton().createUpstreams(SELECTOR, Collections.singletonList(upstream));
    }
}
