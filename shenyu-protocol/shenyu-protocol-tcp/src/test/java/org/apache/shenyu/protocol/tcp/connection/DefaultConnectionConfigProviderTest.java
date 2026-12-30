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
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.NullSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.MockedStatic;

import java.net.URI;
import java.sql.Timestamp;
import java.util.Collections;
import java.util.List;
import java.util.Set;
import java.util.stream.Collectors;
import java.util.stream.IntStream;
import java.util.stream.Stream;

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

    private static final int NEGATIVE_WARMUP = -1;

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

    @ParameterizedTest
    @ValueSource(strings = {"random", "roundRobin", "hash"})
    public void getProxiedServiceShouldSkipClosedUpstream(final String algorithm) {
        UpstreamProvider.getSingleton().createUpstreams(SELECTOR, List.of(upstream("127.0.0.1:20001", 1), upstream(UPSTREAM_URL, 0)));
        DefaultConnectionConfigProvider provider = new DefaultConnectionConfigProvider(algorithm, SELECTOR);

        for (int i = 0; i < 20; i++) {
            assertEquals(EXPECTED_URI, provider.getProxiedService("127.0.0." + i));
        }
    }

    @Test
    public void getProxiedServiceShouldThrowWhenEveryUpstreamIsClosed() {
        UpstreamProvider.getSingleton().createUpstreams(SELECTOR, List.of(upstream(UPSTREAM_URL, 1)));
        DefaultConnectionConfigProvider provider = new DefaultConnectionConfigProvider("random", SELECTOR);

        ShenyuException exception = assertThrows(ShenyuException.class, () -> provider.getProxiedService(CLIENT_IP));
        assertTrue(exception.getMessage().contains("don't have any open upstream, closed: 1"));
    }

    @Test
    public void hashShouldShareTheClientsBetweenTheOpenUpstreams() {
        UpstreamProvider.getSingleton().createUpstreams(SELECTOR,
                List.of(upstream("127.0.0.1:20001", 1), upstream(UPSTREAM_URL, 0), upstream("127.0.0.1:20002", 0)));
        DefaultConnectionConfigProvider provider = new DefaultConnectionConfigProvider("hash", SELECTOR);

        Set<URI> chosen = IntStream.range(0, 200).mapToObj(i -> provider.getProxiedService("10.0.0." + i)).collect(Collectors.toSet());

        assertEquals(Set.of(EXPECTED_URI, URI.create("tcp://127.0.0.1:20002")), chosen);
    }

    private static DiscoveryUpstreamData upstream(final String url, final int status) {
        return DiscoveryUpstreamData.builder()
                .protocol("tcp")
                .url(url)
                .status(status)
                .weight(50)
                .props("{}")
                .dateCreated(new Timestamp(System.currentTimeMillis()))
                .build();
    }

    /**
     * Verify null, blank, malformed and non-object props, and a missing or invalid warmupTime, fall back to the default warmup without throwing.
     *
     * @param props the upstream props
     */
    @ParameterizedTest
    @NullSource
    @ValueSource(strings = {
        "",
        "  ",
        "null",
        "not json",
        "[]",
        "3000",
        "{}",
        "{\"gray\":\"false\"}",
        "{\"warmupTime\":null}",
        "{\"warmupTime\":\"abc\"}",
        "{\"warmupTime\":\"\"}",
        "{\"warmupTime\":\"  \"}",
        "{\"warmupTime\":true}",
        // one above Integer.MAX_VALUE
        "{\"warmupTime\":2147483648}"
    })
    public void getProxiedServiceShouldFallBackToDefaultWarmup(final String props) {
        assertParsedWarmup(props, DEFAULT_WARMUP);
    }

    /**
     * Verify warmupTime is read next to non-integer props and in every form the former Integer-map parse accepted.
     *
     * @param props the upstream props
     * @param expectedWarmup the warmup the upstream must be built with
     */
    @ParameterizedTest
    @MethodSource("parsedWarmupProps")
    public void getProxiedServiceShouldParseWarmupTime(final String props, final int expectedWarmup) {
        assertParsedWarmup(props, expectedWarmup);
    }

    private static Stream<Arguments> parsedWarmupProps() {
        // Expected values other than the default show the value was parsed rather than replaced by the fallback.
        return Stream.of(
                // the dashboard format: nested labels and a string gray
                Arguments.of("{\"labels\":{\"release\":\"canary\"},\"warmupTime\":3000,\"gray\":\"false\"}", CUSTOM_WARMUP),
                Arguments.of("{\"warmupTime\":\"3000\",\"gray\":\"false\"}", CUSTOM_WARMUP),
                Arguments.of("{\"warmupTime\":0,\"gray\":\"false\"}", ZERO_WARMUP),
                Arguments.of("{\"warmupTime\":\" 3000 \"}", CUSTOM_WARMUP),
                Arguments.of("{\"warmupTime\":3000.0,\"labels\":{\"release\":\"canary\"},\"gray\":\"false\"}", CUSTOM_WARMUP),
                // a fraction is truncated, not rounded
                Arguments.of("{\"warmupTime\":3000.9}", CUSTOM_WARMUP),
                Arguments.of("{\"warmupTime\":3e3}", CUSTOM_WARMUP),
                Arguments.of("{\"warmupTime\":-1}", NEGATIVE_WARMUP));
    }

    private void assertParsedWarmup(final String props, final int expectedWarmup) {
        registerUpstream(props);
        DefaultConnectionConfigProvider provider = new DefaultConnectionConfigProvider("random", SELECTOR);
        try (MockedStatic<LoadBalancerFactory> factoryMock = mockStatic(LoadBalancerFactory.class)) {
            factoryMock.when(() -> LoadBalancerFactory.selector(anyList(), anyString(), any()))
                    .thenAnswer(invocation -> {
                        List<Upstream> upstreams = invocation.getArgument(0);
                        Upstream selected = upstreams.get(0);
                        assertEquals(expectedWarmup, selected.getWarmup(), () -> "warmup parsed from props " + props);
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
