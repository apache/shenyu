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

package org.apache.shenyu.plugin.api.utils;

import org.junit.jupiter.api.Test;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import reactor.test.StepVerifier;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.fail;

/**
 * Tests HTTPRoute response header handoff and restoration on timeout.
 */
class HttpRouteResponseHeadersTest {

    @Test
    void testAppliesUpstreamMetadataWithoutRouteState() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/route"));

        HttpRouteResponseHeaders.apply(exchange, () -> {
            exchange.getResponse().setStatusCode(HttpStatus.CREATED);
            exchange.getResponse().getHeaders().set(HttpHeaders.LOCATION, "/resource/1");
        });

        assertEquals(HttpStatus.CREATED, exchange.getResponse().getStatusCode());
        assertEquals("/resource/1", exchange.getResponse().getHeaders().getFirst(HttpHeaders.LOCATION));
    }

    @Test
    void testTimeoutRestoresOriginalMultiValueHeadersAcrossAttempts() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/route"));
        final HttpRouteResponseHeaders state = attachState(exchange);
        HttpHeaders headers = exchange.getResponse().getHeaders();
        headers.addAll(HttpHeaders.VARY, List.of("Origin", "Accept"));
        headers.set(HttpHeaders.CACHE_CONTROL, "no-store");
        HttpRouteResponseHeaders.apply(exchange, () -> {
            headers.remove(HttpHeaders.CACHE_CONTROL);
            headers.set(HttpHeaders.VARY, "User-Agent");
        });
        HttpRouteResponseHeaders.apply(exchange, () -> headers.set(HttpHeaders.SET_COOKIE, "upstream=1"));
        assertEquals("upstream=1", headers.getFirst(HttpHeaders.SET_COOKIE));

        state.restore(exchange);

        assertEquals(List.of("Origin", "Accept"), headers.get(HttpHeaders.VARY));
        assertEquals("no-store", headers.getFirst(HttpHeaders.CACHE_CONTROL));
        assertFalse(headers.containsKey(HttpHeaders.SET_COOKIE));
    }

    @Test
    void testTimeoutBeforeFirstAttemptKeepsGatewayHeadersAndBlocksCallback() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/route"));
        final HttpRouteResponseHeaders state = attachState(exchange);
        HttpHeaders headers = exchange.getResponse().getHeaders();
        headers.set(HttpHeaders.CACHE_CONTROL, "no-store");

        state.restore(exchange);
        HttpRouteResponseHeaders.apply(exchange, () -> fail("The upstream update must be ignored after timeout"));

        assertEquals("no-store", headers.getFirst(HttpHeaders.CACHE_CONTROL));
    }

    @Test
    void testTimeoutDoesNotMutateCommittedHeaders() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/route"));
        final HttpRouteResponseHeaders state = attachState(exchange);
        exchange.getResponse().getHeaders().set(HttpHeaders.VARY, "Origin");
        HttpRouteResponseHeaders.apply(exchange, () -> exchange.getResponse().getHeaders().set(HttpHeaders.VARY, "Accept"));
        StepVerifier.create(exchange.getResponse().setComplete()).verifyComplete();
        assertTrue(exchange.getResponse().isCommitted());

        state.restore(exchange);
        HttpRouteResponseHeaders.apply(exchange, () -> fail("The late update must be ignored after timeout"));

        assertEquals("Accept", exchange.getResponse().getHeaders().getFirst(HttpHeaders.VARY));
    }

    @Test
    void testAdmissionOwnedFlagDistinguishesAdmissionGuards() {
        MockServerWebExchange routeExchange = MockServerWebExchange.from(MockServerHttpRequest.get("/route"));
        assertFalse(HttpRouteResponseHeaders.isAdmissionOwned(routeExchange));
        routeExchange.getAttributes().put(HttpRouteResponseHeaders.ATTRIBUTE, new HttpRouteResponseHeaders());
        assertFalse(HttpRouteResponseHeaders.isAdmissionOwned(routeExchange));

        MockServerWebExchange admissionExchange = MockServerWebExchange.from(MockServerHttpRequest.get("/admission"));
        HttpRouteResponseHeaders admissionGuard = HttpRouteResponseHeaders.forAdmission();
        admissionExchange.getAttributes().put(HttpRouteResponseHeaders.ATTRIBUTE, admissionGuard);
        assertTrue(HttpRouteResponseHeaders.isAdmissionOwned(admissionExchange));
        admissionGuard.restore(admissionExchange);
        HttpRouteResponseHeaders.apply(admissionExchange, () -> fail("Admission-owned timeout must block late updates"));
    }

    @Test
    void testRestoreIsOneShotAndRetainedGuardBlocksAfterAttributeRemoval() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/drain"));
        final HttpRouteResponseHeaders guard = HttpRouteResponseHeaders.forAdmission();
        exchange.getAttributes().put(HttpRouteResponseHeaders.ATTRIBUTE, guard);
        HttpHeaders headers = exchange.getResponse().getHeaders();
        headers.set(HttpHeaders.ACCESS_CONTROL_ALLOW_ORIGIN, "https://cors.example");
        HttpRouteResponseHeaders.apply(exchange, () -> headers.set("X-Upstream", "value"));

        guard.restore(exchange);
        assertNullOrAbsent(headers, "X-Upstream");
        headers.set(HttpHeaders.CONNECTION, "close");
        headers.set(HttpHeaders.CONTENT_TYPE, "application/json");

        // A second restore (e.g. from an overlapping budget or route timeout) must not overwrite drain headers.
        guard.restore(exchange);
        assertEquals("close", headers.getFirst(HttpHeaders.CONNECTION));
        assertEquals("application/json", headers.getFirst(HttpHeaders.CONTENT_TYPE));
        assertEquals("https://cors.example", headers.getFirst(HttpHeaders.ACCESS_CONTROL_ALLOW_ORIGIN));

        // Even after exchange cleanup removes the attribute, a retained guard still blocks late callbacks.
        exchange.getAttributes().remove(HttpRouteResponseHeaders.ATTRIBUTE, guard);
        assertFalse(HttpRouteResponseHeaders.apply(exchange, guard,
                () -> fail("Late callback with retained guard must be blocked after timeout")));
    }

    private static void assertNullOrAbsent(final HttpHeaders headers, final String name) {
        assertFalse(headers.containsKey(name));
    }

    private static HttpRouteResponseHeaders attachState(final MockServerWebExchange exchange) {
        HttpRouteResponseHeaders state = new HttpRouteResponseHeaders();
        exchange.getAttributes().put(HttpRouteResponseHeaders.ATTRIBUTE, state);
        return state;
    }
}
