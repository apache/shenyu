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

package org.apache.shenyu.plugin.base.utils;

import org.junit.jupiter.api.Test;
import org.springframework.http.HttpHeaders;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;

import java.util.Objects;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;

/**
 * Test cases for {@link GatewayCorsHeaders}.
 */
public final class GatewayCorsHeadersTest {

    private static final String ORIGIN = "https://frontend.example";

    private final MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/test").build());

    @Test
    void testAnyOriginIsReplacedByTheOriginOfTheGateway() {
        gateway("true");
        HttpHeaders upstream = upstream("*", null);

        GatewayCorsHeaders.replaceAnyOrigin(exchange, exchange.getResponse(), upstream);

        assertCors(upstream, ORIGIN, "true");
    }

    @Test
    void testCredentialsOfTheUpstreamAreNotCombinedWithTheOriginOfTheGateway() {
        gateway("false");
        HttpHeaders upstream = upstream("*", "true");

        GatewayCorsHeaders.replaceAnyOrigin(exchange, exchange.getResponse(), upstream);

        assertCors(upstream, ORIGIN, "false");
    }

    @Test
    void testCredentialsOfTheUpstreamAreRemovedWhenTheGatewayHasNone() {
        exchange.getResponse().getHeaders().setAccessControlAllowOrigin(ORIGIN);
        HttpHeaders upstream = upstream("*", "true");

        GatewayCorsHeaders.replaceAnyOrigin(exchange, exchange.getResponse(), upstream);

        assertEquals(ORIGIN, upstream.getAccessControlAllowOrigin());
        assertFalse(upstream.containsKey(HttpHeaders.ACCESS_CONTROL_ALLOW_CREDENTIALS));
    }

    @Test
    void testAnOriginThatTheUpstreamNamesIsKept() {
        gateway("true");
        HttpHeaders upstream = upstream("https://other.example", "false");

        GatewayCorsHeaders.replaceAnyOrigin(exchange, exchange.getResponse(), upstream);

        assertCors(upstream, "https://other.example", "false");
    }

    @Test
    void testAnyOriginIsKeptWithoutAnOriginOfTheGateway() {
        HttpHeaders upstream = upstream("*", null);

        GatewayCorsHeaders.replaceAnyOrigin(exchange, exchange.getResponse(), upstream);

        assertEquals("*", upstream.getAccessControlAllowOrigin());
    }

    @Test
    void testARetryDoesNotTakeTheOriginOfThePreviousUpstreamForTheOneOfTheGateway() {
        GatewayCorsHeaders.replaceAnyOrigin(exchange, exchange.getResponse(), upstream("https://previous.example", "true"));
        exchange.getResponse().getHeaders().putAll(upstream("https://previous.example", "true"));
        HttpHeaders second = upstream("*", null);

        GatewayCorsHeaders.replaceAnyOrigin(exchange, exchange.getResponse(), second);

        assertEquals("*", second.getAccessControlAllowOrigin());
    }

    @Test
    void testARetryRestoresTheOriginOfTheGateway() {
        gateway("true");
        GatewayCorsHeaders.replaceAnyOrigin(exchange, exchange.getResponse(), upstream("https://previous.example", "false"));
        exchange.getResponse().getHeaders().putAll(upstream("https://previous.example", "false"));
        HttpHeaders second = upstream("*", null);

        GatewayCorsHeaders.replaceAnyOrigin(exchange, exchange.getResponse(), second);

        assertCors(second, ORIGIN, "true");
    }

    private void gateway(final String credentials) {
        exchange.getResponse().getHeaders().setAccessControlAllowOrigin(ORIGIN);
        exchange.getResponse().getHeaders().set(HttpHeaders.ACCESS_CONTROL_ALLOW_CREDENTIALS, credentials);
    }

    private HttpHeaders upstream(final String origin, final String credentials) {
        HttpHeaders headers = new HttpHeaders();
        headers.setAccessControlAllowOrigin(origin);
        if (Objects.nonNull(credentials)) {
            headers.set(HttpHeaders.ACCESS_CONTROL_ALLOW_CREDENTIALS, credentials);
        }
        return headers;
    }

    private void assertCors(final HttpHeaders headers, final String origin, final String credentials) {
        assertEquals(origin, headers.getAccessControlAllowOrigin());
        assertEquals(credentials, headers.getFirst(HttpHeaders.ACCESS_CONTROL_ALLOW_CREDENTIALS));
    }
}
