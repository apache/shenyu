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

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * Test cases for {@link GatewayResponseCookies}.
 */
public final class GatewayResponseCookiesTest {

    @Test
    void testCopyResponseHeadersIsIdempotentAcrossRetries() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/test").build());
        exchange.getResponse().getHeaders().add(HttpHeaders.SET_COOKIE, "gateway=1");

        HttpHeaders firstAttempt = new HttpHeaders();
        firstAttempt.add(HttpHeaders.SET_COOKIE, "attempt1=a");
        GatewayResponseCookies.copyResponseHeaders(exchange, exchange.getResponse(), firstAttempt);
        assertEquals(List.of("gateway=1", "attempt1=a"),
                exchange.getResponse().getHeaders().get(HttpHeaders.SET_COOKIE));

        HttpHeaders secondAttempt = new HttpHeaders();
        secondAttempt.add(HttpHeaders.SET_COOKIE, "attempt2=b");
        GatewayResponseCookies.copyResponseHeaders(exchange, exchange.getResponse(), secondAttempt);
        assertEquals(List.of("gateway=1", "attempt2=b"),
                exchange.getResponse().getHeaders().get(HttpHeaders.SET_COOKIE));

        HttpHeaders thirdAttemptWithoutCookies = new HttpHeaders();
        thirdAttemptWithoutCookies.set("X-Retry", "3");
        GatewayResponseCookies.copyResponseHeaders(exchange, exchange.getResponse(), thirdAttemptWithoutCookies);
        assertEquals(List.of("gateway=1"),
                exchange.getResponse().getHeaders().get(HttpHeaders.SET_COOKIE));
        assertEquals("3", exchange.getResponse().getHeaders().getFirst("X-Retry"));
    }

    @Test
    void testRetryWithoutGatewayCookieClearsStaleAttemptCookie() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/test").build());

        HttpHeaders firstAttempt = new HttpHeaders();
        firstAttempt.add(HttpHeaders.SET_COOKIE, "attempt1=a");
        GatewayResponseCookies.copyResponseHeaders(exchange, exchange.getResponse(), firstAttempt);
        assertEquals(List.of("attempt1=a"), exchange.getResponse().getHeaders().get(HttpHeaders.SET_COOKIE));

        HttpHeaders secondAttemptWithoutCookies = new HttpHeaders();
        GatewayResponseCookies.copyResponseHeaders(exchange, exchange.getResponse(), secondAttemptWithoutCookies);
        assertNull(exchange.getResponse().getHeaders().get(HttpHeaders.SET_COOKIE));
    }
}
