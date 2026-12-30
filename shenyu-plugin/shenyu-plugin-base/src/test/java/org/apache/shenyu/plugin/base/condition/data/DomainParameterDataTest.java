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

package org.apache.shenyu.plugin.base.condition.data;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpMethod;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;

import java.net.URI;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * Tests domain matching against the host component of the request URI.
 */
class DomainParameterDataTest {

    private final DomainParameterData data = new DomainParameterData();

    @ParameterizedTest
    @CsvSource({
        "http://gateway.test:8080/orders?limit=10,gateway.test",
        "http://[2001:db8::1]:8080/orders,[2001:db8::1]"
    })
    void testReadsTheUriHostWithoutThePort(final String uri, final String host) {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.method(HttpMethod.GET, URI.create(uri))
                .header(HttpHeaders.HOST, "other.test:9090"));

        assertEquals(host, data.builder("domain", exchange));
    }

    @Test
    void testRelativeUriDoesNotUseHostHeaderAsAFallback() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/orders")
                .header(HttpHeaders.HOST, "other.test"));

        assertNull(data.builder("domain", exchange));
    }
}
