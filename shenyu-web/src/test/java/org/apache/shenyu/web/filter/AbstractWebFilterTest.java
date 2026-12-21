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

package org.apache.shenyu.web.filter;

import org.junit.jupiter.api.Test;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import org.springframework.web.server.WebFilterChain;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Unit tests for {@link AbstractWebFilter}.
 */
public final class AbstractWebFilterTest {

    @Test
    public void testFilterInvokesDoFilterAndSkipsChainWhenMatcherMatches() {
        final AtomicInteger filterCalls = new AtomicInteger();
        final AbstractWebFilter filter = new AbstractWebFilter() {
            @Override
            protected Mono<Boolean> doMatcher(final ServerWebExchange exchange, final WebFilterChain chain) {
                return Mono.just(true);
            }

            @Override
            protected Mono<Void> doFilter(final ServerWebExchange exchange) {
                return Mono.fromRunnable(filterCalls::incrementAndGet);
            }
        };
        ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/blocked").build());
        WebFilterChain chain = mock(WebFilterChain.class);

        StepVerifier.create(filter.filter(exchange, chain)).verifyComplete();

        assertEquals(1, filterCalls.get());
        verifyNoInteractions(chain);
    }

    @Test
    public void testFilterDelegatesToChainWithoutCallingDoFilterWhenMatcherRejects() {
        final AtomicInteger filterCalls = new AtomicInteger();
        final AbstractWebFilter filter = new AbstractWebFilter() {
            @Override
            protected Mono<Boolean> doMatcher(final ServerWebExchange exchange, final WebFilterChain chain) {
                return Mono.just(false);
            }

            @Override
            protected Mono<Void> doFilter(final ServerWebExchange exchange) {
                return Mono.fromRunnable(filterCalls::incrementAndGet);
            }
        };
        ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/pass").build());
        WebFilterChain chain = mock(WebFilterChain.class);
        when(chain.filter(exchange)).thenReturn(Mono.error(new IllegalStateException("downstream-signal")));

        StepVerifier.create(filter.filter(exchange, chain))
                .expectErrorMessage("downstream-signal")
                .verify();

        assertEquals(0, filterCalls.get());
        verify(chain, times(1)).filter(exchange);
    }
}
