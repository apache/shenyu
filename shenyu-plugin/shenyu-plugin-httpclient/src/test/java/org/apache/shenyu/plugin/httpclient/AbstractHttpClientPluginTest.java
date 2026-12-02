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

package org.apache.shenyu.plugin.httpclient;

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.enums.RetryEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.result.ShenyuResultEnum;
import org.apache.shenyu.plugin.api.result.ShenyuResultWrap;
import org.apache.shenyu.plugin.api.utils.HttpToolDispatchGuard;
import org.apache.shenyu.plugin.base.circuitbreaker.UpstreamCircuitBreaker;
import org.apache.shenyu.plugin.base.utils.UpstreamRoutingContext;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.MockedStatic;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferLimitException;
import org.springframework.http.HttpStatus;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ResponseStatusException;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.net.ConnectException;
import java.net.URI;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Function;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * The test case for {@link AbstractHttpClientPlugin}.
 */
public final class AbstractHttpClientPluginTest {

    private ShenyuPluginChain chain;

    @BeforeEach
    public void setUp() {
        chain = mock(ShenyuPluginChain.class);
        when(chain.execute(any())).thenReturn(Mono.empty());
    }

    @ParameterizedTest
    @ValueSource(ints = {0, -1})
    public void testZeroRetrySuccess(final int retryTimes) {
        AtomicInteger attempts = new AtomicInteger();
        TestHttpClientPlugin plugin = new TestHttpClientPlugin(exchange -> {
            attempts.incrementAndGet();
            return Mono.just("success");
        });
        ServerWebExchange exchange = createExchange(retryTimes, null, null);
        StepVerifier.create(plugin.execute(exchange, chain))
                .verifyComplete();
        assertEquals(1, attempts.get());
    }

    @Test
    public void testRetryRejectsAChangedSelectorBeforeLookingUpOrDispatchingCandidates() {
        ServerWebExchange exchange = createExchange(1, RetryEnum.CURRENT.getName(), null);
        String selector = "orders";
        Upstream upstream = Upstream.builder().protocol("http://").url("localhost:8080").build();
        AtomicInteger lookups = new AtomicInteger();
        exchange.getAttributes().put(Constants.DIVIDE_SELECTOR_ID, selector);
        exchange.getAttributes().put(UpstreamRoutingContext.ATTRIBUTE, new UpstreamRoutingContext(selector, Map.of(), labels -> {
            lookups.incrementAndGet();
            return List.of(upstream);
        }));
        AtomicInteger attempts = new AtomicInteger();
        TestHttpClientPlugin plugin = new TestHttpClientPlugin(request -> {
            attempts.incrementAndGet();
            request.getAttributes().put(Constants.DIVIDE_SELECTOR_ID, "inventory");
            return Mono.error(new TimeoutException("first attempt"));
        });

        StepVerifier.withVirtualTime(() -> plugin.execute(exchange, chain))
                .thenAwait(Duration.ofSeconds(5))
                .expectErrorSatisfies(error -> assertEquals(HttpStatus.SERVICE_UNAVAILABLE, assertInstanceOf(ResponseStatusException.class, error).getStatusCode()))
                .verify();
        assertEquals(1, lookups.get());
        assertEquals(1, attempts.get());
    }

    @Test
    public void testZeroRetryDefaultTimeoutMappedTo504() {
        AtomicInteger attempts = new AtomicInteger();
        TestHttpClientPlugin plugin = new TestHttpClientPlugin(exchange -> {
            attempts.incrementAndGet();
            return Mono.error(new TimeoutException("timeout"));
        });
        ServerWebExchange exchange = createExchange(0, null, null);
        StepVerifier.create(plugin.execute(exchange, chain))
                .expectErrorSatisfies(th -> {
                    ResponseStatusException statusException = assertInstanceOf(ResponseStatusException.class, th);
                    assertEquals(HttpStatus.GATEWAY_TIMEOUT, statusException.getStatusCode());
                })
                .verify();
        assertEquals(1, attempts.get());
    }

    @Test
    public void testZeroRetryDataBufferLimitExceptionMappedTo413() {
        AtomicInteger attempts = new AtomicInteger();
        TestHttpClientPlugin plugin = new TestHttpClientPlugin(exchange -> {
            attempts.incrementAndGet();
            return Mono.error(new DataBufferLimitException("too large"));
        });
        ServerWebExchange exchange = createExchange(0, null, null);
        StepVerifier.create(plugin.execute(exchange, chain))
                .expectErrorSatisfies(th -> {
                    ResponseStatusException statusException = assertInstanceOf(ResponseStatusException.class, th);
                    assertEquals(HttpStatus.PAYLOAD_TOO_LARGE, statusException.getStatusCode());
                })
                .verify();
        assertEquals(1, attempts.get());
    }

    @Test
    public void testZeroRetryShenyuExceptionMappedTo503() {
        AtomicInteger attempts = new AtomicInteger();
        TestHttpClientPlugin plugin = new TestHttpClientPlugin(exchange -> {
            attempts.incrementAndGet();
            return Mono.error(new ShenyuException("upstream unavailable"));
        });
        ServerWebExchange exchange = createExchange(0, null, null);
        StepVerifier.create(plugin.execute(exchange, chain))
                .expectErrorSatisfies(th -> {
                    ResponseStatusException statusException = assertInstanceOf(ResponseStatusException.class, th);
                    assertEquals(HttpStatus.SERVICE_UNAVAILABLE, statusException.getStatusCode());
                })
                .verify();
        assertEquals(1, attempts.get());
    }

    @Test
    public void testZeroRetryOtherExceptionPropagates() {
        AtomicInteger attempts = new AtomicInteger();
        ConnectException failure = new ConnectException("connection refused");
        TestHttpClientPlugin plugin = new TestHttpClientPlugin(exchange -> {
            attempts.incrementAndGet();
            return Mono.error(failure);
        });
        ServerWebExchange exchange = createExchange(0, null, null);
        StepVerifier.create(plugin.execute(exchange, chain))
                .expectErrorMatches(th -> th == failure)
                .verify();
        assertEquals(1, attempts.get());
    }

    @Test
    public void testZeroRetryFailoverStrategyTimeoutMappedTo504() {
        AtomicInteger attempts = new AtomicInteger();
        TestHttpClientPlugin plugin = new TestHttpClientPlugin(exchange -> {
            attempts.incrementAndGet();
            return Mono.error(new TimeoutException("timeout"));
        });
        ServerWebExchange exchange = createExchange(0, RetryEnum.FAILOVER.getName(), null);
        StepVerifier.create(plugin.execute(exchange, chain))
                .expectErrorSatisfies(th -> {
                    ResponseStatusException statusException = assertInstanceOf(ResponseStatusException.class, th);
                    assertEquals(HttpStatus.GATEWAY_TIMEOUT, statusException.getStatusCode());
                })
                .verify();
        assertEquals(1, attempts.get());
    }

    @ParameterizedTest
    @ValueSource(strings = {"fixed", "exponential"})
    public void testZeroRetryNonDefaultSpecTimeoutMappedTo504(final String spec) {
        AtomicInteger attempts = new AtomicInteger();
        TestHttpClientPlugin plugin = new TestHttpClientPlugin(exchange -> {
            attempts.incrementAndGet();
            return Mono.error(new TimeoutException("timeout"));
        });
        ServerWebExchange exchange = createExchange(0, null, spec);
        StepVerifier.create(plugin.execute(exchange, chain))
                .expectErrorSatisfies(th -> {
                    ResponseStatusException statusException = assertInstanceOf(ResponseStatusException.class, th);
                    assertEquals(HttpStatus.GATEWAY_TIMEOUT, statusException.getStatusCode());
                })
                .verify();
        assertEquals(1, attempts.get());
    }

    @Test
    public void testPositiveRetryExecutesStrategy() {
        AtomicInteger attempts = new AtomicInteger();
        TestHttpClientPlugin plugin = new TestHttpClientPlugin(exchange -> {
            if (attempts.incrementAndGet() == 1) {
                return Mono.error(new TimeoutException("transient timeout"));
            }
            return Mono.just("success");
        });
        ServerWebExchange exchange = createExchange(2, null, null);
        StepVerifier.create(plugin.execute(exchange, chain))
                .verifyComplete();
        assertEquals(2, attempts.get());
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    public void delegatedTransportNeverRetriesAfterLosingReactorContext(final boolean enableIdleTimeout) {
        AtomicInteger attempts = new AtomicInteger();
        TestHttpClientPlugin plugin = new TestHttpClientPlugin(exchange -> {
            attempts.incrementAndGet();
            return Mono.error(new IllegalStateException("Bearer private-signed-token"));
        });
        ServerWebExchange exchange = createExchange(2, null, null);
        if (enableIdleTimeout) {
            exchange.getAttributes().put(Constants.STREAM_IDLE_TIMEOUT, 5000L);
        }
        HttpToolDispatchGuard guard = mock(HttpToolDispatchGuard.class);
        exchange.getAttributes().put(HttpToolDispatchGuard.ATTRIBUTE, guard);
        StepVerifier.create(plugin.execute(exchange, chain)).expectError(IllegalStateException.class).verify();
        verify(guard).verify(exchange, exchange.getRequiredAttribute(Constants.HTTP_URI));
        assertEquals(1, attempts.get());
    }

    @Test
    public void profileAttemptRechecksTheGatewayBreakerBeforeDispatch() {
        ServerWebExchange exchange = createExchange(0, null, null);
        String selector = "profile-orders";
        Upstream upstream = Upstream.builder().protocol("http://").url("localhost:8080").build();
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(1, 10000L);
        exchange.getAttributes().put(UpstreamCircuitBreaker.ATTRIBUTE, breaker);
        exchange.getAttributes().put(Constants.DIVIDE_SELECTOR_ID, selector);
        exchange.getAttributes().put(UpstreamRoutingContext.ATTRIBUTE, new UpstreamRoutingContext(selector, Map.of(), labels -> List.of(upstream)));
        TestHttpClientPlugin plugin = new TestHttpClientPlugin(request -> Mono.error(new AssertionError("Unexpected dispatch")));
        Mono<Void> attempt = plugin.execute(exchange, chain);
        breaker.recordFailure(UpstreamCircuitBreaker.buildKey(selector, upstream));
        StepVerifier.create(attempt)
                .expectErrorSatisfies(error -> assertEquals(HttpStatus.SERVICE_UNAVAILABLE, assertInstanceOf(ResponseStatusException.class, error).getStatusCode()))
                .verify();
        verifyNoInteractions(chain);
    }

    @Test
    public void delegatedRequestCannotDispatchToARemovedProfileMember() {
        ServerWebExchange exchange = createExchange(2, null, null);
        HttpToolDispatchGuard guard = mock(HttpToolDispatchGuard.class);
        exchange.getAttributes().put(HttpToolDispatchGuard.ATTRIBUTE, guard);
        exchange.getAttributes().put(Constants.DIVIDE_SELECTOR_ID, "orders");
        exchange.getAttributes().put(UpstreamRoutingContext.ATTRIBUTE, new UpstreamRoutingContext("orders", Map.of(), labels -> List.of()));
        TestHttpClientPlugin plugin = new TestHttpClientPlugin(request -> Mono.error(new AssertionError("Unexpected dispatch")));
        StepVerifier.create(plugin.execute(exchange, chain))
                .expectErrorSatisfies(error -> assertEquals(HttpStatus.SERVICE_UNAVAILABLE, assertInstanceOf(ResponseStatusException.class, error).getStatusCode()))
                .verify();
        verify(guard).verify(exchange, exchange.getRequiredAttribute(Constants.HTTP_URI));
        verifyNoInteractions(chain);
    }

    @Test
    public void delegatedRequestWithoutUpstreamReportsMissingUrlBeforeDispatch() {
        TestHttpClientPlugin plugin = new TestHttpClientPlugin(exchange -> Mono.error(new AssertionError("Unexpected dispatch")));
        ServerWebExchange exchange = createExchange(0, null, null);
        HttpToolDispatchGuard guard = mock(HttpToolDispatchGuard.class);
        exchange.getAttributes().remove(Constants.HTTP_URI);
        exchange.getAttributes().put(HttpToolDispatchGuard.ATTRIBUTE, guard);
        try (MockedStatic<ShenyuResultWrap> result = mockStatic(ShenyuResultWrap.class)) {
            StepVerifier.create(plugin.execute(exchange, chain)).verifyComplete();
            result.verify(() -> ShenyuResultWrap.error(exchange, ShenyuResultEnum.CANNOT_FIND_URL));
        }
        verifyNoInteractions(guard, chain);
    }

    private ServerWebExchange createExchange(final int retryTimes, final String retryStrategy, final String retrySpec) {
        ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/test").build());
        exchange.getAttributes().put(Constants.CONTEXT, mock(ShenyuContext.class));
        exchange.getAttributes().put(Constants.HTTP_URI, URI.create("http://localhost:8080/test"));
        exchange.getAttributes().put(Constants.HTTP_RETRY, retryTimes);
        exchange.getAttributes().put(Constants.HTTP_TIME_OUT, 3000L);
        if (Objects.nonNull(retryStrategy)) {
            exchange.getAttributes().put(Constants.RETRY_STRATEGY, retryStrategy);
        }
        if (Objects.nonNull(retrySpec)) {
            exchange.getAttributes().put(Constants.HTTP_RETRY_BACK_OFF_SPEC, retrySpec);
        }
        return exchange;
    }

    @Test
    public void extractStatusCodeIsOptionalForExternalSubclasses() {
        AbstractHttpClientPlugin<String> plugin = new AbstractHttpClientPlugin<String>(Constants.BYTES_PER_MB) {
            @Override
            protected Mono<String> doRequest(final ServerWebExchange exchange, final String httpMethod,
                                             final URI uri, final Flux<DataBuffer> body) {
                return Mono.empty();
            }

            @Override
            public int getOrder() {
                return 0;
            }
        };
        assertNull(plugin.extractStatusCode("response"),
                "a subclass outside this repository must not have to implement the status hook");
    }

    private static final class TestHttpClientPlugin extends AbstractHttpClientPlugin<String> {

        private final Function<ServerWebExchange, Mono<String>> responseFunction;

        TestHttpClientPlugin(final Function<ServerWebExchange, Mono<String>> responseFunction) {
            super(Constants.BYTES_PER_MB);
            this.responseFunction = responseFunction;
        }

        @Override
        protected Integer extractStatusCode(final String response) {
            return 200;
        }

        protected Mono<String> doRequest(final ServerWebExchange exchange, final String httpMethod, final URI uri, final Flux<DataBuffer> body) {
            return Mono.defer(() -> responseFunction.apply(exchange));
        }

        @Override
        public int getOrder() {
            return 0;
        }
    }
}
