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
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.httpclient.exception.ShenyuUpstreamStatusException;
import org.apache.shenyu.plugin.base.circuitbreaker.ShenyuLocalRejectException;
import org.apache.shenyu.plugin.base.circuitbreaker.UpstreamCircuitBreaker;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.Disposable;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.test.StepVerifier;

import java.net.URI;
import java.util.Arrays;
import java.util.HashMap;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Verifies that each HTTP attempt records its own circuit-breaker outcome (#8156):
 * the initial attempt's failure is recorded immediately against the initial upstream,
 * and a successful failover can never credit the failed upstream's breaker.
 */
class InitialAttemptBreakerAttributionTest {

    private static final String SELECTOR_ID = "selector-8156";

    private final Map<String, Mono<String>> stubsByHost = new HashMap<>();

    private final AtomicInteger initialCalls = new AtomicInteger();

    private final AtomicInteger standbyCalls = new AtomicInteger();

    private ServerWebExchange exchange;

    private ShenyuPluginChain chain;

    private Upstream initial;

    private Upstream standby;

    private Upstream secondStandby;

    private String initialKey;

    private String standbyKey;

    private String secondStandbyKey;

    private TestHttpClientPlugin plugin;

    @BeforeEach
    void setUp() {
        plugin = new TestHttpClientPlugin();
        chain = mock(ShenyuPluginChain.class);
        exchange = MockServerWebExchange.from(MockServerHttpRequest.get("http://localhost/test").build());
        exchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
        exchange.getAttributes().put(Constants.HTTP_URI, URI.create("http://a:8080/test"));
        exchange.getAttributes().put(Constants.DIVIDE_SELECTOR_ID, SELECTOR_ID);
        exchange.getAttributes().put(Constants.RETRY_STRATEGY, org.apache.shenyu.common.enums.RetryEnum.FAILOVER.getName());
        exchange.getAttributes().put(Constants.HTTP_RETRY, 1);
        exchange.getAttributes().put(Constants.HTTP_TIME_OUT, 3000L);
        exchange.getAttributes().put(Constants.LOAD_BALANCE, "random");
        initial = Upstream.builder().protocol("http://").url("a:8080").build();
        standby = Upstream.builder().protocol("http://").url("b:8080").build();
        secondStandby = Upstream.builder().protocol("http://").url("c:8080").build();
        initialKey = UpstreamCircuitBreaker.buildKey(SELECTOR_ID, initial);
        standbyKey = UpstreamCircuitBreaker.buildKey(SELECTOR_ID, standby);
        secondStandbyKey = UpstreamCircuitBreaker.buildKey(SELECTOR_ID, secondStandby);
        exchange.getAttributes().put(UpstreamCircuitBreaker.INITIAL_BREAKER_KEY, initialKey);
        UpstreamCircuitBreaker.getInstance().reset(initialKey);
        UpstreamCircuitBreaker.getInstance().reset(standbyKey);
        UpstreamCircuitBreaker.getInstance().reset(secondStandbyKey);
        UpstreamCacheManager.getInstance().submit(SELECTOR_ID, Arrays.asList(initial, standby));
    }

    @AfterEach
    void tearDown() {
        UpstreamCircuitBreaker.getInstance().reset(initialKey);
        UpstreamCircuitBreaker.getInstance().reset(standbyKey);
        UpstreamCircuitBreaker.getInstance().reset(secondStandbyKey);
        UpstreamCacheManager.getInstance().removeByKey(SELECTOR_ID);
    }

    @Test
    void initialFailureIsRecordedImmediatelyAgainstTheInitialUpstream() {
        // no failover target: the cache only knows the initial upstream, so every
        // logical request fails with it and there is nothing to serve instead
        stubsByHost.put("a", Mono.error(new RuntimeException("down")));
        UpstreamCacheManager.getInstance().submit(SELECTOR_ID, java.util.Collections.singletonList(initial));
        whenChainErrors();

        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        for (int i = 0; i < UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD; i++) {
            StepVerifier.create(plugin.execute(exchange, chain))
                    .expectErrorSatisfies(e -> assertTrue(
                            e instanceof RuntimeException
                                    || e instanceof org.springframework.web.server.ResponseStatusException,
                            "unexpected error " + e))
                    .verify();
        }
        assertTrue(breaker.isBlocking(initialKey),
                "repeated initial failures must open the initial upstream's breaker");
        assertFalse(breaker.isBlocking(standbyKey));
    }

    @Test
    void successfulFailoverCannotCreditTheFailedUpstreamBreaker() {
        // the initial attempt fails (headers stage), the failover target succeeds
        stubsByHost.put("a", Mono.error(new RuntimeException("down")));
        stubsByHost.put("b", Mono.just("served-by-b"));
        whenChainCompletes();

        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        for (int i = 0; i < UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD + 1; i++) {
            StepVerifier.create(plugin.execute(exchange, chain))
                    .verifyComplete();
        }
        assertEquals(UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD + 1, initialCalls.get(),
                "every logical request must have failed over from the initial upstream");
        assertTrue(breaker.isBlocking(initialKey),
                "the failed initial upstream's breaker must open even though the logical request succeeded");
        assertFalse(breaker.isBlocking(standbyKey), "the serving upstream must stay closed");
    }

    @Test
    void initialSuccessIsCreditedWhenNoFailoverHappens() {
        stubsByHost.put("a", Mono.just("ok"));
        whenChainCompletes();

        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        breaker.recordFailure(initialKey);
        StepVerifier.create(plugin.execute(exchange, chain))
                .verifyComplete();
        assertFalse(breaker.isBlocking(initialKey),
                "a succeeded initial attempt clears its own consecutive failures");
    }

    @Test
    void bodyDisconnectAfterHeadersChargesTheServingUpstream() {
        // a 200 at the header stage followed by an upstream disconnect mid-body must
        // count as the serving upstream's failure instead of clearing its breaker
        stubsByHost.put("a", Mono.just("served-by-a"));
        whenChainErrors();

        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        for (int i = 0; i < UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD; i++) {
            StepVerifier.create(plugin.execute(exchange, chain))
                    .verifyError();
        }
        assertTrue(breaker.isBlocking(initialKey),
                "body-phase disconnects after 200 headers must charge the serving upstream's breaker");
        assertFalse(breaker.isBlocking(standbyKey),
                "the failover target was never selected, so its breaker stays closed");
    }

    @Test
    void headerSuccessAloneCannotClearTheServingUpstreamFailures() {
        // with the body never completing, even a single header success must not credit
        // the upstream: credit happens only when the body has fully drained
        stubsByHost.put("a", Mono.just("served-by-a"));
        whenChainErrors();

        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        for (int i = 0; i < UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD; i++) {
            breaker.recordFailure(initialKey);
            StepVerifier.create(plugin.execute(exchange, chain))
                    .verifyError();
        }
        assertTrue(breaker.isBlocking(initialKey),
                "header success without a completed body leaves the consecutive failures untouched");
    }

    @Test
    void lateCompletionOfOlderServingBodyCannotCloseBreakerOpenedByNewerFailures() {
        stubsByHost.put("a", Mono.just("served-by-a"));
        final Sinks.Empty<Void> servingBody = Sinks.empty();
        when(chain.execute(exchange)).thenReturn(servingBody.asMono());

        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        breaker.recordFailure(initialKey);
        plugin.execute(exchange, chain).subscribe();
        breaker.recordFailure(initialKey);
        breaker.recordFailure(initialKey);
        assertTrue(breaker.isBlocking(initialKey));
        servingBody.tryEmitEmpty();
        assertTrue(breaker.isBlocking(initialKey),
                "a late body completion from an older serving attempt must not close the opened breaker");
    }

    @Test
    void drainedFailoverBodyCreditsTheServingUpstream() {
        // the failover target won the headers and its body drained fully: the credit
        // lands on the serving upstream, clearing its own consecutive failures
        stubsByHost.put("a", Mono.error(new RuntimeException("down")));
        stubsByHost.put("b", Mono.just("served-by-b"));
        whenChainCompletes();

        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        breaker.recordFailure(standbyKey);
        StepVerifier.create(plugin.execute(exchange, chain))
                .verifyComplete();
        assertFalse(breaker.isBlocking(standbyKey),
                "a fully drained serving body credits the serving upstream");
    }

    @Test
    void multipleFailoverTargetsAreChargedToTheirOwnUpstream() {
        // three upstreams and two failover slots: the first failover target fails too, so
        // the request walks more than one failover before a healthy upstream answers.
        // Every failure must land on the upstream that produced it, never on the one
        // that finally served the request.
        UpstreamCacheManager.getInstance().submit(SELECTOR_ID, Arrays.asList(initial, standby, secondStandby));
        stubsByHost.put("a", Mono.error(new RuntimeException("down")));
        stubsByHost.put("b", Mono.error(new RuntimeException("down")));
        stubsByHost.put("c", Mono.just("served-by-c"));
        exchange.getAttributes().put(Constants.HTTP_RETRY, 2);
        whenChainCompletes();

        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        for (int i = 0; i < UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD; i++) {
            StepVerifier.create(plugin.execute(exchange, chain))
                    .verifyComplete();
        }
        assertTrue(breaker.isBlocking(initialKey),
                "the initial upstream fails on every request and must open its own breaker");
        assertFalse(breaker.isBlocking(secondStandbyKey),
                "the healthy upstream that finally served the request is credited and must stay closed");
    }

    @Test
    void oversizeBodyLocalRejectIsNotChargedToTheInitialUpstream() {
        // an oversize request body is a gateway-side rejection, not an upstream failure:
        // the DataBufferLimitException must be mapped to the local-reject marker before
        // per-attempt tracking, so the initial upstream's breaker stays untouched
        stubsByHost.put("a", Mono.error(new org.springframework.core.io.buffer.DataBufferLimitException("exceeds the limit")));
        whenChainCompletes();

        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        // a local reject does not trigger failover: the request ends with the mapped 413,
        // and the rejection must not appear in any upstream's breaker accounting
        for (int i = 0; i < UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD; i++) {
            StepVerifier.create(plugin.execute(exchange, chain))
                    .verifyErrorSatisfies(e -> assertTrue(e instanceof ShenyuLocalRejectException,
                            "unexpected terminal error " + e));
        }
        assertFalse(breaker.isBlocking(initialKey),
                "a gateway-side oversize rejection must never be charged to the initial upstream's breaker");
    }

    @Test
    void failoverTargetReadingOversizeBodyKeepsTheLocalRejectAndChargesOnlyTheInitialUpstream() {
        // the initial connection refuses before reading the five-byte body, so the
        // failover target reads it first and hits the aggregation limit: its raw
        // DataBufferLimitException must be mapped to the local-reject marker BEFORE
        // per-attempt tracking, so the standby's breaker stays untouched and the
        // terminal error keeps the mapped 413 (review finding on #8253)
        stubsByHost.put("a", Mono.error(new java.net.ConnectException("refused before reading")));
        stubsByHost.put("b", Mono.error(new org.springframework.core.io.buffer.DataBufferLimitException("exceeds the limit")));
        whenChainCompletes();

        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        for (int i = 0; i < UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD; i++) {
            StepVerifier.create(plugin.execute(exchange, chain))
                    .verifyErrorSatisfies(e -> assertTrue(e instanceof ShenyuLocalRejectException,
                            "unexpected terminal error " + e));
        }
        assertTrue(breaker.isBlocking(initialKey),
                "the real connection failures must open the initial upstream's breaker");
        assertFalse(breaker.isBlocking(standbyKey),
                "a gateway-side oversize rejection on the failover target must never be charged to its breaker");
    }

    @Test
    void fixedBackoffFailoverBodyDisconnectChargesTheServingUpstream() {
        // failover under the fixed backoff spec must keep the serving-attempt sink: the
        // failover target's success is credited only when its body drains, so a body-phase
        // disconnect counts as its failure
        exchange.getAttributes().put(Constants.HTTP_RETRY_BACK_OFF_SPEC, "fixed");
        stubsByHost.put("a", Mono.error(new ShenyuUpstreamStatusException(503)));
        stubsByHost.put("b", Mono.just("served-by-b"));
        whenChainErrors();

        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        for (int i = 0; i < UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD - 1; i++) {
            breaker.recordFailure(standbyKey);
        }
        StepVerifier.create(plugin.execute(exchange, chain))
                .verifyError();
        assertTrue(breaker.isBlocking(standbyKey),
                "a failover target's body-phase disconnect must charge its own breaker even under the fixed backoff spec");
        assertFalse(breaker.isBlocking(initialKey),
                "the initial 503 was recorded as its own attempt failure, one failure is not enough to open");
    }

    @Test
    void exponentialBackoffFailoverBodyDisconnectChargesTheServingUpstream() {
        // same serving-attempt contract under the exponential backoff spec
        exchange.getAttributes().put(Constants.HTTP_RETRY_BACK_OFF_SPEC, "exponential");
        stubsByHost.put("a", Mono.error(new ShenyuUpstreamStatusException(503)));
        stubsByHost.put("b", Mono.just("served-by-b"));
        whenChainErrors();

        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        for (int i = 0; i < UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD - 1; i++) {
            breaker.recordFailure(standbyKey);
        }
        StepVerifier.create(plugin.execute(exchange, chain))
                .verifyError();
        assertTrue(breaker.isBlocking(standbyKey),
                "a failover target's body-phase disconnect must charge its own breaker even under the exponential backoff spec");
        assertFalse(breaker.isBlocking(initialKey),
                "the initial 503 was recorded as its own attempt failure, one failure is not enough to open");
    }

    @Test
    void currentRetryStrategyChargesTheFailedAttemptToTheInitialUpstream() {
        // the CURRENT strategy retries the same upstream instead of failing over, so the
        // failed attempt belongs to the initial upstream's breaker. The retry operator
        // cancels the failed attempt's subscription, so the failure must still be charged
        // through the error path.
        exchange.getAttributes().put(Constants.RETRY_STRATEGY, org.apache.shenyu.common.enums.RetryEnum.CURRENT.getName());
        exchange.getAttributes().put(Constants.HTTP_RETRY, 2);
        stubsByHost.put("a", Mono.error(new RuntimeException("down")));
        whenChainErrors();

        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        for (int i = 0; i < UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD; i++) {
            StepVerifier.create(plugin.execute(exchange, chain))
                    .expectError()
                    .verify();
        }
        assertTrue(breaker.isBlocking(initialKey),
                "every failed attempt against the initial upstream must open its breaker");
        assertFalse(breaker.isBlocking(standbyKey),
                "the CURRENT strategy never fails over, so the standby upstream stays untouched");
        assertEquals(0, standbyCalls.get(),
                "the CURRENT strategy must never contact the failover target");
    }

    @Test
    void cancelledServingChainRecordsNothing() {
        // a cancelled request has no terminal outcome: neither a success credit nor a
        // failure may be charged to the serving upstream
        stubsByHost.put("a", Mono.just("served-by-a"));
        final Sinks.Empty<Void> servingBody = Sinks.empty();
        when(chain.execute(exchange)).thenReturn(servingBody.asMono());

        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        for (int i = 0; i < UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD - 1; i++) {
            breaker.recordFailure(initialKey);
        }
        assertFalse(breaker.isBlocking(initialKey));

        final Disposable subscription = plugin.execute(exchange, chain).subscribe();
        subscription.dispose();

        assertFalse(breaker.isBlocking(initialKey),
                "a cancelled request must not charge the serving upstream");
        breaker.recordFailure(initialKey);
        assertTrue(breaker.isBlocking(initialKey),
                "the cancelled attempt must not have been counted as a failure");
    }

    private void whenChainErrors() {
        when(chain.execute(exchange)).thenReturn(Mono.error(new RuntimeException("propagated")));
    }

    private void whenChainCompletes() {
        when(chain.execute(exchange)).thenReturn(Mono.empty());
    }

    /**
     * Serves the per-host stubs; the host of the attempt URI selects the behavior.
     */
    private final class TestHttpClientPlugin extends AbstractHttpClientPlugin<String> {

        TestHttpClientPlugin() {
            super(256 * 1024);
        }

        @Override
        protected Mono<String> doRequest(final ServerWebExchange ex, final String httpMethod,
                                         final URI uri, final Flux<DataBuffer> body) {
            if ("a".equals(uri.getHost())) {
                initialCalls.incrementAndGet();
            }
            if ("b".equals(uri.getHost())) {
                standbyCalls.incrementAndGet();
            }
            final Mono<String> stub = stubsByHost.get(uri.getHost());
            return Objects.nonNull(stub) ? stub : Mono.error(new RuntimeException("no stub for " + uri.getHost()));
        }

        @Override
        public int getOrder() {
            return 100;
        }
    }
}
