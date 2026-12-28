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

package org.apache.shenyu.plugin.resilience4j.executor;

import io.github.resilience4j.circuitbreaker.CallNotPermittedException;
import io.github.resilience4j.circuitbreaker.CircuitBreaker;
import io.github.resilience4j.circuitbreaker.CircuitBreakerConfig;
import io.github.resilience4j.ratelimiter.RateLimiterConfig;
import io.github.resilience4j.timelimiter.TimeLimiterConfig;
import org.apache.shenyu.common.utils.UriUtils;
import org.apache.shenyu.plugin.resilience4j.conf.Resilience4JConf;
import org.apache.shenyu.plugin.resilience4j.factory.Resilience4JRegistryFactory;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.http.HttpStatus;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * CombinedExecutor test.
 */
@ExtendWith(MockitoExtension.class)
public final class CombinedExecutorTest {

    private CombinedExecutor combinedExecutor;

    private List<String> registeredIds;

    @BeforeEach
    public void setUp() {
        combinedExecutor = new CombinedExecutor();
        registeredIds = new ArrayList<>();
    }

    @AfterEach
    public void tearDown() {
        registeredIds.forEach(Resilience4JRegistryFactory::remove);
    }

    @Test
    public void normalTest() {
        Resilience4JConf conf = mock(Resilience4JConf.class);
        when(conf.getId()).thenReturn("SHENYU");
        when(conf.getRateLimiterConfig()).thenReturn(RateLimiterConfig.ofDefaults());
        when(conf.getTimeLimiterConfig()).thenReturn(TimeLimiterConfig.ofDefaults());
        when(conf.getCircuitBreakerConfig()).thenReturn(CircuitBreakerConfig.ofDefaults());
        Mono<String> mono = Mono.just("ERROR");
        StepVerifier.create(combinedExecutor.run(Mono.just("SHENYU"), throwable -> mono, conf))
                .expectSubscription()
                .expectNext("SHENYU")
                .verifyComplete();

    }

    @Test
    public void errorTest() {
        Resilience4JConf conf = mock(Resilience4JConf.class);
        when(conf.getId()).thenReturn("SHENYU");
        when(conf.getRateLimiterConfig()).thenReturn(RateLimiterConfig.ofDefaults());
        when(conf.getTimeLimiterConfig()).thenReturn(TimeLimiterConfig.ofDefaults());
        when(conf.getCircuitBreakerConfig()).thenReturn(CircuitBreakerConfig.ofDefaults());
        StepVerifier.create(combinedExecutor.run(Mono.error(new RuntimeException()), Mono::error, conf))
                .expectSubscription()
                .expectError(RuntimeException.class)
                .verify();
    }

    @Test
    public void fallbackUriTest() {
        Resilience4JConf conf = mock(Resilience4JConf.class);
        when(conf.getId()).thenReturn("SHENYU");
        when(conf.getRateLimiterConfig()).thenReturn(RateLimiterConfig.ofDefaults());
        when(conf.getTimeLimiterConfig()).thenReturn(TimeLimiterConfig.ofDefaults());
        when(conf.getCircuitBreakerConfig()).thenReturn(CircuitBreakerConfig.ofDefaults());

        ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("localhost").build());

        StepVerifier.create(combinedExecutor.run(Mono.error(new RuntimeException()), t -> combinedExecutor.fallback(exchange, UriUtils.createUri("https://example.com"), t),
                        conf))
                .expectSubscription()
                .expectComplete()
                .verify();

        assertEquals(HttpStatus.FOUND, exchange.getResponse().getStatusCode());
        assertEquals("https://example.com", exchange.getResponse().getHeaders().getLocation().toString());
    }

    @Test
    public void nullFallbackPropagatesErrorTest() {
        Resilience4JConf conf = newConf("combined-null-fallback",
                CircuitBreakerConfig.ofDefaults(),
                RateLimiterConfig.ofDefaults(),
                TimeLimiterConfig.ofDefaults());

        StepVerifier.create(combinedExecutor.run(Mono.error(new IllegalStateException("boom")), null, conf))
                .expectError(IllegalStateException.class)
                .verify();
    }

    @Test
    public void timeoutTriggersFallbackAndRecordsCircuitBreakerErrorTest() {
        String id = "combined-timeout-cb";
        Resilience4JConf conf = newConf(id,
                CircuitBreakerConfig.ofDefaults(),
                RateLimiterConfig.ofDefaults(),
                TimeLimiterConfig.custom().timeoutDuration(Duration.ofMillis(100)).build());

        StepVerifier.withVirtualTime(() -> combinedExecutor.run(Mono.never(), t -> {
            assertInstanceOf(TimeoutException.class, t);
            return Mono.just("TIMEOUT_FALLBACK");
        }, conf))
                .expectSubscription()
                .thenAwait(Duration.ofMillis(200))
                .expectNext("TIMEOUT_FALLBACK")
                .verifyComplete();

        CircuitBreaker breaker = Resilience4JRegistryFactory.circuitBreaker(id, CircuitBreakerConfig.ofDefaults());
        assertEquals(1, breaker.getMetrics().getNumberOfFailedCalls());
    }

    @Test
    public void openCircuitBreakerRejectsWithCallNotPermittedExceptionTest() {
        String id = "combined-open-cb";
        CircuitBreakerConfig cbConfig = CircuitBreakerConfig.custom()
                .slidingWindowSize(2)
                .minimumNumberOfCalls(2)
                .failureRateThreshold(50F)
                .waitDurationInOpenState(Duration.ofSeconds(60))
                .build();
        Resilience4JConf conf = newConf(id, cbConfig, RateLimiterConfig.ofDefaults(), TimeLimiterConfig.ofDefaults());

        for (int i = 0; i < 2; i++) {
            StepVerifier.create(combinedExecutor.run(Mono.error(new RuntimeException("downstream error")), Mono::error, conf))
                    .expectError(RuntimeException.class)
                    .verify();
        }

        CircuitBreaker breaker = Resilience4JRegistryFactory.circuitBreaker(id, cbConfig);
        assertEquals(CircuitBreaker.State.OPEN, breaker.getState());

        AtomicBoolean upstreamInvoked = new AtomicBoolean(false);
        Mono<String> guarded = Mono.defer(() -> {
            upstreamInvoked.set(true);
            return Mono.just("OK");
        });

        StepVerifier.create(combinedExecutor.run(guarded, t -> {
            assertInstanceOf(CallNotPermittedException.class, t);
            return Mono.just("OPEN_FALLBACK");
        }, conf))
                .expectNext("OPEN_FALLBACK")
                .verifyComplete();
        assertFalse(upstreamInvoked.get());
    }

    private Resilience4JConf newConf(final String id,
                                     final CircuitBreakerConfig cbConfig,
                                     final RateLimiterConfig rlConfig,
                                     final TimeLimiterConfig tlConfig) {
        registeredIds.add(id);
        return new Resilience4JConf(id, null, rlConfig, tlConfig, cbConfig);
    }
}
