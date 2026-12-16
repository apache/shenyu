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

import io.github.resilience4j.ratelimiter.RateLimiterConfig;
import io.github.resilience4j.ratelimiter.RequestNotPermitted;
import org.apache.shenyu.plugin.resilience4j.conf.Resilience4JConf;
import org.apache.shenyu.plugin.resilience4j.factory.Resilience4JRegistryFactory;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.junit.jupiter.MockitoExtension;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * RateLimiter executor tests.
 */
@ExtendWith(MockitoExtension.class)
public final class RateLimiterExecutorTest {

    private RateLimiterExecutor ratelimiterExecutor;

    private List<String> registeredIds;

    @BeforeEach
    public void setUp() {
        ratelimiterExecutor = new RateLimiterExecutor();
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
        Mono<String> mono = Mono.just("ERROR");
        StepVerifier.create(ratelimiterExecutor.run(Mono.just("SHENYU"), throwable -> mono, conf))
                .expectSubscription().expectNext("SHENYU")
                .verifyComplete();

    }

    @Test
    public void errorTest() {
        Resilience4JConf conf = mock(Resilience4JConf.class);
        when(conf.getId()).thenReturn("SHENYU");
        when(conf.getRateLimiterConfig()).thenReturn(RateLimiterConfig.ofDefaults());
        StepVerifier.create(ratelimiterExecutor.run(Mono.error(new RuntimeException()), Mono::error, conf))
                .expectSubscription()
                .expectError(RuntimeException.class)
                .verify();
    }

    @Test
    public void nullFallbackPropagatesErrorTest() {
        String id = "ratelimiter-null-fallback";
        registeredIds.add(id);
        Resilience4JConf conf = mock(Resilience4JConf.class);
        when(conf.getId()).thenReturn(id);
        when(conf.getRateLimiterConfig()).thenReturn(RateLimiterConfig.ofDefaults());

        StepVerifier.create(ratelimiterExecutor.run(Mono.error(new IllegalStateException("boom")), null, conf))
                .expectError(IllegalStateException.class)
                .verify();
    }

    @Test
    public void overLimitRejectsWithRequestNotPermittedAndRunsFallbackTest() {
        String id = "ratelimiter-over-limit";
        registeredIds.add(id);
        RateLimiterConfig rlConfig = RateLimiterConfig.custom()
                .limitForPeriod(1)
                .limitRefreshPeriod(Duration.ofSeconds(60))
                .timeoutDuration(Duration.ZERO)
                .build();
        Resilience4JConf conf = new Resilience4JConf(id, null, rlConfig, null, null);
        AtomicInteger upstreamCalls = new AtomicInteger(0);
        Mono<String> upstream = Mono.fromCallable(() -> {
            upstreamCalls.incrementAndGet();
            return "OK";
        });

        StepVerifier.create(ratelimiterExecutor.run(upstream, Mono::error, conf))
                .expectNext("OK")
                .verifyComplete();

        StepVerifier.create(ratelimiterExecutor.run(upstream, t -> {
            assertInstanceOf(RequestNotPermitted.class, t);
            return Mono.just("LIMITED");
        }, conf))
                .expectNext("LIMITED")
                .verifyComplete();
        assertEquals(1, upstreamCalls.get());
    }
}
