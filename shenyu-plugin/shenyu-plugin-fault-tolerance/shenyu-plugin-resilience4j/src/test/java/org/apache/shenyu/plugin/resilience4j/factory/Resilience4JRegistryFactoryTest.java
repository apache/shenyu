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

package org.apache.shenyu.plugin.resilience4j.factory;

import io.github.resilience4j.circuitbreaker.CircuitBreaker;
import io.github.resilience4j.circuitbreaker.CircuitBreakerConfig;
import io.github.resilience4j.ratelimiter.RateLimiter;
import io.github.resilience4j.ratelimiter.RateLimiterConfig;
import org.junit.jupiter.api.Test;

import java.util.UUID;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertSame;

class Resilience4JRegistryFactoryTest {

    @Test
    void removalRefreshesBothRegistriesForOnlyTheSelectedRule() {
        String id = UUID.randomUUID().toString();
        String other = UUID.randomUUID().toString();
        CircuitBreakerConfig breakerConfig = CircuitBreakerConfig.ofDefaults();
        RateLimiterConfig limiterConfig = RateLimiterConfig.ofDefaults();
        try {
            final CircuitBreaker breaker = Resilience4JRegistryFactory.circuitBreaker(id, breakerConfig);
            final RateLimiter limiter = Resilience4JRegistryFactory.rateLimiter(id, limiterConfig);
            final CircuitBreaker otherBreaker = Resilience4JRegistryFactory.circuitBreaker(other, breakerConfig);
            final RateLimiter otherLimiter = Resilience4JRegistryFactory.rateLimiter(other, limiterConfig);

            Resilience4JRegistryFactory.remove(id);

            final CircuitBreaker refreshedBreaker = Resilience4JRegistryFactory.circuitBreaker(id, CircuitBreakerConfig.custom().failureRateThreshold(31F).build());
            final RateLimiter refreshedLimiter = Resilience4JRegistryFactory.rateLimiter(id, RateLimiterConfig.custom().limitForPeriod(17).build());
            assertNotSame(breaker, refreshedBreaker);
            assertNotSame(limiter, refreshedLimiter);
            assertEquals(31F, refreshedBreaker.getCircuitBreakerConfig().getFailureRateThreshold());
            assertEquals(17, refreshedLimiter.getRateLimiterConfig().getLimitForPeriod());
            assertSame(otherBreaker, Resilience4JRegistryFactory.circuitBreaker(other, breakerConfig));
            assertSame(otherLimiter, Resilience4JRegistryFactory.rateLimiter(other, limiterConfig));
        } finally {
            Resilience4JRegistryFactory.remove(id);
            Resilience4JRegistryFactory.remove(other);
        }
    }
}
