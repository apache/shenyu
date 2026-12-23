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

import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.loadbalancer.spi.AdaptiveLoadBalancer;
import org.apache.shenyu.loadbalancer.spi.AdaptiveOutcome;
import org.apache.shenyu.plugin.base.circuitbreaker.LocalPoolRejectionException;
import org.apache.shenyu.plugin.base.circuitbreaker.ShenyuLocalRejectException;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;
import org.springframework.http.HttpStatus;
import org.springframework.http.server.reactive.ServerHttpResponse;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.SignalType;

import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.when;

/**
 * Tests inflight reservation ownership across initial and retry attempts.
 */
class UpstreamAttemptOwnerTest {

    private final List<Upstream> released = new ArrayList<>();

    private final UpstreamAttemptOwner owner = new UpstreamAttemptOwner(released::add);

    @Test
    void testAnAbsentAttemptHasNoReservationToRelease() {
        owner.move(null);
        owner.releaseCurrent();

        assertNull(owner.current());
        assertFalse(owner.release(null));
        assertTrue(released.isEmpty());
    }

    @Test
    void testSameAttemptRetainsItsReservationUntilFinalCleanup() {
        Upstream attempt = upstream("backend.test:8080");
        owner.move(attempt);
        owner.move(attempt);
        owner.move(null);

        assertSame(attempt, owner.current());
        assertTrue(released.isEmpty());

        owner.releaseCurrent();
        owner.releaseCurrent();

        assertNull(owner.current());
        assertEquals(List.of(attempt), released);
    }

    @Test
    void testOnlyTheServingAttemptCanReleaseItsReservation() {
        Upstream attempt = upstream("backend.test:8080");
        owner.move(attempt);

        assertFalse(owner.release(upstream("other.test:8080")));
        assertSame(attempt, owner.current());
        assertTrue(released.isEmpty());

        assertTrue(owner.release(attempt));
        assertFalse(owner.release(attempt));
        owner.releaseCurrent();

        assertNull(owner.current());
        assertEquals(List.of(attempt), released);
    }

    @Test
    void testLateFailureCannotReleaseARetryToTheSameUpstream() {
        Upstream initial = upstream("backend.test:8080");
        Upstream retry = upstream("backend.test:8080");
        assertEquals(initial, retry);
        assertNotSame(initial, retry);
        owner.move(initial);

        owner.move(retry);

        assertSame(retry, owner.current());
        assertEquals(1, released.size());
        assertSame(initial, released.get(0));
        assertFalse(owner.release(initial));
        assertSame(retry, owner.current());

        owner.releaseCurrent();

        assertEquals(2, released.size());
        assertSame(retry, released.get(1));
        assertNull(owner.current());
    }

    @Test
    void testFailedAttemptAndSuccessfulRetryEachReleaseExactlyOnce() {
        Upstream initial = upstream("backend.test:8080");
        Upstream retry = upstream("other.test:8080");
        owner.move(initial);
        assertTrue(owner.release(initial));

        owner.move(retry);
        assertSame(retry, owner.current());
        owner.releaseCurrent();
        assertFalse(owner.release(retry));

        assertEquals(List.of(initial, retry), released);
    }

    @Test
    void testSignalAwareReleaserReceivesSignalAndElapsedOnRelease() {
        final List<String> events = new ArrayList<>();
        final UpstreamAttemptOwner signalOwner = new UpstreamAttemptOwner((target, signalType, elapsedMillis, error) -> {
            assertTrue(elapsedMillis >= 0L);
            events.add(target.getUrl() + ":" + signalType.name());
        });
        final Upstream initial = upstream("initial.test:8080");
        final Upstream retry = upstream("retry.test:8081");

        signalOwner.move(initial);
        assertTrue(signalOwner.release(initial, SignalType.ON_ERROR));
        assertFalse(signalOwner.release(initial, SignalType.CANCEL));

        signalOwner.move(retry);
        signalOwner.releaseCurrent(SignalType.ON_COMPLETE);

        assertEquals(List.of("initial.test:8080:ON_ERROR", "retry.test:8081:ON_COMPLETE"), events);
    }

    @Test
    void testReleaseAdaptiveClassifiesOutcomesAndSkipsCancelFeedback() {
        final Upstream target = upstream("adaptive.test:8080");
        final ServerWebExchange exchange = mock(ServerWebExchange.class);
        final ServerHttpResponse response = mock(ServerHttpResponse.class);
        when(exchange.getResponse()).thenReturn(response);

        try (MockedStatic<AdaptiveLoadBalancer> adaptive = mockStatic(AdaptiveLoadBalancer.class)) {
            target.getInflight().set(1L);
            UpstreamAttemptOwner.releaseAdaptive(target, exchange, 12L, SignalType.CANCEL);
            assertEquals(0L, target.getInflight().get());
            adaptive.verifyNoInteractions();

            target.getInflight().set(1L);
            UpstreamAttemptOwner.releaseAdaptive(target, exchange, 15L, SignalType.ON_ERROR);
            assertEquals(0L, target.getInflight().get());
            adaptive.verify(() -> AdaptiveLoadBalancer.feedback(target, 15L, AdaptiveOutcome.TRANSPORT_ERROR));

            when(response.getStatusCode()).thenReturn(HttpStatus.BAD_GATEWAY);
            target.getInflight().set(1L);
            UpstreamAttemptOwner.releaseAdaptive(target, exchange, 18L, SignalType.ON_COMPLETE);
            assertEquals(0L, target.getInflight().get());
            adaptive.verify(() -> AdaptiveLoadBalancer.feedback(target, 18L, AdaptiveOutcome.SERVER_ERROR));

            when(response.getStatusCode()).thenReturn(HttpStatus.BAD_REQUEST);
            target.getInflight().set(1L);
            UpstreamAttemptOwner.releaseAdaptive(target, exchange, 20L, SignalType.ON_COMPLETE);
            assertEquals(0L, target.getInflight().get());
            adaptive.verify(() -> AdaptiveLoadBalancer.feedback(target, 20L, AdaptiveOutcome.CLIENT_ERROR));

            when(response.getStatusCode()).thenReturn(HttpStatus.OK);
            target.getInflight().set(1L);
            UpstreamAttemptOwner.releaseAdaptive(target, exchange, 22L, SignalType.ON_COMPLETE);
            assertEquals(0L, target.getInflight().get());
            adaptive.verify(() -> AdaptiveLoadBalancer.feedback(target, 22L, AdaptiveOutcome.SUCCESS));
            adaptive.verify(() -> AdaptiveLoadBalancer.feedback(eq(target), anyLong(), eq(AdaptiveOutcome.SUCCESS)));
            adaptive.verify(() -> AdaptiveLoadBalancer.feedback(eq(target), eq(12L), any()), never());

            target.getInflight().set(1L);
            UpstreamAttemptOwner.releaseAdaptive(target, exchange, 25L, SignalType.ON_ERROR,
                    new ShenyuLocalRejectException(HttpStatus.PAYLOAD_TOO_LARGE, "too large"));
            assertEquals(0L, target.getInflight().get());
            adaptive.verify(() -> AdaptiveLoadBalancer.feedback(eq(target), eq(25L), any()), never());

            target.getInflight().set(1L);
            UpstreamAttemptOwner.releaseAdaptive(target, exchange, 26L, SignalType.ON_ERROR,
                    new LocalPoolRejectionException(new IllegalStateException("pool full")));
            assertEquals(0L, target.getInflight().get());
            adaptive.verify(() -> AdaptiveLoadBalancer.feedback(eq(target), eq(26L), any()), never());
        }
    }

    private static Upstream upstream(final String url) {
        return Upstream.builder().url(url).build();
    }
}
