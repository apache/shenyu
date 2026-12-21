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

package org.apache.shenyu.plugin.ai.proxy.enhanced.service.execution;

import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AiCallOutcome;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.common.metrics.AiTerminalEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.SignalType;
import reactor.test.StepVerifier;
import reactor.util.context.Context;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AiCallObservationScope}.
 */
class AiCallObservationScopeTest {

    @Test
    void testStandaloneScopeCreatesObservationPropagatesContextAndFinishesWithStatus() {
        List<AiTerminalEvent> terminals = new ArrayList<>();
        AiCallObservationScope scope = new AiCallObservationScope(observer(terminals));
        AtomicReference<AgentRequestContext> seenContext = new AtomicReference<>();

        Mono<Void> pipeline = scope.observe(
                response -> Mono.empty(),
                consumer -> Mono.deferContextual(view -> {
                    seenContext.set(view.get(AgentRequestContext.REACTOR_KEY));
                    return consumer.apply(new AiUpstreamResponse(201, Map.of(), Flux.empty()));
                }));

        StepVerifier.create(pipeline).verifyComplete();

        assertNotNull(seenContext.get());
        assertEquals(1, terminals.size());
        assertEquals(AiCallOutcome.SUCCESS, terminals.get(0).outcome());
        assertEquals(Integer.valueOf(201), terminals.get(0).httpStatus());
    }

    @Test
    void testStandaloneScopeClassifiesFailureAndCancellation() {
        List<AiTerminalEvent> terminals = new ArrayList<>();
        AiCallObservationScope scope = new AiCallObservationScope(observer(terminals));
        AiProxyException rejected = new AiProxyException(AiProxyException.Kind.REQUEST, "invalid", null);

        StepVerifier.create(scope.observe(response -> Mono.empty(), consumer -> Mono.error(rejected)))
                .expectErrorSatisfies(error -> assertSame(rejected, error))
                .verify();
        assertEquals(1, terminals.size());
        assertEquals(AiCallOutcome.REJECTED, terminals.get(0).outcome());

        StepVerifier.create(scope.observe(response -> Mono.empty(), consumer -> Mono.never()))
                .thenCancel()
                .verify();
        assertEquals(2, terminals.size());
        assertEquals(AiCallOutcome.CANCELLED, terminals.get(1).outcome());
    }

    @Test
    void testInheritedObservationIsReusedAndFinishedOnlyByOuterOwner() {
        List<AiTerminalEvent> terminals = new ArrayList<>();
        AiCallObserver callObserver = observer(terminals);
        AgentRequestContext outerContext = new AgentRequestContext("req-outer", "llm", "sel-1", "rule-1");
        AiRequestObservation inherited = new AiRequestObservation(callObserver, outerContext);
        AiCallObservationScope scope = new AiCallObservationScope(callObserver);

        StepVerifier.create(scope.observe(
                        response -> Mono.empty(),
                        consumer -> consumer.apply(new AiUpstreamResponse(200, Map.of(), Flux.empty())))
                .contextWrite(Context.of(AiRequestObservation.REACTOR_KEY, inherited)))
                .verifyComplete();

        assertTrue(terminals.isEmpty());
        inherited.finish(SignalType.ON_COMPLETE, 200);
        assertEquals(1, terminals.size());
        assertEquals("req-outer", terminals.get(0).context().getRequestId());
    }

    private static AiCallObserver observer(final List<AiTerminalEvent> terminals) {
        return new AiCallObserver() {
            @Override
            public void record(final AiTerminalEvent event) {
                terminals.add(event);
            }

            @Override
            public void recordAttempt(final AiAttemptEvent event) {
            }
        };
    }
}
