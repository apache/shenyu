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
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.common.metrics.AiTerminalEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.conversion.AiResponseAdapter;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.ShenyuAiRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProtocolResponseInspector;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.event.AiProxyAttemptEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration.AiAttemptOutcome;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning.AiPreparedExchange;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransport;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * Coverage for the attempt executor overload that takes the prepared exchange and the phase
 * directly, instead of the attempt plan.
 *
 * <p>The overload exists because the plan carries the facts of the fallback transition, and a
 * caller that does not observe the transition yet still has to start an attempt. Such an
 * attempt starts no fallback transition, so it must carry no fallback facts.</p>
 */
class AiAttemptExecutorFallbackCompatibilityTest {

    @Test
    void anAttemptStartedWithoutAPlanCarriesNoFallbackFacts() {
        // The overload starts an attempt that knows nothing about a fallback transition. The
        // attempt facts must stay absent rather than being reported as an empty transition.
        final List<AiAttemptEvent> attempts = new ArrayList<>();
        final AiAttemptExecutor executor = executor();

        final AiAttemptOutcome outcome = executor.execute(lifecycle(attempts), prepared(), 0,
                AiProxyAttemptEvent.Phase.PRIMARY,
                (response, observation) -> Mono.just(new AiAttemptOutcome.Completed())).block();

        assertNotNull(outcome, "the attempt must complete");
        assertEquals(1, attempts.size(), "the attempt must be recorded");
        assertNull(attempts.get(0).fallbackFacts(),
                "an attempt that starts no fallback transition carries no facts");
    }

    @Test
    void anAttemptStartedWithoutAPlanIsStillReportedAsTheAttemptItIs() {
        // The overload is not a shortcut that skips the observation: the attempt keeps its
        // kind, so a caller that mixes both forms sees one consistent attempt sequence.
        final List<AiAttemptEvent> attempts = new ArrayList<>();
        final AiAttemptExecutor executor = executor();

        final AiAttemptOutcome outcome = executor.execute(lifecycle(attempts), prepared(), 0,
                AiProxyAttemptEvent.Phase.FALLBACK,
                (response, observation) -> Mono.just(new AiAttemptOutcome.Completed())).block();

        assertNotNull(outcome, "the attempt must complete");
        assertEquals(1, attempts.size(), "the attempt must be recorded");
        assertEquals(AiAttemptEvent.Kind.FALLBACK, attempts.get(0).kind(),
                "the phase must decide the kind of the attempt");
    }

    private static AiAttemptExecutor executor() {
        final AiProxyTransport transport = request -> Mono.just(new AiUpstreamResponse(200, Map.of(), Flux.empty()));
        return new AiAttemptExecutor(transport);
    }

    private static AiExecutionState.AttemptLifecycle lifecycle(final List<AiAttemptEvent> attempts) {
        final AgentRequestContext context = new AgentRequestContext("request", "llm", "selector", "rule");
        final AiCallObserver observer = new AiCallObserver() {
            @Override
            public void record(final AiTerminalEvent event) {
            }

            @Override
            public void recordAttempt(final AiAttemptEvent event) {
                attempts.add(event);
            }
        };
        return new AiExecutionState.AttemptLifecycle(
                new AiExecutionState.RequestDeadline(System.nanoTime() + Duration.ofSeconds(5).toNanos()),
                new AiRequestObservation(observer, context));
    }

    private static AiPreparedExchange prepared() {
        final AiUpstreamRequest request = new AiUpstreamRequest();
        request.setBody("{\"model\":\"test-model\"}".getBytes(StandardCharsets.UTF_8));
        return new AiPreparedExchange(request, AiResponseAdapter.identity(), AiProtocolResponseInspector.identity(),
                "openai-chat", "openai-chat", false, true, ShenyuAiRequest.Operation.CHAT_COMPLETION,
                true, "openai", "test-model", "test-model", false, "test-model");
    }
}
