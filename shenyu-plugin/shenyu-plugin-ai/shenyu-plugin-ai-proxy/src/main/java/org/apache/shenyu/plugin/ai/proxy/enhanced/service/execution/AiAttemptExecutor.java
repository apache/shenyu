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
import org.apache.shenyu.common.metrics.AiAttemptRoute;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.event.AiProxyAttemptEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiAttemptIdentity;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiAttemptTracer;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiObservationSupport;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration.AiAttemptOutcome;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning.AiPreparedExchange;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransport;
import reactor.core.publisher.Mono;
import reactor.core.publisher.SignalType;

import java.util.Objects;

/**
 * Executes one observed upstream attempt.
 */
public final class AiAttemptExecutor {

    private final AiProxyTransport transport;

    private final AiAttemptTracer tracer;

    public AiAttemptExecutor(final AiProxyTransport transport) {
        this(transport, AiAttemptTracer.noop());
    }

    public AiAttemptExecutor(final AiProxyTransport transport, final AiAttemptTracer tracer) {
        this.transport = Objects.requireNonNull(transport, "transport must not be null");
        this.tracer = AiAttemptTracer.safe(tracer);
    }

    public Mono<AiAttemptOutcome> execute(final AiExecutionState.AttemptLifecycle lifecycle,
                                   final AiPreparedExchange prepared,
                                   final int attemptIndex, final AiProxyAttemptEvent.Phase phase,
                                   final AiAttemptResponseHandler responseHandler) {
        Objects.requireNonNull(responseHandler, "responseHandler must not be null");
        return Mono.deferContextual(view -> {
            if (Objects.nonNull(lifecycle.routedCall())) {
                if (lifecycle.requestDeadline().expired()) {
                    return Mono.error(lifecycle.requestDeadline().timeoutException());
                }
                lifecycle.routedCall().verifyDispatch(prepared);
            }
            AgentRequestContext actual = lifecycle.observation().getContext()
                    .withTarget(prepared.selectedModel(), prepared.operation().name(), null);
            AgentRequestContext target = Objects.isNull(lifecycle.routedCall()) ? actual : lifecycle.routedCall().describe(actual);
            AiRequestObservation.Attempt observation = lifecycle.observation().startAttempt(
                    target, attemptKind(phase, attemptIndex), new AiAttemptRoute(prepared.providerName(), prepared.clientProtocol(),
                            prepared.targetProtocol(), observedModel(prepared.requestedModel()), observedModel(prepared.selectedModel())), prepared.stream());
            // The span covers the whole upstream exchange, so it starts with the attempt and ends
            // where the attempt ends: when the upstream body was consumed.
            AiAttemptTracer.Trace trace = tracer.start(new AiAttemptIdentity(target, observation.number(),
                    observation.kind(), observation.route(), prepared.stream()), view);
            // The transport may fail before it returns a publisher. Such a failure is turned
            // into an error signal here, so it is reported as a failed attempt and ends the
            // trace, exactly like a failure of the returned publisher.
            Mono<AiUpstreamResponse> upstream;
            try {
                upstream = transport.execute(prepared.request());
            } catch (RuntimeException failure) {
                // the failure enters the same chain, so the attempt and the trace end with it
                upstream = Mono.error(failure);
            }
            return upstream
                    .flatMap(response -> handleResponse(response, prepared, observation, responseHandler))
                    .timeout(lifecycle.requestDeadline().remainingTimeout(),
                            Mono.error(lifecycle.requestDeadline().timeoutException()))
                    .doOnSuccess(ignored -> {
                        // The trace reports the outcome the attempt record carries, so a rate
                        // limited or server error response is not reported as a successful span.
                        observation.finish(SignalType.ON_COMPLETE, null);
                        trace.finish(observation.outcome(), observation.httpStatus());
                    })
                    .doOnError(error -> {
                        observation.finish(SignalType.ON_ERROR, AiObservationSupport.outcome(error));
                        trace.finish(observation.outcome(), observation.httpStatus());
                    })
                    .doFinally(signal -> {
                        if (signal == SignalType.CANCEL) {
                            observation.finish(SignalType.CANCEL, null);
                            trace.finish(observation.outcome(), observation.httpStatus());
                        }
                    })
                    .contextWrite(context -> context.put(AgentRequestContext.REACTOR_KEY, target)
                            .put(AiRequestObservation.Attempt.REACTOR_KEY, observation));
        });
    }

    private Mono<AiAttemptOutcome> handleResponse(final AiUpstreamResponse response,
                                                  final AiPreparedExchange prepared,
                                                  final AiRequestObservation.Attempt observation,
                                                  final AiAttemptResponseHandler responseHandler) {
        observation.status(response.getStatusCode());
        AiUpstreamResponse inspected = prepared.upstreamResponseInspector()
                .inspect(response, observation, prepared.stream());
        return responseHandler.handle(inspected, observation);
    }

    private static AiAttemptEvent.Kind attemptKind(final AiProxyAttemptEvent.Phase phase, final int attemptIndex) {
        if (phase == AiProxyAttemptEvent.Phase.FALLBACK) {
            return AiAttemptEvent.Kind.FALLBACK;
        }
        if (phase == AiProxyAttemptEvent.Phase.REPAIR) {
            return AiAttemptEvent.Kind.REPAIR;
        }
        return attemptIndex == 0 ? AiAttemptEvent.Kind.PRIMARY : AiAttemptEvent.Kind.RETRY;
    }

    private static String observedModel(final String model) {
        return Objects.isNull(model) || model.isBlank() || model.length() > 256 || !model.equals(model.strip())
                || model.chars().anyMatch(Character::isISOControl) ? null : model;
    }

}
