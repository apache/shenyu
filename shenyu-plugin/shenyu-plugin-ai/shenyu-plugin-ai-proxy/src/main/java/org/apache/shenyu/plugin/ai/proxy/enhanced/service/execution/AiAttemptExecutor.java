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

import org.apache.shenyu.common.ai.AiPromptRequestFacts;
import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AiAttemptRoute;
import org.apache.shenyu.common.metrics.AiBoundedText;
import org.apache.shenyu.common.metrics.AiFallbackFacts;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.plugin.ai.proxy.enhanced.admission.AiConcurrencyAdmission;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.event.AiProxyAttemptEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiAttemptIdentity;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiAttemptTracer;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiObservationSupport;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiUpstreamBodyObserver;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration.AiAttemptOutcome;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration.AiAttemptOutcome.Decision;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration.AiAttemptPlan;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning.AiPreparedExchange;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransport;
import reactor.core.publisher.Mono;
import reactor.core.publisher.SignalType;

import java.util.Map;
import java.util.Objects;

/**
 * Executes one observed upstream attempt.
 */
public final class AiAttemptExecutor {

    private final AiProxyTransport transport;

    private final AiAttemptTracer tracer;

    private final AiConcurrencyAdmission admission;

    public AiAttemptExecutor(final AiProxyTransport transport) {
        this(transport, AiAttemptTracer.noop());
    }

    public AiAttemptExecutor(final AiProxyTransport transport, final AiAttemptTracer tracer) {
        this(transport, tracer, null);
    }

    public AiAttemptExecutor(final AiProxyTransport transport, final AiAttemptTracer tracer, final AiConcurrencyAdmission admission) {
        this.admission = admission;
        this.transport = Objects.requireNonNull(transport, "transport must not be null");
        this.tracer = AiAttemptTracer.safe(tracer);
    }

    public Mono<AiAttemptOutcome> execute(final AiExecutionState.AttemptLifecycle lifecycle,
                                   final AiAttemptPlan plan, final int attemptIndex,
                                   final AiAttemptResponseHandler responseHandler) {
        return execute(lifecycle, plan.prepared(), attemptIndex, plan.phase(), plan.fallbackFacts(), responseHandler);
    }

    /**
     * Execute an attempt that starts no fallback transition.
     *
     * <p>The fallback facts stay absent, so a caller that does not observe the transition
     * yet keeps working against the executor.</p>
     *
     * @param lifecycle the attempt lifecycle
     * @param prepared provider-ready exchange for this attempt
     * @param attemptIndex the one-based attempt sequence
     * @param phase primary, fallback or repair execution phase
     * @param responseHandler the response handler
     * @return the outcome of the attempt
     */
    public Mono<AiAttemptOutcome> execute(final AiExecutionState.AttemptLifecycle lifecycle,
                                   final AiPreparedExchange prepared, final int attemptIndex,
                                   final AiProxyAttemptEvent.Phase phase,
                                   final AiAttemptResponseHandler responseHandler) {
        return execute(lifecycle, prepared, attemptIndex, phase, null, responseHandler);
    }

    private Mono<AiAttemptOutcome> execute(final AiExecutionState.AttemptLifecycle lifecycle,
                                   final AiPreparedExchange prepared, final int attemptIndex,
                                   final AiProxyAttemptEvent.Phase phase,
                                   final AiFallbackFacts fallbackFacts,
                                   final AiAttemptResponseHandler responseHandler) {
        Objects.requireNonNull(responseHandler, "responseHandler must not be null");
        Mono<AiAttemptOutcome> attempt = Mono.deferContextual(view -> {
            prepared.checkPromptModel(view.getOrDefault(AiPromptRequestFacts.EXCHANGE_ATTRIBUTE, null));
            // The request is checked before the attempt is registered. A provider builds the
            // upstream request through a public extension point, so it can reach the transport
            // with a request the transport cannot send, and the transport can refuse it on its
            // own limits. Either refusal happens before anything is sent, so it must not leave
            // an attempt behind.
            //
            // The refusal is reported as an outcome rather than as an error signal. A refusal
            // that leaves an attempt behind is a transport failure that happened after the
            // attempt started; a refusal that leaves no attempt behind never started one, so
            // the retry policy must not see it. Reporting it as an error would let the
            // orchestrator classify it, and a transport that reports a retryable kind would
            // then be asked again and again while the upstream request count stayed zero.
            //
            // The check runs before the attempt is registered and before the span is started,
            // so a refused request leaves neither an attempt record nor a span behind.
            try {
                transport.precheck(prepared.request());
            } catch (RuntimeException refused) {
                return Mono.just(new AiAttemptOutcome.Transition(Decision.PROPAGATE_ERROR, refused, Map.of()));
            }
            if (Objects.nonNull(lifecycle.routedCall())) {
                if (lifecycle.requestDeadline().expired()) {
                    return Mono.error(lifecycle.requestDeadline().timeoutException());
                }
                lifecycle.routedCall().verifyDispatch(prepared);
            }
            AgentRequestContext actual = lifecycle.observation().getContext()
                    .withTarget(prepared.selectedModel(), prepared.operation().name(), null);
            AgentRequestContext target = Objects.isNull(lifecycle.routedCall()) ? actual : lifecycle.routedCall().describe(actual);
            // The attempt is admitted against the shared request deadline, so the remaining
            // budget at this moment belongs to this attempt and is published before the
            // attempt starts.
            lifecycle.observation().admissionRemaining(
                    lifecycle.requestDeadline().remainingBudgetMillis());
            AiRequestObservation.Attempt observation = lifecycle.observation().startAttempt(
                    target, attemptKind(phase, attemptIndex), new AiAttemptRoute(prepared.providerName(), prepared.clientProtocol(),
                            prepared.targetProtocol(), observedModel(prepared.requestedModel()), observedModel(prepared.selectedModel())), prepared.stream());
            observation.fallbackFacts(fallbackFacts);
            // The span covers the whole upstream exchange, so it starts with the attempt and ends
            // where the attempt ends: when the upstream body was consumed.
            AiAttemptTracer.Trace trace = tracer.start(new AiAttemptIdentity(target, observation.number(),
                    observation.kind(), observation.route(), prepared.stream()), view);
            return executeTransport(prepared)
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
        // Queue before starting the attempt and span. Recheck routed grants after waiting.
        return Objects.isNull(admission) ? attempt : admission.withPermit(
                admission.acquireTarget(prepared.authorizedModel(), lifecycle.requestDeadline().deadlineNanos()), attempt);
    }

    private Mono<AiUpstreamResponse> executeTransport(final AiPreparedExchange prepared) {
        try {
            return transport.execute(prepared.request());
        } catch (RuntimeException failure) {
            // Finish the attempt and trace even if the transport fails before returning a publisher.
            return Mono.error(failure);
        }
    }

    private Mono<AiAttemptOutcome> handleResponse(final AiUpstreamResponse response,
                                                  final AiPreparedExchange prepared,
                                                  final AiRequestObservation.Attempt observation,
                                                  final AiAttemptResponseHandler responseHandler) {
        observation.status(response.getStatusCode());
        AiUpstreamResponse observed = AiUpstreamBodyObserver.observe(response, observation);
        AiUpstreamResponse inspected = prepared.upstreamResponseInspector()
                .inspect(observed, observation, prepared.stream());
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
        return AiBoundedText.observedModel(model);
    }

}
