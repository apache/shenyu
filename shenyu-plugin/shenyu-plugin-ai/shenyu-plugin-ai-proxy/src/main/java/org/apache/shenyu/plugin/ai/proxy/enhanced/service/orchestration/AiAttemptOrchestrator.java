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

package org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration;

import org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration.AiAttemptOutcome.Decision;

import org.apache.shenyu.common.metrics.AiBoundedText;
import org.apache.shenyu.common.metrics.AiFallbackFacts;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.common.metrics.AiStreamCompletion;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiContentCompliance;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.ShenyuAiRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.event.AiProxyAttemptEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.execution.AiAttemptExecutor;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.execution.AiExecutionState;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.execution.AiResponseConsumer;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.failure.AiUpstreamStatusException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning.AiExchangePlanner;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning.AiPreparedExchange;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.structured.AiStructuredOutputAttempt;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.structured.AiStructuredOutputDecision;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.structured.AiStructuredOutputEvaluator;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiTransportException;
import reactor.core.publisher.Mono;

import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;

/**
 * Orchestrates primary, retry, fallback and repair transitions for one logical AI request.
 */
public final class AiAttemptOrchestrator {

    private static final int MINIMUM_ERROR_STATUS = 400;

    private static final AiProxyRetryPolicy RETRY_POLICY = new AiProxyRetryPolicy();

    private final AiExchangePlanner exchangePlanner;

    private final AiAttemptExecutor attemptExecutor;

    private final AiRetrySettings retrySettings;

    private final AiAttemptEventEmitter eventEmitter;

    private final AiStructuredOutputEvaluator structuredOutputEvaluator = new AiStructuredOutputEvaluator();

    private final AiResponseConsumer responseConsumer = new AiResponseConsumer();

    private final AiStatusOutcomeResolver statusOutcomeResolver;

    public AiAttemptOrchestrator(final AiExchangePlanner exchangePlanner,
                          final AiAttemptExecutor attemptExecutor,
                          final AiRetrySettings retrySettings,
                          final AiAttemptEventEmitter eventEmitter,
                          final AiStatusOutcomeResolver statusOutcomeResolver) {
        this.exchangePlanner = Objects.requireNonNull(exchangePlanner, "exchangePlanner must not be null");
        this.attemptExecutor = Objects.requireNonNull(attemptExecutor, "attemptExecutor must not be null");
        this.retrySettings = Objects.requireNonNull(retrySettings, "retrySettings must not be null");
        this.eventEmitter = Objects.requireNonNull(eventEmitter, "eventEmitter must not be null");
        this.statusOutcomeResolver = Objects.requireNonNull(
                statusOutcomeResolver, "statusOutcomeResolver must not be null");
    }

    public Mono<Void> execute(final AiExecutionState execution, final AiPreparedExchange primary,
                       final Optional<AiCommonConfig> fallback) {
        int maxRetries = retrySettings.maxRetries(primary.stream());
        Optional<AiAttemptPlan.FallbackPlan> fallbackPlan = fallback.map(config -> new AiAttemptPlan.FallbackPlan(
                config, exchangePlanner.providerDeclaredReplaySafe(config, primary.operation())));
        return attempt(new AiAttemptPlan(execution, primary, fallbackPlan,
                new AiAttemptPlan.RetryBudget(maxRetries, maxRetries), AiProxyAttemptEvent.Phase.PRIMARY, null), null);
    }

    private Mono<Void> attempt(final AiAttemptPlan plan, final AttemptPosition previous) {
        return Mono.defer(() -> {
            AiExecutionState.AttemptLifecycle lifecycle = plan.execution().lifecycle();
            // The backoff may finish after the shared deadline even if it fit when scheduled.
            if (lifecycle.requestDeadline().expired()) {
                if (Objects.nonNull(previous)) {
                    eventEmitter.emit(lifecycle.invocationId(), previous.index(), previous.phase(),
                            AiProxyAttemptEvent.Reason.REQUEST_DEADLINE_EXCEEDED, null);
                }
                return Mono.error(new AiProxyException(AiProxyException.Kind.TRANSPORT,
                        "AI proxy request deadline exceeded before attempt", null));
            }
            int currentAttempt = lifecycle.nextAttemptIndex();
            return attemptExecutor.execute(lifecycle, plan, currentAttempt,
                            (response, observation) -> handleResponse(response, plan, currentAttempt, observation))
                    .onErrorResume(error -> classifyFailure(error, plan, currentAttempt))
                    .flatMap(outcome -> applyOutcome(outcome, plan, currentAttempt));
        });
    }

    private Mono<AiAttemptOutcome> handleResponse(final AiUpstreamResponse response, final AiAttemptPlan plan,
                                                  final int currentAttempt,
                                                  final AiRequestObservation.Attempt observation) {
        return Mono.defer(() -> {
            if (response.getStatusCode() >= MINIMUM_ERROR_STATUS) {
                return statusOutcomeResolver.resolve(response, plan, currentAttempt);
            }
            AiUpstreamResponse adapted = plan.prepared().clientResponseAdapter().adapt(response);
            return handleSuccessfulResponse(adapted, plan, currentAttempt, observation);
        });
    }

    private Mono<AiAttemptOutcome> handleSuccessfulResponse(final AiUpstreamResponse response,
                                                            final AiAttemptPlan plan,
                                                            final int currentAttempt,
                                                            final AiRequestObservation.Attempt observation) {
        AiExecutionState execution = plan.execution();
        if (!structuredOutputEnforced(plan)) {
            return completeResponse(response, plan, currentAttempt, observation);
        }
        AiStructuredOutputAttempt.Phase phase = plan.phase() == AiProxyAttemptEvent.Phase.REPAIR
                ? AiStructuredOutputAttempt.Phase.REPAIR : AiStructuredOutputAttempt.Phase.INITIAL;
        AiStructuredOutputAttempt attempt = new AiStructuredOutputAttempt(
                execution.request().structuredOutput(), execution.request().payload().body(), phase);
        return structuredOutputEvaluator.evaluate(response, attempt)
                .flatMap(decision -> applyStructuredOutputDecision(decision, plan, currentAttempt, observation));
    }

    private boolean structuredOutputEnforced(final AiAttemptPlan plan) {
        if (!plan.execution().request().structuredOutput().policy().isActive() || plan.prepared().stream()) {
            return false;
        }
        return OpenAiChat.NAME.equals(plan.prepared().clientProtocol())
                && plan.prepared().operation() == ShenyuAiRequest.Operation.CHAT_COMPLETION;
    }

    private Mono<AiAttemptOutcome> applyStructuredOutputDecision(final AiStructuredOutputDecision decision,
                                                                 final AiAttemptPlan plan,
                                                                 final int currentAttempt,
                                                                 final AiRequestObservation.Attempt observation) {
        if (decision instanceof AiStructuredOutputDecision.Accepted accepted) {
            if (accepted.compliance() == AiContentCompliance.VALID
                    && plan.phase() != AiProxyAttemptEvent.Phase.REPAIR) {
                eventEmitter.emit(plan.execution().lifecycle().invocationId(), currentAttempt, plan.phase(),
                        AiProxyAttemptEvent.Reason.CONTENT_VALIDATED, null);
            }
            return completeResponse(accepted.response(), plan, currentAttempt, observation);
        }
        if (decision instanceof AiStructuredOutputDecision.RepairRequired repair) {
            return Mono.just(new AiAttemptOutcome.Repair(repair.requestBody()));
        }
        AiStructuredOutputDecision.Rejected rejected = (AiStructuredOutputDecision.Rejected) decision;
        AiProxyAttemptEvent.Reason reason = plan.phase() == AiProxyAttemptEvent.Phase.REPAIR
                ? AiProxyAttemptEvent.Reason.CONTENT_REPAIR_FAILED
                : AiProxyAttemptEvent.Reason.CONTENT_REJECTED;
        eventEmitter.emit(plan.execution().lifecycle().invocationId(), currentAttempt, plan.phase(), reason, null);
        return Mono.error(rejected.failure());
    }

    private Mono<AiAttemptOutcome> completeResponse(final AiUpstreamResponse response,
                                                    final AiAttemptPlan plan,
                                                    final int currentAttempt,
                                                    final AiRequestObservation.Attempt observation) {
        return consume(response, plan.execution())
                .doOnSuccess(ignored -> emitCompletion(plan, currentAttempt, observation))
                .thenReturn(new AiAttemptOutcome.Completed());
    }

    private Mono<Void> startRepair(final AiAttemptPlan plan, final String repairBody, final int currentAttempt) {
        return Mono.defer(() -> {
            AiExecutionState execution = plan.execution();
            if (execution.lifecycle().requestDeadline().expired()) {
                eventEmitter.emit(execution.lifecycle().invocationId(), currentAttempt, plan.phase(),
                        AiProxyAttemptEvent.Reason.REQUEST_DEADLINE_EXCEEDED, null);
                return Mono.error(new AiProxyException(AiProxyException.Kind.TRANSPORT,
                        "AI proxy request deadline exceeded before repair", null));
            }
            AiPreparedExchange repairPrepared = exchangePlanner.prepare(
                    repairBody, execution.request().activeUpstream().current());
            eventEmitter.emit(execution.lifecycle().invocationId(), currentAttempt, plan.phase(),
                    AiProxyAttemptEvent.Reason.CONTENT_REPAIR, null);
            return attempt(plan.forRepair(repairPrepared), new AttemptPosition(currentAttempt, plan.phase()))
                    .onErrorMap(error -> error instanceof AiTransportException || error instanceof AiUpstreamStatusException
                            ? new AiProxyException(AiProxyException.Kind.TRANSPORT, "AI repair generation failed", error)
                            : error);
        });
    }

    private Mono<Void> consume(final AiUpstreamResponse response, final AiExecutionState execution) {
        return responseConsumer.consume(
                response, execution.response().consumer(), execution.response().emitted());
    }

    private void emitCompletion(final AiAttemptPlan plan, final int currentAttempt,
                                final AiRequestObservation.Attempt observation) {
        AiProxyAttemptEvent.Reason reason = plan.prepared().stream()
                && observation.streamCompletion().evidence() != AiStreamCompletion.Evidence.UPSTREAM_MARKER
                ? AiProxyAttemptEvent.Reason.STREAM_COMPLETION_UNCONFIRMED
                : AiProxyAttemptEvent.Reason.COMPLETED;
        eventEmitter.emit(plan.execution().lifecycle().invocationId(), currentAttempt, plan.phase(), reason, null);
    }

    private Mono<AiAttemptOutcome> classifyFailure(final Throwable error, final AiAttemptPlan plan,
                                                   final int currentAttempt) {
        return Mono.defer(() -> {
            if (plan.phase() == AiProxyAttemptEvent.Phase.REPAIR) {
                return Mono.error(error);
            }
            if (plan.execution().response().emitted().get()) {
                eventEmitter.emit(plan.execution().lifecycle().invocationId(), currentAttempt, plan.phase(),
                        AiProxyAttemptEvent.Reason.OUTPUT_COMMITTED, null);
                return Mono.just(new AiAttemptOutcome.Transition(
                        Decision.PROPAGATE_ERROR, error, Map.of()));
            }
            if (error instanceof AiTransportException transportException) {
                return classifyTransportFailure(transportException, plan, currentAttempt);
            }
            return Mono.error(error);
        });
    }

    private Mono<AiAttemptOutcome> classifyTransportFailure(final AiTransportException error,
                                                             final AiAttemptPlan plan,
                                                             final int currentAttempt) {
        Optional<AiAttemptPlan.FallbackPlan> fallback = plan.availableFallback();
        Decision decision = RETRY_POLICY.decideTransport(
                new AiProxyRetryPolicy.FailureContext(
                        error.getKind(), null, Map.of(), plan.availableRetries(),
                        fallback.isPresent(), plan.prepared().conservativeReplaySafe(),
                        plan.prepared().operation(), retrySettings,
                        plan.prepared().providerDeclaredReplaySafe(), fallback.map(AiAttemptPlan.FallbackPlan::providerDeclaredReplaySafe).orElse(false)));
        if (decision == Decision.PROPAGATE_ERROR) {
            eventEmitter.emit(plan.execution().lifecycle().invocationId(), currentAttempt, plan.phase(),
                    AiProxyAttemptEvent.Reason.NON_RETRYABLE_TRANSPORT, null);
        }
        return Mono.just(new AiAttemptOutcome.Transition(decision, error, Map.of()));
    }

    private Mono<Void> applyOutcome(final AiAttemptOutcome outcome, final AiAttemptPlan plan,
                                    final int currentAttempt) {
        if (outcome instanceof AiAttemptOutcome.Completed) {
            return Mono.empty();
        }
        if (outcome instanceof AiAttemptOutcome.Repair repair) {
            return startRepair(plan, repair.requestBody(), currentAttempt);
        }
        AiAttemptOutcome.Transition transition = (AiAttemptOutcome.Transition) outcome;
        if (transition.decision() == Decision.RETRY) {
            return retry(transition.failure(), plan, currentAttempt, transition.responseHeaders());
        }
        if (transition.decision() == Decision.FALLBACK) {
            return fallback(transition.failure(), plan, currentAttempt, transition.responseHeaders());
        }
        return Mono.error(transition.failure());
    }

    private Mono<Void> retry(final Throwable error, final AiAttemptPlan plan, final int currentAttempt,
                             final Map<String, List<String>> responseHeaders) {
        return Mono.defer(() -> {
            final Duration retryAfter = AiProxyRetryPolicy.retryAfter(responseHeaders, retrySettings);
            if (AiProxyRetryPolicy.hasRetryAfter(responseHeaders)
                    && !retrySettings.acceptsRetryAfter(retryAfter)) {
                eventEmitter.emit(plan.execution().lifecycle().invocationId(), currentAttempt, plan.phase(),
                        AiProxyAttemptEvent.Reason.REPLAY_BLOCKED, null);
                return Mono.error(error);
            }
            Duration delay = retrySettings.retryDelay(
                    plan.prepared().stream(), plan.retryBudget().retryIndex(), System.nanoTime());
            if (Objects.nonNull(retryAfter) && retryAfter.compareTo(delay) > 0) {
                delay = retryAfter;
            }
            Duration remaining = plan.execution().lifecycle().requestDeadline().remaining();
            if (remaining.isNegative() || remaining.isZero() || delay.compareTo(remaining) >= 0) {
                eventEmitter.emit(plan.execution().lifecycle().invocationId(), currentAttempt, plan.phase(),
                        AiProxyAttemptEvent.Reason.REQUEST_DEADLINE_EXCEEDED, retryAfter);
                return Mono.error(new AiProxyException(AiProxyException.Kind.TRANSPORT,
                        "AI proxy request deadline exceeded before retry", error));
            }
            eventEmitter.emit(plan.execution().lifecycle().invocationId(), currentAttempt, plan.phase(),
                    error instanceof AiTransportException
                            ? AiProxyAttemptEvent.Reason.RETRY_TRANSPORT : AiProxyAttemptEvent.Reason.RETRY_STATUS,
                    retryAfter);
            return Mono.delay(delay).then(attempt(plan.nextRetry(), new AttemptPosition(currentAttempt, plan.phase())));
        });
    }

    private Mono<Void> fallback(final Throwable error, final AiAttemptPlan plan, final int currentAttempt,
                                final Map<String, List<String>> responseHeaders) {
        return Mono.defer(() -> {
            Duration remaining = plan.execution().lifecycle().requestDeadline().remaining();
            if (remaining.isNegative() || remaining.isZero()) {
                eventEmitter.emit(plan.execution().lifecycle().invocationId(), currentAttempt, plan.phase(),
                        AiProxyAttemptEvent.Reason.REQUEST_DEADLINE_EXCEEDED,
                        AiProxyRetryPolicy.retryAfter(responseHeaders, retrySettings));
                return Mono.error(new AiProxyException(AiProxyException.Kind.TRANSPORT,
                        "AI proxy request deadline exceeded before fallback", error));
            }
            eventEmitter.emit(plan.execution().lifecycle().invocationId(), currentAttempt, plan.phase(), fallbackReason(error),
                    AiProxyRetryPolicy.retryAfter(responseHeaders, retrySettings));
            AiCommonConfig fallbackConfig = Objects.isNull(plan.execution().lifecycle().routedCall())
                    ? plan.fallback().orElseThrow().config() : plan.execution().lifecycle().routedCall().beginFallback(plan.prepared().operation());
            plan.execution().request().activeUpstream().select(fallbackConfig);
            AiExecutionState.RequestPayload payload = plan.execution().request().payload();
            AiPreparedExchange fallbackExchange = exchangePlanner.prepare(payload.body(), payload.parsed(), fallbackConfig);
            return attempt(plan.forFallback(fallbackExchange, fallbackFacts(error, plan.prepared(), fallbackExchange)),
                    new AttemptPosition(currentAttempt, plan.phase()));
        });
    }

    /**
     * The facts of the fallback transition the next attempt starts. They are built only once the
     * fallback target has been prepared, so a suppressed or prepared-but-not-started fallback
     * leaves them absent.
     *
     * @param error failure that triggered the fallback
     * @param failed prepared exchange of the attempt that failed
     * @param fallback prepared exchange of the fallback attempt
     * @return facts of the transition
     */
    private static AiFallbackFacts fallbackFacts(final Throwable error, final AiPreparedExchange failed,
                                                 final AiPreparedExchange fallback) {
        return new AiFallbackFacts(failed.providerName(), observedModel(failed.selectedModel()),
                fallback.providerName(), observedModel(fallback.selectedModel()), sharedFallbackReason(error));
    }

    /**
     * Map the plugin's fallback classification onto the shared, bounded reason.
     *
     * @param error failure that triggered the fallback
     * @return bounded shared reason
     */
    private static AiFallbackFacts.Reason sharedFallbackReason(final Throwable error) {
        return AiFallbackFacts.Reason.classify(error instanceof AiTransportException,
                error instanceof AiUpstreamStatusException statusFailure && statusFailure.credentialFailure());
    }

    /**
     * Keep only bounded model text; an unusable model stays absent rather than fabricated.
     *
     * @param model model text
     * @return bounded model, or null
     */
    private static String observedModel(final String model) {
        return AiBoundedText.observedModel(model);
    }

    private static AiProxyAttemptEvent.Reason fallbackReason(final Throwable error) {
        final AiFallbackFacts.Reason shared = sharedFallbackReason(error);
        switch (shared) {
            case UPSTREAM_TRANSPORT:
                return AiProxyAttemptEvent.Reason.FALLBACK_TRANSPORT;
            case CREDENTIAL_FAILURE:
                return AiProxyAttemptEvent.Reason.FALLBACK_CREDENTIAL;
            default:
                return AiProxyAttemptEvent.Reason.FALLBACK_STATUS;
        }
    }

    private record AttemptPosition(int index, AiProxyAttemptEvent.Phase phase) {
    }
}
