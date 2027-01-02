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

package org.apache.shenyu.plugin.ai.proxy.enhanced.service;


import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.node.ObjectNode;
import org.apache.shenyu.common.ai.AiPromptRequestFacts;
import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.proxy.enhanced.admission.AiConcurrencyAdmission;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiExactResponseCache;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiModelTargetCredentials;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.routing.AiProtocolRouteResolver;
import org.apache.shenyu.plugin.ai.proxy.enhanced.routing.AiRoutedCall;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.event.AiProxyAttemptListener;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.execution.AiAttemptExecutor;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.execution.AiCallObservationScope;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.execution.AiExecutionState;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.failure.AiStatusFailureClassifier;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiAttemptTracer;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration.AiAttemptEventEmitter;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration.AiAttemptOrchestrator;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration.AiExecutionCoordinator;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration.AiExecutionRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration.AiRetrySettings;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration.AiStatusOutcomeResolver;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning.AiExchangePlanner;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning.AiPreparedExchange;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransport;
import org.springframework.core.io.buffer.DataBuffer;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.util.Objects;
import java.util.Optional;
import java.util.function.Function;

/**
 * Entry point for planning and executing reactive AI proxy exchanges.
 *
 * <p>Request flow: client protocol decoding, native-protocol routing or conversion,
 * target protocol preparation, provider adaptation, then transport execution.
 * Response flow: raw target-protocol inspection, provider adaptation, optional
 * reverse conversion, then client protocol encoding and response consumption.</p>
 *
 * <p>The Engine composes focused collaborators for observation, caching and
 * primary/retry/fallback lifetimes. Protocol and provider extensions register
 * through their factories without changing this flow. Start with OpenAiResponses
 * and OpenAi for native extension implementations, and OpenAiChat for stream framing.</p>
 */
public final class AiProxyEngine {

    private final AiExchangePlanner exchangePlanner;

    private final AiExecutionCoordinator executionCoordinator;

    private final AiCallObservationScope observationScope;

    private final AiPassthroughExecutor passthroughExecutor;

    private AiProxyEngine(final Builder builder) {
        this.exchangePlanner = new AiExchangePlanner(
                builder.protocols, builder.providers, builder.routeResolver);
        AiAttemptExecutor attemptExecutor = new AiAttemptExecutor(builder.transport, builder.tracer, builder.admission);
        AiRetrySettings retrySettings = new AiRetrySettings(builder.retryProperties);
        this.passthroughExecutor = new AiPassthroughExecutor(builder.transport, builder.retryProperties, retrySettings, builder.tracer);
        AiAttemptEventEmitter eventEmitter = new AiAttemptEventEmitter(builder.attemptListener);
        AiStatusFailureClassifier statusFailureClassifier = new AiStatusFailureClassifier(
                builder.retryProperties.getCredentialFailureFallback(), builder.protocols);
        AiStatusOutcomeResolver statusOutcomeResolver = new AiStatusOutcomeResolver(
                retrySettings, statusFailureClassifier, eventEmitter);
        AiAttemptOrchestrator attemptOrchestrator = new AiAttemptOrchestrator(
                exchangePlanner, attemptExecutor, retrySettings, eventEmitter, statusOutcomeResolver);
        this.executionCoordinator = new AiExecutionCoordinator(
                attemptOrchestrator, builder.retryProperties, builder.responseCache, builder.admission);
        this.observationScope = new AiCallObservationScope(builder.observer);
    }

    /**
     * Create a builder from the required extension points.
     *
     * @param protocols protocol registry
     * @param providers provider registry
     * @param routeResolver protocol routing resolver
     * @param transport upstream transport
     * @return engine builder with default optional policies
     */
    public static Builder builder(final AiProxyProtocolFactory protocols, final AiProxyProviderFactory providers,
                                  final AiProtocolRouteResolver routeResolver, final AiProxyTransport transport) {
        return new Builder(protocols, providers, routeResolver, transport);
    }

    /**
     * Stream a native upload, retry eligible rate limits, and own the final downstream write.
     * @param request trusted destination and end-to-end client headers
     * @param upload original inbound body
     * @param protocol client protocol identified without consuming the upload
     * @param observation logical invocation
     * @param writer downstream response consumer
     * @return completion of the exchange
     */
    public Mono<Void> forwardNative(final AiUpstreamRequest request, final Flux<DataBuffer> upload, final String protocol,
                                    final AiRequestObservation observation, final Function<AiUpstreamResponse, Mono<Void>> writer) {
        return passthroughExecutor.forwardNative(request, upload, protocol, observation, writer);
    }

    /**
     * Execute and consume a complete exchange with retry and fallback before body emission.
     * Keeping the consumer inside this scope preserves upstream lifetime and backpressure.
     *
     * @param requestBody original client request
     * @param primaryConfig resolved primary configuration
     * @param fallbackConfig resolved fallback configuration
     * @param responseConsumer response boundary consuming the reactive body once
     * @return completion or a classified failure
     */
    public Mono<Void> execute(final String requestBody,
                              final AiCommonConfig primaryConfig,
                              final Optional<AiCommonConfig> fallbackConfig,
                              final Function<AiUpstreamResponse, Mono<Void>> responseConsumer) {
        return execute(requestBody, null, primaryConfig, fallbackConfig, responseConsumer);
    }

    /**
     * Execute an exchange using a subscription-local snapshot for primary and fallback planning.
     *
     * @param requestBody original client request
     * @param parsedPayload caller-owned request tree copied at subscription, or null to parse the body
     * @param primaryConfig resolved primary configuration
     * @param fallbackConfig resolved fallback configuration
     * @param responseConsumer response boundary consuming the reactive body once
     * @return completion or a classified failure
     */
    public Mono<Void> execute(final String requestBody, final JsonNode parsedPayload, final AiCommonConfig primaryConfig,
                              final Optional<AiCommonConfig> fallbackConfig,
                              final Function<AiUpstreamResponse, Mono<Void>> responseConsumer) {
        return observationScope.observe(responseConsumer, observedConsumer -> Mono.defer(() -> {
            AiCommonConfig resolvedPrimary = new AiCommonConfig(primaryConfig);
            ObjectNode payload = exchangePlanner.requestPayload(requestBody, parsedPayload);
            AiPreparedExchange primary = exchangePlanner.prepare(requestBody, payload, resolvedPrimary);
            AiExecutionRequest executionRequest = new AiExecutionRequest(
                    new AiExecutionState.RequestPayload(requestBody, payload), resolvedPrimary, primary, fallbackConfig);
            return executionCoordinator.execute(executionRequest, observedConsumer);
        }));
    }

    /**
     * Execute a virtual-model invocation under one captured policy and the existing attempt budget.
     * @param body incoming model alias and unmodified payload
     * @param config generation defaults
     * @param snapshot verified selector generation
     * @param prompt registry admission facts from the matching namespace, or null
     * @param consumer downstream write boundary
     * @return completion of the owned response stream
     */
    public Mono<Void> executeRouted(final String body, final AiCommonConfig config, final AiModelTargetCredentials snapshot, final AiPromptRequestFacts prompt,
                                    final Function<AiUpstreamResponse, Mono<Void>> consumer) {
        return Mono.deferContextual(view -> Mono.using(snapshot::retain, admitted -> Mono.using(
                () -> exchangePlanner.route(body, config, admitted, view.getOrDefault(AgentRequestContext.REACTOR_KEY, null), prompt),
                call -> execute(body, call.primary(), Optional.empty(), consumer).contextWrite(context -> context.put(AiRoutedCall.class, call)),
                AiRoutedCall::close), AiModelTargetCredentials::release));
    }

    /**
     * Decode and adapt a request without opening an HTTP connection.
     *
     * @param requestBody original client body
     * @param config resolved configuration
     * @return upstream request
     */
    public AiUpstreamRequest buildRequest(final String requestBody, final AiCommonConfig config) {
        return exchangePlanner.prepare(requestBody, config).request();
    }

    /**
     * Incrementally configures optional engine policies without exposing execution assembly types.
     */
    public static final class Builder {

        private final AiProxyProtocolFactory protocols;

        private final AiProxyProviderFactory providers;

        private final AiProtocolRouteResolver routeResolver;

        private final AiProxyTransport transport;

        private AiProxyRetryProperties retryProperties = new AiProxyRetryProperties();

        private AiCallObserver observer;

        private AiProxyAttemptListener attemptListener = event -> {
        };

        private AiExactResponseCache responseCache;

        private AiConcurrencyAdmission admission;

        private AiAttemptTracer tracer = AiAttemptTracer.noop();

        private Builder(final AiProxyProtocolFactory protocols, final AiProxyProviderFactory providers,
                        final AiProtocolRouteResolver routeResolver, final AiProxyTransport transport) {
            this.protocols = Objects.requireNonNull(protocols, "protocols must not be null");
            this.providers = Objects.requireNonNull(providers, "providers must not be null");
            this.routeResolver = Objects.requireNonNull(routeResolver, "routeResolver must not be null");
            this.transport = Objects.requireNonNull(transport, "transport must not be null");
        }

        /**
         * Configure retry, replay and shared-deadline policies.
         *
         * @param retryProperties retry policies
         * @return this builder
         */
        public Builder retryProperties(final AiProxyRetryProperties retryProperties) {
            this.retryProperties = Objects.requireNonNull(retryProperties, "retryProperties must not be null");
            return this;
        }

        /**
         * Configure the optional logical-call observer.
         *
         * @param observer logical-call observer, or null to disable standalone observation export
         * @return this builder
         */
        public Builder observer(final AiCallObserver observer) {
            this.observer = observer;
            return this;
        }

        /**
         * Configure attempt lifecycle events.
         *
         * @param attemptListener attempt listener
         * @return this builder
         */
        public Builder attemptListener(final AiProxyAttemptListener attemptListener) {
            this.attemptListener = Objects.requireNonNull(attemptListener, "attemptListener must not be null");
            return this;
        }

        /**
         * Configure the optional exact response cache.
         *
         * @param responseCache exact response cache, or null to disable caching
         * @return this builder
         */
        public Builder responseCache(final AiExactResponseCache responseCache) {
            this.responseCache = responseCache;
            return this;
        }

        /**
         * Attach the opt-in concurrency admission (#8254).
         *
         * @param admission the admission component, or null to disable
         * @return builder
         */
        public Builder admission(final AiConcurrencyAdmission admission) {
            this.admission = admission;
            return this;
        }

        /**
         * Configure the optional attempt tracer.
         *
         * @param tracer attempt tracer, or null to create no span at all
         * @return this builder
         */
        public Builder tracer(final AiAttemptTracer tracer) {
            this.tracer = AiAttemptTracer.orNoop(tracer);
            return this;
        }

        /**
         * Assemble an engine while keeping its execution graph private.
         *
         * @return configured engine
         */
        public AiProxyEngine build() {
            return new AiProxyEngine(this);
        }
    }

}
