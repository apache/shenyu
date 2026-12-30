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

package org.apache.shenyu.springboot.starter.plugin.ai.proxy;

import io.opentelemetry.api.OpenTelemetry;
import io.opentelemetry.api.trace.Tracer;
import org.apache.shenyu.common.audit.AgentInvocationAuditBridge;
import org.apache.shenyu.common.audit.AgentInvocationAuditObserver;

import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AiTerminalEvent;
import org.apache.shenyu.plugin.ai.common.evaluation.AiEvaluationSink;
import org.apache.shenyu.plugin.ai.common.evaluation.LoggingAiEvaluationSink;
import org.apache.shenyu.plugin.ai.proxy.enhanced.AiProxyPlugin;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiExactResponseCache;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiResponseCacheProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiResponseCacheScopeResolver;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.semantic.AiSemanticCacheProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.semantic.AiSemanticIndex;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.semantic.AiSemanticResponseCache;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.semantic.DefaultAiSemanticResponseCache;
import org.apache.shenyu.plugin.ai.proxy.enhanced.conversion.AiProtocolConverter;
import org.apache.shenyu.plugin.ai.proxy.enhanced.conversion.AiProtocolConverterFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.conversion.ConnectResponsesToChatConverter;
import org.apache.shenyu.plugin.ai.proxy.enhanced.embedding.AiEmbeddingProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.embedding.AiEmbeddingProvider;
import org.apache.shenyu.plugin.ai.proxy.enhanced.embedding.OpenAiCompatibleEmbeddingProvider;
import org.apache.shenyu.plugin.ai.proxy.enhanced.evaluation.AiEvaluationExporter;
import org.apache.shenyu.plugin.ai.proxy.enhanced.evaluation.AiEvaluationProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.evaluation.AiEvaluationSampleManager;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiProxyPluginHandler;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiSelectorCredentials;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiStreamRetirement;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocol;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiStreamCompletionProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.routing.AiProtocolRouteResolver;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AnthropicMessages;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiResponses;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProvider;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAi;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAiProviderOptions;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAiCompatible;
import org.apache.shenyu.plugin.ai.proxy.enhanced.admission.AiConcurrencyAdmission;
import org.apache.shenyu.plugin.ai.proxy.enhanced.admission.AiConcurrencyAdmissionProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyEngine;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyRetryProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.config.AiProxyConfigService;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.event.AiProxyAttemptListener;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiAttemptTracer;
import org.apache.shenyu.plugin.ai.proxy.enhanced.subscriber.CommonAiProxyApiKeyDataSubscriber;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransport;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransportProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.NettyAiProxyTransport;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.credential.OutboundCredentialProvider;
import org.apache.shenyu.plugin.base.credential.MountedOutboundCredentialProvider;
import org.apache.shenyu.sync.data.api.AiProxyApiKeyDataSubscriber;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.beans.factory.annotation.Qualifier;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.boot.autoconfigure.condition.ConditionalOnBean;
import org.springframework.boot.autoconfigure.condition.ConditionalOnClass;
import org.springframework.boot.autoconfigure.condition.ConditionalOnMissingBean;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.boot.context.properties.ConfigurationProperties;
import org.springframework.boot.convert.DurationStyle;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.core.env.Environment;
import org.springframework.http.client.reactive.ReactorClientHttpConnector;
import org.springframework.web.reactive.function.client.WebClient;

import java.nio.file.Path;
import java.util.List;
import java.util.Objects;

/**
 * The type ai proxy plugin configuration.
 */
@Configuration
@ConditionalOnProperty(
        value = {"shenyu.plugins.ai.proxy.enabled"},
        havingValue = "true",
        matchIfMissing = true)
public class AiProxyPluginConfiguration {

    /**
     * The property that opts the AI Proxy attempt tracing in.
     */
    private static final String TRACING_ENABLED_PROPERTY = "shenyu.plugins.ai.proxy.tracing.enabled";

    /**
     * Bind the explicit Chat SSE completion policy; compatibility remains the default.
     * @return completion properties
     */
    @Bean
    @ConfigurationProperties(prefix = "shenyu.ai.proxy.stream-completion")
    public AiStreamCompletionProperties aiStreamCompletionProperties() {
        return new AiStreamCompletionProperties();
    }

    /**
     * Track pending and streaming calls across configuration changes for this gateway.
     *
     * @param grace maximum time for a replaced stream to finish
     * @param maxSessions maximum number of tracked calls
     * @return the gateway's stream registry
     */
    @Bean(destroyMethod = "close")
    @ConditionalOnProperty(name = "shenyu.plugins.ai.proxy.stream-retirement.enabled", havingValue = "true")
    public AiStreamRetirement aiStreamRetirement(
            @Value("${shenyu.plugins.ai.proxy.stream-retirement.grace:30s}") final String grace,
            @Value("${shenyu.plugins.ai.proxy.stream-retirement.max-sessions:1024}") final int maxSessions) {
        return new AiStreamRetirement(DurationStyle.detectAndParse(grace), maxSessions);
    }

    /**
     * Ai proxy plugin.
     *
     * @param aiProxyConfigService the aiProxyConfigService
     * @param aiProxyEngine        the aiProxyEngine
     * @param aiProxyPluginHandler the aiProxyPluginHandler
     * @param observers optional application terminal sink
     * @param auditors optional unified audit sink
     * @param cacheProperties exact response cache properties
     * @param scopeResolvers optional application-owned cache authorization adapter
     * @param evaluationManagers optional gateway evaluation manager
     * @return the shenyu plugin
     */
    @Bean
    public ShenyuPlugin aiProxyPlugin(
            final AiProxyConfigService aiProxyConfigService,
            final AiProxyEngine aiProxyEngine,
            final AiProxyPluginHandler aiProxyPluginHandler, final ObjectProvider<AiCallObserver> observers,
            final ObjectProvider<AgentInvocationAuditObserver> auditors,
            final AiResponseCacheProperties cacheProperties, final ObjectProvider<AiResponseCacheScopeResolver> scopeResolvers,
            final ObjectProvider<AiEvaluationSampleManager> evaluationManagers) {
        return new AiProxyPlugin(
                aiProxyConfigService,
                aiProxyEngine,
                aiProxyPluginHandler, AgentInvocationAuditBridge.ai(observer(observers, evaluationManagers), auditors.getIfAvailable()),
                cacheProperties.isEnabled() ? scopeResolvers.getIfAvailable() : null);
    }

    /**
     * Ai proxy plugin handler.
     *
     * @param providerFactory registered providers
     * @param protocolFactory registered protocols
     * @param credentials optional generation owner
     * @param retirement optional stream registry
     * @return the shenyu plugin handler
     */
    @Bean("aiProxyPluginHandler")
    public AiProxyPluginHandler configuredAiProxyPluginHandler(final AiProxyProviderFactory providerFactory, final AiProxyProtocolFactory protocolFactory,
                                                               final ObjectProvider<AiSelectorCredentials> credentials,
                                                               final ObjectProvider<AiStreamRetirement> retirement) {
        return new AiProxyPluginHandler(providerFactory, protocolFactory, credentials.getIfAvailable(), retirement.getIfAvailable());
    }

    /**
     * Create a handler without a deployment credential source for existing direct callers.
     * @param providerFactory registered providers
     * @param protocolFactory registered protocols
     * @return handler using inline credentials
     */
    public AiProxyPluginHandler aiProxyPluginHandler(final AiProxyProviderFactory providerFactory, final AiProxyProtocolFactory protocolFactory) {
        return new AiProxyPluginHandler(providerFactory, protocolFactory);
    }

    /**
     * Read an explicitly configured operator mount on the credential worker.
     * @param directory deployment-owned mount
     * @return source for managed outbound AI credentials
     */
    @Bean
    @ConditionalOnProperty("shenyu.plugins.ai.proxy.credential-directory")
    @ConditionalOnMissingBean(OutboundCredentialProvider.class)
    public OutboundCredentialProvider aiMountedCredentials(@Value("${shenyu.plugins.ai.proxy.credential-directory}") final String directory) {
        return new MountedOutboundCredentialProvider(Path.of(directory));
    }

    /**
     * Own AI credential preparation and retirement when a deployment supplies a source.
     * @param provider mounted or application-owned credential source
     * @return selector-scoped generations
     */
    @Bean(destroyMethod = "close")
    @ConditionalOnBean(OutboundCredentialProvider.class)
    @ConditionalOnMissingBean
    public AiSelectorCredentials aiSelectorCredentials(final OutboundCredentialProvider provider) {
        return new AiSelectorCredentials(provider);
    }

    @Bean
    public AiProxyConfigService aiProxyConfigService(final AiProxyPluginHandler aiProxyPluginHandler) {
        return new AiProxyConfigService(aiProxyPluginHandler);
    }

    /**
     * Ai proxy api key data subscriber.
     *
     * @param retirement optional stream registry
     * @return the subscriber
     */
    @Bean
    public AiProxyApiKeyDataSubscriber aiProxyApiKeyDataSubscriber(final ObjectProvider<AiStreamRetirement> retirement) {
        return new CommonAiProxyApiKeyDataSubscriber(retirement.getIfAvailable());
    }

    /**
     * Opt-in concurrency admission properties, bound from
     * {@code shenyu.plugins.ai.proxy.admission.*} (#8254).
     *
     * @return the bound properties
     */
    @Bean
    @ConfigurationProperties("shenyu.plugins.ai.proxy.admission")
    public AiConcurrencyAdmissionProperties aiConcurrencyAdmissionProperties() {
        return new AiConcurrencyAdmissionProperties();
    }

    /**
     * Opt-in concurrency admission (#8254): created only when
     * {@code shenyu.plugins.ai.proxy.admission.enabled=true}; the bounds fail fast at
     * construction when misconfigured.
     *
     * @param properties the bound admission properties
     * @return the admission component
     */
    @Bean
    @ConditionalOnProperty(prefix = "shenyu.plugins.ai.proxy.admission", name = "enabled", havingValue = "true")
    public AiConcurrencyAdmission aiConcurrencyAdmission(final AiConcurrencyAdmissionProperties properties) {
        return new AiConcurrencyAdmission(properties);
    }

    /**
     * Ai proxy engine.
     *
     * @param aiProxyProtocolFactory protocol factory
     * @param aiProxyProviderFactory provider factory
     * @param aiProtocolRouteResolver protocol route resolver
     * @param aiProxyTransport       transport
     * @param observers optional application terminal sink
     * @param retryProperties        retry properties
     * @param attemptListener        optional attempt listener
     * @param responseCache          optional exact response cache
     * @param admission             optional concurrency admission
     * @param tracers               optional attempt tracer
     * @param environment            environment carrying the tracing opt-in
     * @param evaluationManagers     optional gateway evaluation manager
     * @return the AI proxy engine
     */
    @Bean
    public AiProxyEngine aiProxyEngine(final AiProxyProtocolFactory aiProxyProtocolFactory,
                                       final AiProxyProviderFactory aiProxyProviderFactory,
                                       final AiProtocolRouteResolver aiProtocolRouteResolver,
                                       final AiProxyTransport aiProxyTransport,
                                       final ObjectProvider<AiCallObserver> observers,
                                       final AiProxyRetryProperties retryProperties,
                                       final ObjectProvider<AiProxyAttemptListener> attemptListener,
                                       final ObjectProvider<AiExactResponseCache> responseCache,
                                       final ObjectProvider<AiConcurrencyAdmission> admission,
                                       final ObjectProvider<AiAttemptTracer> tracers,
                                       final Environment environment,
                                       final ObjectProvider<AiEvaluationSampleManager> evaluationManagers) {
        return AiProxyEngine.builder(aiProxyProtocolFactory, aiProxyProviderFactory,
                        aiProtocolRouteResolver, aiProxyTransport)
                .retryProperties(retryProperties)
                .observer(observer(observers, evaluationManagers))
                .attemptListener(attemptListener.getIfAvailable(() -> event -> {
                }))
                .responseCache(responseCache.getIfAvailable())
                .admission(admission.getIfAvailable())
                .tracer(tracer(tracers, environment))
                .build();
    }

    /**
     * Resolve the attempt tracer, refusing an enabled tracing without a tracer.
     *
     * <p>The check lives here and not in the tracing configuration, because that configuration is
     * skipped when the optional OpenTelemetry API is absent. Without the check an enabled
     * tracing would silently produce no span instead of reporting the missing tracer.</p>
     *
     * @param provider the available tracers
     * @param environment the environment carrying the tracing opt-in
     * @return the tracer, or null when tracing is not enabled
     */
    private AiAttemptTracer tracer(final ObjectProvider<AiAttemptTracer> provider, final Environment environment) {
        final AiAttemptTracer tracer = provider.getIfAvailable();
        if (Objects.nonNull(tracer)) {
            return tracer;
        }
        if (environment.getProperty(TRACING_ENABLED_PROPERTY, Boolean.class, Boolean.FALSE)) {
            throw new IllegalStateException("Enabled AI proxy tracing requires application OpenTelemetry, "
                    + "tracingTracer, or a custom AiAttemptTracer");
        }
        return null;
    }

    AiCallObserver observer(final ObjectProvider<AiCallObserver> provider,
                            final ObjectProvider<AiEvaluationSampleManager> evaluationManagers) {
        AiCallObserver application = AiCallObserver.select(provider.stream().toList());
        AiEvaluationSampleManager evaluation = evaluationManagers.getIfAvailable();
        AiCallObserver evaluationSink = Objects.isNull(evaluation) ? null : evaluation::record;
        if (Objects.isNull(application)) {
            return evaluationSink;
        }
        if (Objects.isNull(evaluationSink)) {
            return application;
        }
        // the application sink stays unambiguous; the gateway's own evaluation
        // manager is an additional internal observer, not a second application sink.
        // The manager is not an AiCallObserver bean, so it cannot leak into the
        // application candidates or into other ObjectProvider<AiCallObserver> consumers.
        return new AiCallObserver() {
            @Override
            public void record(final AiTerminalEvent event) {
                application.record(event);
                evaluationSink.record(event);
            }

            @Override
            public void recordAttempt(final AiAttemptEvent event) {
                application.recordAttempt(event);
            }
        };
    }

    /**
     * Responses-to-Chat protocol converter.
     *
     * @return the Responses-to-Chat protocol converter
     */
    @Bean
    @ConditionalOnMissingBean
    public ConnectResponsesToChatConverter connectResponsesToChatConverter() {
        return new ConnectResponsesToChatConverter();
    }

    /**
     * AI protocol converter factory.
     *
     * @param converters protocol converters
     * @return the AI protocol converter factory
     */
    @Bean
    @ConditionalOnMissingBean
    public AiProtocolConverterFactory aiProtocolConverterFactory(final List<AiProtocolConverter> converters) {
        return new AiProtocolConverterFactory(converters);
    }

    /**
     * AI protocol route resolver.
     *
     * @param converterFactory protocol converter factory
     * @return the AI protocol route resolver
     */
    @Bean
    @ConditionalOnMissingBean
    public AiProtocolRouteResolver aiProtocolRouteResolver(final AiProtocolConverterFactory converterFactory) {
        return new AiProtocolRouteResolver(converterFactory);
    }

    /**
     * OpenAI chat protocol.
     *
     * @return the OpenAI chat protocol
     */
    @Bean
    public OpenAiChat openAiChat() {
        return new OpenAiChat(aiStreamCompletionProperties().getMode());
    }

    /**
     * Native OpenAI Responses protocol; routing selects conversion for Chat-only upstreams.
     *
     * @return the OpenAI Responses protocol
     */
    @Bean
    public OpenAiResponses openAiResponses() {
        return new OpenAiResponses();
    }

    /**
     * Explicit opt-in native Anthropic protocol, selected by selector protocol configuration.
     * @return Messages protocol
     */
    @Bean
    @ConditionalOnProperty(value = "shenyu.plugins.ai.proxy.anthropic.enabled", havingValue = "true")
    public AnthropicMessages anthropicMessages() {
        return new AnthropicMessages();
    }

    /**
     * Reuse the existing provider profile without introducing a second client or credential channel.
     * @return native Anthropic provider
     */
    @Bean
    @ConditionalOnProperty(value = "shenyu.plugins.ai.proxy.anthropic.enabled", havingValue = "true")
    public AiProxyProvider anthropicProvider() {
        return new OpenAiCompatible("anthropic", OpenAiProviderOptions.anthropicMessages());
    }

    /**
     * Ai proxy protocol factory.
     *
     * @param protocols protocols
     * @return the AI proxy protocol factory
     */
    @Bean
    public AiProxyProtocolFactory aiProxyProtocolFactory(final List<AiProxyProtocol> protocols) {
        return new AiProxyProtocolFactory(protocols);
    }

    /**
     * OpenAI provider.
     *
     * @return the OpenAI provider
     */
    @Bean(name = "openai")
    public OpenAi openAi() {
        return new OpenAi();
    }

    /**
     * Ai proxy provider factory.
     *
     * @param providers providers
     * @return the AI proxy provider factory
     */
    @Bean
    public AiProxyProviderFactory aiProxyProviderFactory(final List<AiProxyProvider> providers) {
        return new AiProxyProviderFactory(providers);
    }

    /**
     * Shared Reactor Netty resources for the default AI proxy transport.
     *
     * @param properties AI proxy transport properties
     * @return shared AI proxy HTTP client resources
     */
    @Bean(destroyMethod = "close")
    @ConditionalOnMissingBean({AiProxyTransport.class, AiProxyHttpClientResources.class})
    public AiProxyHttpClientResources aiProxyHttpClientResources(
            final AiProxyTransportProperties properties) {
        return new AiProxyHttpClientResources(properties);
    }

    /**
     * Default AI proxy transport.
     *
     * @param resources shared AI proxy HTTP client resources
     * @param properties AI proxy transport properties
     * @return AI proxy transport
     */
    @Bean
    @ConditionalOnMissingBean(AiProxyTransport.class)
    public AiProxyTransport aiProxyTransport(
            final AiProxyHttpClientResources resources,
            final AiProxyTransportProperties properties) {
        return new NettyAiProxyTransport(resources.getHttpClient(), properties);
    }

    /**
     * Create the generic OpenAI-compatible provider profile.
     *
     * @return provider profile
     */
    @Bean
    public OpenAiCompatible openAiCompatibleProvider() {
        return new OpenAiCompatible("OpenAICompatible");
    }

    /**
     * Create the DeepSeek compatible provider profile.
     *
     * @return provider profile
     */
    @Bean
    public OpenAiCompatible deepSeekProvider() {
        return new OpenAiCompatible("DeepSeek", OpenAiProviderOptions.deepSeek());
    }

    /**
     * Create the ALiYun compatible provider profile.
     *
     * @return provider profile
     */
    @Bean
    public OpenAiCompatible aLiYunProvider() {
        return new OpenAiCompatible("ALiYun");
    }

    /**
     * Create the OpenAPI compatible provider profile.
     *
     * @return provider profile
     */
    @Bean
    public OpenAiCompatible openAPIProvider() {
        return new OpenAiCompatible("OpenAPI");
    }

    /**
     * Create the Moonshot compatible provider profile.
     *
     * @return provider profile
     */
    @Bean
    public OpenAiCompatible moonshotProvider() {
        return new OpenAiCompatible("Moonshot");
    }

    /**
     * AI proxy transport properties.
     *
     * @return AI proxy transport properties
     */
    @Bean
    @ConfigurationProperties(prefix = "shenyu.plugins.ai.proxy.transport")
    public AiProxyTransportProperties aiProxyTransportProperties() {
        return new AiProxyTransportProperties();
    }

    /**
     * Startup limits for the opt-in exact response cache.
     * @return cache properties
     */
    @Bean
    @ConfigurationProperties(prefix = "shenyu.plugins.ai.proxy.response-cache")
    public AiResponseCacheProperties aiResponseCacheProperties() {
        return new AiResponseCacheProperties();
    }

    /**
     * Create a local cache only when explicitly enabled.
     * @param properties startup cache limits
     * @param semanticCache optional semantic lookup adapter
     * @return bounded cache, cleared when the application context closes
     */
    @Bean(destroyMethod = "invalidateAll")
    @ConditionalOnProperty(name = "shenyu.plugins.ai.proxy.response-cache.enabled", havingValue = "true")
    public AiExactResponseCache aiExactResponseCache(final AiResponseCacheProperties properties,
                                                     final ObjectProvider<AiSemanticResponseCache> semanticCache) {
        return new AiExactResponseCache(properties, semanticCache.getIfAvailable());
    }

    /**
     * Startup configuration for the opt-in embedding provider.
     *
     * @return embedding properties
     */
    @Bean
    @ConfigurationProperties(prefix = "shenyu.plugins.ai.proxy.embedding")
    public AiEmbeddingProperties aiEmbeddingProperties() {
        return new AiEmbeddingProperties();
    }

    /**
     * Create the OpenAI-compatible embedding provider only when explicitly enabled
     * and no contributor-provided provider exists.
     *
     * @param properties embedding properties
     * @param resources shared AI proxy HTTP client resources, when available
     * @return embedding provider
     */
    @Bean
    @ConditionalOnMissingBean(AiEmbeddingProvider.class)
    @ConditionalOnProperty(name = "shenyu.plugins.ai.proxy.embedding.enabled", havingValue = "true")
    public AiEmbeddingProvider aiEmbeddingProvider(final AiEmbeddingProperties properties,
                                                   final ObjectProvider<AiProxyHttpClientResources> resources) {
        WebClient.Builder builder = WebClient.builder();
        AiProxyHttpClientResources shared = resources.getIfAvailable();
        if (Objects.nonNull(shared)) {
            builder.clientConnector(new ReactorClientHttpConnector(shared.getHttpClient()));
        }
        return new OpenAiCompatibleEmbeddingProvider(builder.build(), properties);
    }

    /**
     * Startup configuration for the opt-in semantic response cache.
     *
     * @return semantic cache properties
     */
    @Bean
    @ConfigurationProperties(prefix = "shenyu.plugins.ai.proxy.semantic-cache")
    public AiSemanticCacheProperties aiSemanticCacheProperties() {
        return new AiSemanticCacheProperties();
    }

    /**
     * Create the bounded semantic index only when explicitly enabled.
     *
     * @param properties semantic cache properties
     * @return bounded semantic index
     */
    @Bean(destroyMethod = "invalidateAll")
    @ConditionalOnProperty(name = {"shenyu.plugins.ai.proxy.semantic-cache.enabled",
            "shenyu.plugins.ai.proxy.response-cache.enabled"}, havingValue = "true")
    public AiSemanticIndex aiSemanticIndex(final AiSemanticCacheProperties properties) {
        return new AiSemanticIndex(properties);
    }

    /**
     * Create the semantic lookup adapter when both semantic matching and an embedding provider are enabled.
     *
     * @param embeddingProvider embedding provider
     * @param index bounded semantic index
     * @param properties semantic cache properties
     * @return semantic response cache
     */
    @Bean
    @ConditionalOnProperty(name = {"shenyu.plugins.ai.proxy.semantic-cache.enabled",
            "shenyu.plugins.ai.proxy.response-cache.enabled"}, havingValue = "true")
    @ConditionalOnBean(AiEmbeddingProvider.class)
    public AiSemanticResponseCache aiSemanticResponseCache(final AiEmbeddingProvider embeddingProvider,
                                                           final AiSemanticIndex index,
                                                           final AiSemanticCacheProperties properties) {
        return new DefaultAiSemanticResponseCache(embeddingProvider, index, properties);
    }

    /**
     * AI proxy retry properties.
     *
     * @return AI proxy retry properties
     */
    @Bean
    @ConfigurationProperties(prefix = "shenyu.plugins.ai.proxy.retry")
    public AiProxyRetryProperties aiProxyRetryProperties() {
        return new AiProxyRetryProperties();
    }

    /**
     * Default evaluation export sink; an application-owned sink replaces it.
     *
     * @return evaluation export sink
     */
    @Bean
    @ConditionalOnMissingBean(AiEvaluationSink.class)
    public AiEvaluationSink aiEvaluationSink() {
        return new LoggingAiEvaluationSink();
    }

    /**
     * AI evaluation properties.
     *
     * @return AI evaluation properties
     */
    @Bean
    @ConfigurationProperties(prefix = "shenyu.plugins.ai.evaluation")
    public AiEvaluationProperties aiEvaluationProperties() {
        return new AiEvaluationProperties();
    }

    /**
     * Bounded asynchronous evaluation exporter; only started with the feature.
     *
     * @param properties evaluation properties
     * @param sink       export sink
     * @return evaluation exporter
     */
    @Bean(destroyMethod = "close")
    @ConditionalOnProperty(prefix = "shenyu.plugins.ai.evaluation", name = "enabled", havingValue = "true")
    public AiEvaluationExporter aiEvaluationExporter(final AiEvaluationProperties properties, final AiEvaluationSink sink) {
        return new AiEvaluationExporter(properties.getQueueCapacity(), properties.getBatchSize(), sink);
    }

    /**
     * Opt-in evaluation sample manager; only started with the feature.
     *
     * @param aiProxyPluginHandler selector handle cache
     * @param properties           evaluation properties
     * @param exporter             evaluation exporter
     * @return evaluation sample manager
     */
    @Bean
    @ConditionalOnProperty(prefix = "shenyu.plugins.ai.evaluation", name = "enabled", havingValue = "true")
    public AiEvaluationSampleManager aiEvaluationSampleManager(final AiProxyPluginHandler aiProxyPluginHandler,
                                                               final AiEvaluationProperties properties,
                                                               final AiEvaluationExporter exporter) {
        return new AiEvaluationSampleManager(aiProxyPluginHandler, properties, exporter);
    }

    /**
     * The attempt tracer of the AI Proxy, enabled when the deployment traces the gateway.
     *
     * <p>Only the OpenTelemetry API is used here. The SDK, its exporters and their lifecycle
     * belong to the application, exactly as for the other traced plugins of the gateway.</p>
     */
    @Configuration(proxyBeanMethods = false)
    @ConditionalOnClass(OpenTelemetry.class)
    @ConditionalOnProperty(value = TRACING_ENABLED_PROPERTY, havingValue = "true")
    static class TracingConfiguration {

        /**
         * Use the explicitly supplied application telemetry, never a second SDK or global singleton.
         *
         * @param telemetry optional application-owned telemetry, which takes precedence
         * @param gatewayTracer optional tracer owned by the ShenYu tracing starter
         * @return the attempt tracer
         */
        @Bean
        @ConditionalOnMissingBean(AiAttemptTracer.class)
        AiAttemptTracer aiAttemptTracer(final ObjectProvider<OpenTelemetry> telemetry,
                                       @Qualifier("tracingTracer") final ObjectProvider<Tracer> gatewayTracer) {
            final OpenTelemetry application = telemetry.getIfAvailable();
            if (Objects.nonNull(application)) {
                return new OpenTelemetryAiAttemptTracer(application);
            }
            final Tracer shared = gatewayTracer.getIfAvailable();
            if (Objects.isNull(shared)) {
                throw new IllegalStateException("Enabled AI proxy tracing requires application OpenTelemetry, "
                        + "tracingTracer, or a custom AiAttemptTracer");
            }
            return new OpenTelemetryAiAttemptTracer(shared);
        }
    }
}
