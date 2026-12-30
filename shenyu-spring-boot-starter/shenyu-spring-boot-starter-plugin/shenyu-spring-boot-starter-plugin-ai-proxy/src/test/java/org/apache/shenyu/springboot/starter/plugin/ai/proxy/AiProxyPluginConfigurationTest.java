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

import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.AiProxyHandle;
import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AiCallOutcome;
import org.apache.shenyu.common.metrics.AiTerminalEvent;
import org.apache.shenyu.common.metrics.AiUsage;
import org.apache.shenyu.plugin.ai.common.evaluation.AiEvaluationExportRecord;
import org.apache.shenyu.plugin.ai.common.evaluation.AiEvaluationSink;
import org.apache.shenyu.plugin.ai.proxy.enhanced.evaluation.AiEvaluationSampleManager;
import org.apache.shenyu.plugin.ai.common.spring.ai.registry.AiModelFactoryRegistry;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiProxyPluginHandler;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiStreamRetirement;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.config.AiProxyConfigService;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProvider;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAiCompatible;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAiProviderOptions;
import org.apache.shenyu.plugin.ai.proxy.enhanced.AiProxyPlugin;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiExactResponseCache;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiResponseCacheProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiResponseCacheScopeResolver;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.semantic.AiSemanticCacheProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.semantic.AiSemanticFailureMode;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.semantic.AiSemanticIndex;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.semantic.AiSemanticResponseCache;
import org.apache.shenyu.plugin.ai.proxy.enhanced.conversion.AiProtocolConverterFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.conversion.ConnectResponsesToChatConverter;
import org.apache.shenyu.plugin.ai.proxy.enhanced.embedding.AiEmbeddingProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.embedding.AiEmbeddingProvider;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocol;
import org.apache.shenyu.plugin.ai.proxy.enhanced.routing.AiProtocolRouteResolver;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiStreamCompletionProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiResponses;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyEngine;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyRetryProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.ShenyuAiRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransport;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransportProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.NettyAiProxyTransport;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiSelectorCredentials;
import org.apache.shenyu.plugin.api.credential.OutboundCredentialProvider;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.autoconfigure.context.ConfigurationPropertiesAutoConfiguration;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Flux;

import java.time.Duration;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Auto-configuration for the migrated execution path, provider profiles and transport properties.
 */
class AiProxyPluginConfigurationTest {

    private final ApplicationContextRunner contextRunner = new ApplicationContextRunner()
            .withConfiguration(AutoConfigurations.of(
                    ConfigurationPropertiesAutoConfiguration.class,
                    AiProxyPluginConfiguration.class));

    @Test
    void streamRetirementIsOptInAndUsesTheGatewayRegistry() {
        contextRunner.run(context -> org.assertj.core.api.Assertions.assertThat(context).doesNotHaveBean(AiStreamRetirement.class));
        String prefix = "shenyu.plugins.ai.proxy.stream-retirement.";
        ApplicationContextRunner enabled = contextRunner.withPropertyValues(prefix + "enabled=true");
        enabled.run(context -> {
            org.assertj.core.api.Assertions.assertThat(context).hasSingleBean(AiStreamRetirement.class);
            assertSame(context.getBean(AiStreamRetirement.class), context.getBean(AiProxyPluginHandler.class).getStreamRetirement());
        });
        enabled.withPropertyValues(prefix + "grace=0s", prefix + "max-sessions=1")
                .run(context -> org.assertj.core.api.Assertions.assertThat(context).hasSingleBean(AiStreamRetirement.class));
        for (String invalid : List.of("grace=-1ms", "grace=10000000000s", "max-sessions=0")) {
            enabled.withPropertyValues(prefix + invalid).run(context -> org.assertj.core.api.Assertions.assertThat(context).hasFailed());
        }
    }

    @Test
    void createsOnlyOptedInManagedCredentialResources(final @TempDir Path directory) {
        contextRunner.run(context -> org.assertj.core.api.Assertions.assertThat(context)
                .doesNotHaveBean(OutboundCredentialProvider.class).doesNotHaveBean(AiSelectorCredentials.class));
        contextRunner.withPropertyValues("shenyu.plugins.ai.proxy.credential-directory=" + directory).run(context ->
                org.assertj.core.api.Assertions.assertThat(context).hasSingleBean(OutboundCredentialProvider.class).hasSingleBean(AiSelectorCredentials.class));
        contextRunner.withBean(OutboundCredentialProvider.class, () -> target -> {
            throw new IllegalStateException("no test source mounted");
        }).run(context -> org.assertj.core.api.Assertions.assertThat(context).hasSingleBean(AiSelectorCredentials.class));
    }

    @Test
    void exactResponseCacheIsDisabledByDefaultAndBindsExplicitLimits() {
        contextRunner.run(context -> {
            org.assertj.core.api.Assertions.assertThat(context).hasNotFailed().doesNotHaveBean(AiExactResponseCache.class);
            assertFalse(context.getBean(AiResponseCacheProperties.class).isEnabled());
        });
        contextRunner.withPropertyValues("shenyu.plugins.ai.proxy.response-cache.enabled=true",
                "shenyu.plugins.ai.proxy.response-cache.ttl-seconds=30",
                "shenyu.plugins.ai.proxy.response-cache.max-request-bytes=4096",
                "shenyu.plugins.ai.proxy.response-cache.max-entry-bytes=8192",
                "shenyu.plugins.ai.proxy.response-cache.max-weight-bytes=65536",
                "shenyu.plugins.ai.proxy.response-cache.max-concurrent-fills=2").run(context -> {
                    org.assertj.core.api.Assertions.assertThat(context).hasNotFailed().hasSingleBean(AiExactResponseCache.class);
                    AiResponseCacheProperties properties = context.getBean(AiResponseCacheProperties.class);
                    assertEquals(30, properties.getTtlSeconds());
                    assertEquals(4096, properties.getMaxRequestBytes());
                    assertEquals(8192, properties.getMaxEntryBytes());
                    assertEquals(65536, properties.getMaxWeightBytes());
                    assertEquals(2, properties.getMaxConcurrentFills());
                });
    }

    @Test
    void embeddingProviderIsOptedInAndBindsExplicitIdentity() {
        contextRunner.run(context -> {
            org.assertj.core.api.Assertions.assertThat(context).hasNotFailed()
                    .doesNotHaveBean(AiEmbeddingProvider.class);
            assertFalse(context.getBean(AiEmbeddingProperties.class).isEnabled());
        });
        contextRunner.withPropertyValues("shenyu.plugins.ai.proxy.embedding.enabled=true",
                "shenyu.plugins.ai.proxy.embedding.endpoint=https://embedding.example.com/v1/embeddings",
                "shenyu.plugins.ai.proxy.embedding.model=test-model",
                "shenyu.plugins.ai.proxy.embedding.model-version=2026-01",
                "shenyu.plugins.ai.proxy.embedding.timeout-millis=1500",
                "shenyu.plugins.ai.proxy.embedding.max-input-chars=100",
                "shenyu.plugins.ai.proxy.embedding.max-dimensions=8").run(context -> {
                    org.assertj.core.api.Assertions.assertThat(context).hasNotFailed()
                            .hasSingleBean(AiEmbeddingProvider.class);
                    AiEmbeddingProperties properties = context.getBean(AiEmbeddingProperties.class);
                    assertEquals("https://embedding.example.com/v1/embeddings", properties.getEndpoint());
                    assertEquals("test-model", properties.getModel());
                    assertEquals("2026-01", properties.getModelVersion());
                    assertEquals(1_500L, properties.getTimeoutMillis());
                    assertEquals(100, properties.getMaxInputChars());
                    assertEquals(8, properties.getMaxDimensions());
                });
    }

    @Test
    void customEmbeddingProviderIsKept() {
        AiEmbeddingProvider custom = mock(AiEmbeddingProvider.class);
        contextRunner.withPropertyValues("shenyu.plugins.ai.proxy.embedding.enabled=true")
                .withBean(AiEmbeddingProvider.class, () -> custom)
                .run(context -> {
                    org.assertj.core.api.Assertions.assertThat(context).hasNotFailed()
                            .hasSingleBean(AiEmbeddingProvider.class);
                    assertSame(custom, context.getBean(AiEmbeddingProvider.class));
                });
    }

    @Test
    void semanticCacheIsOptedInAndRequiresExactCacheAndEmbeddingProvider() {
        contextRunner.run(context -> {
            org.assertj.core.api.Assertions.assertThat(context).hasNotFailed()
                    .doesNotHaveBean(AiSemanticIndex.class)
                    .doesNotHaveBean(AiSemanticResponseCache.class);
            assertFalse(context.getBean(AiSemanticCacheProperties.class).isEnabled());
        });
        contextRunner.withPropertyValues("shenyu.plugins.ai.proxy.semantic-cache.enabled=true",
                        "shenyu.plugins.ai.proxy.embedding.enabled=true")
                .run(context -> {
                    org.assertj.core.api.Assertions.assertThat(context).hasNotFailed()
                            .doesNotHaveBean(AiSemanticIndex.class)
                            .doesNotHaveBean(AiSemanticResponseCache.class);
                    AiSemanticCacheProperties properties = context.getBean(AiSemanticCacheProperties.class);
                    assertEquals(0.95D, properties.getSimilarityThreshold(), 0.0001D);
                    assertEquals(500L, properties.getLookupTimeoutMillis());
                });
        contextRunner.withPropertyValues("shenyu.plugins.ai.proxy.semantic-cache.enabled=true",
                        "shenyu.plugins.ai.proxy.response-cache.enabled=true")
                .run(context -> org.assertj.core.api.Assertions.assertThat(context).hasNotFailed()
                        .hasSingleBean(AiSemanticIndex.class)
                        .doesNotHaveBean(AiSemanticResponseCache.class));
        contextRunner.withPropertyValues("shenyu.plugins.ai.proxy.semantic-cache.enabled=true",
                        "shenyu.plugins.ai.proxy.response-cache.enabled=true",
                        "shenyu.plugins.ai.proxy.semantic-cache.similarity-threshold=0.97",
                        "shenyu.plugins.ai.proxy.semantic-cache.knowledge-revision=rev-2",
                        "shenyu.plugins.ai.proxy.semantic-cache.failure-mode=FAIL_REQUEST",
                        "shenyu.plugins.ai.proxy.embedding.enabled=true")
                .run(context -> {
                    org.assertj.core.api.Assertions.assertThat(context).hasNotFailed()
                            .hasSingleBean(AiSemanticResponseCache.class);
                    AiSemanticCacheProperties properties = context.getBean(AiSemanticCacheProperties.class);
                    assertEquals(0.97D, properties.getSimilarityThreshold(), 0.0001D);
                    assertEquals("rev-2", properties.getKnowledgeRevision());
                    assertEquals(AiSemanticFailureMode.FAIL_REQUEST, properties.getFailureMode());
                });
    }

    @Test
    void invalidCacheLimitsFailStartup() {
        for (String setting : List.of("ttl-seconds=0", "ttl-seconds=86401", "max-request-bytes=-1", "max-entry-bytes=0",
                "max-weight-bytes=-1", "max-concurrent-fills=0")) {
            contextRunner.withPropertyValues("shenyu.plugins.ai.proxy.response-cache.enabled=true",
                    "shenyu.plugins.ai.proxy.response-cache." + setting)
                    .run(context -> org.assertj.core.api.Assertions.assertThat(context).hasFailed());
        }
    }

    @Test
    void enabledCacheRejectsAmbiguousScopeResolvers() {
        AiResponseCacheScopeResolver first = (exchange, selector, rule) -> Mono.empty();
        AiResponseCacheScopeResolver second = (exchange, selector, rule) -> Mono.empty();
        contextRunner.withPropertyValues("shenyu.plugins.ai.proxy.response-cache.enabled=true")
                .withBean("firstScope", AiResponseCacheScopeResolver.class, () -> first)
                .run(context -> org.assertj.core.api.Assertions.assertThat(context).hasNotFailed());
        contextRunner.withPropertyValues("shenyu.plugins.ai.proxy.response-cache.enabled=true")
                .withBean("firstScope", AiResponseCacheScopeResolver.class, () -> first)
                .withBean("secondScope", AiResponseCacheScopeResolver.class, () -> second)
                .run(context -> org.assertj.core.api.Assertions.assertThat(context).hasFailed());
    }

    @Test
    void acceptsOneApplicationObserverAndRejectsAmbiguousSinks() {
        final AiCallObserver first = event -> { };
        final AiCallObserver second = event -> { };
        contextRunner.withBean("firstSink", AiCallObserver.class, () -> first)
                .run(context -> org.assertj.core.api.Assertions.assertThat(context).hasNotFailed().hasSingleBean(AiProxyPlugin.class));
        contextRunner.withBean("firstSink", AiCallObserver.class, () -> first).withBean("secondSink", AiCallObserver.class, () -> second)
                .run(context -> org.assertj.core.api.Assertions.assertThat(context).hasFailed());
    }

    @Test
    void evaluationEnabledProducesExactlyOneSamplePerTerminalEvent() {
        final List<AiEvaluationExportRecord> exported = Collections.synchronizedList(new ArrayList<>());
        contextRunner.withPropertyValues("shenyu.plugins.ai.evaluation.enabled=true")
                .withBean(AiEvaluationSink.class, () -> exported::addAll)
                .run(context -> {
                    org.assertj.core.api.Assertions.assertThat(context).hasNotFailed()
                            .hasSingleBean(AiEvaluationSampleManager.class);
                    context.getBean(AiProxyPluginHandler.class).handlerSelector(evaluationSelector("eval-only"));
                    AiCallObserver composed = context.getBean(AiProxyPluginConfiguration.class).observer(
                            context.getBeanProvider(AiCallObserver.class),
                            context.getBeanProvider(AiEvaluationSampleManager.class));

                    composed.record(terminalEvent("eval-only"));

                    await().atMost(5, TimeUnit.SECONDS).during(200, TimeUnit.MILLISECONDS)
                            .until(() -> exported.size() == 1);
                    assertTrue(exported.get(0).payloadJson().contains("\"selectorId\":\"eval-only\""));
                });
    }

    @Test
    void evaluationEnabledKeepsAnApplicationObserverWorking() {
        final AtomicInteger applicationEvents = new AtomicInteger();
        final List<AiEvaluationExportRecord> exported = Collections.synchronizedList(new ArrayList<>());
        contextRunner.withPropertyValues("shenyu.plugins.ai.evaluation.enabled=true")
                .withBean("applicationSink", AiCallObserver.class, () -> event -> applicationEvents.incrementAndGet())
                .withBean(AiEvaluationSink.class, () -> exported::addAll)
                .run(context -> {
                    org.assertj.core.api.Assertions.assertThat(context).hasNotFailed();
                    context.getBean(AiProxyPluginHandler.class).handlerSelector(evaluationSelector("app-and-eval"));
                    AiCallObserver composed = context.getBean(AiProxyPluginConfiguration.class).observer(
                            context.getBeanProvider(AiCallObserver.class),
                            context.getBeanProvider(AiEvaluationSampleManager.class));

                    composed.record(terminalEvent("app-and-eval"));

                    await().atMost(5, TimeUnit.SECONDS).during(200, TimeUnit.MILLISECONDS)
                            .until(() -> exported.size() == 1);
                    assertEquals(1, applicationEvents.get());
                });
    }

    @Test
    void evaluationKeepsCompositeObserverAndAttemptCallbacks() {
        final AtomicInteger logicalEvents = new AtomicInteger();
        final AtomicInteger attemptEvents = new AtomicInteger();
        final AtomicInteger unselectedEvents = new AtomicInteger();
        final List<AiEvaluationExportRecord> exported = Collections.synchronizedList(new ArrayList<>());
        final AiCallObserver.Composite composite = new AiCallObserver.Composite() {
            @Override
            public void record(final AiTerminalEvent event) {
                logicalEvents.incrementAndGet();
            }

            @Override
            public void recordAttempt(final AiAttemptEvent event) {
                attemptEvents.incrementAndGet();
            }
        };
        contextRunner.withPropertyValues("shenyu.plugins.ai.evaluation.enabled=true")
                .withBean("applicationSink", AiCallObserver.class, () -> event -> unselectedEvents.incrementAndGet())
                .withBean("compositeSink", AiCallObserver.class, () -> composite)
                .withBean(AiEvaluationSink.class, () -> exported::addAll)
                .run(context -> {
                    org.assertj.core.api.Assertions.assertThat(context).hasNotFailed();
                    context.getBean(AiProxyPluginHandler.class).handlerSelector(evaluationSelector("composite-and-eval"));
                    AiCallObserver composed = context.getBean(AiProxyPluginConfiguration.class).observer(
                            context.getBeanProvider(AiCallObserver.class), context.getBeanProvider(AiEvaluationSampleManager.class));
                    AiTerminalEvent terminal = terminalEvent("composite-and-eval");
                    composed.recordAttempt(new AiAttemptEvent(terminal.context(), 1, AiAttemptEvent.Kind.PRIMARY,
                            "openai", "chat", false, AiCallOutcome.SUCCESS, 200, 5L, AiUsage.UNKNOWN));
                    composed.record(terminal);

                    await().atMost(5, TimeUnit.SECONDS).during(200, TimeUnit.MILLISECONDS).until(() -> exported.size() == 1);
                    assertEquals(1, logicalEvents.get());
                    assertEquals(1, attemptEvents.get());
                    assertEquals(0, unselectedEvents.get());
                });
    }

    private SelectorData evaluationSelector(final String selectorId) {
        SelectorData selector = new SelectorData();
        selector.setId(selectorId);
        selector.setPluginId("ai-proxy");
        selector.setHandle("{\"evaluation\":{\"enabled\":true,\"sampleRate\":\"1\"}}");
        return selector;
    }

    private AiTerminalEvent terminalEvent(final String selectorId) {
        return new AiTerminalEvent(new AgentRequestContext("req-1", "ai", selectorId, "rule-1"),
                AiCallOutcome.SUCCESS, 200, 5L, 1, AiUsage.UNKNOWN);
    }

    @Test
    void managedAuditCanCoexistWithExistingObserverInAiOnlyDeployment() {
        contextRunner.withConfiguration(AutoConfigurations.of(
                org.apache.shenyu.springboot.starter.agent.audit.AgentInvocationAuditConfiguration.class))
                .withPropertyValues("shenyu.plugins.agent.audit.enabled=true")
                .withBean(AiCallObserver.class, () -> event -> { })
                .run(context -> org.assertj.core.api.Assertions.assertThat(context).hasNotFailed()
                        .hasSingleBean(org.apache.shenyu.common.audit.AgentInvocationAuditObserver.class)
                        .hasSingleBean(AiProxyPlugin.class));
    }

    @Test
    void managedAuditAndResponseCacheCanCoexistWithApplicationAdapters() {
        contextRunner.withConfiguration(AutoConfigurations.of(
                org.apache.shenyu.springboot.starter.agent.audit.AgentInvocationAuditConfiguration.class))
                .withPropertyValues("shenyu.plugins.agent.audit.enabled=true", "shenyu.plugins.ai.proxy.response-cache.enabled=true")
                .withBean(AiCallObserver.class, () -> event -> { })
                .withBean(AiResponseCacheScopeResolver.class, () -> (exchange, selector, rule) -> Mono.empty())
                .run(context -> org.assertj.core.api.Assertions.assertThat(context).hasNotFailed()
                        .hasSingleBean(org.apache.shenyu.common.audit.AgentInvocationAuditObserver.class)
                        .hasSingleBean(AiExactResponseCache.class)
                        .hasSingleBean(AiProxyPlugin.class));
    }

    @Test
    void bindsExplicitStreamCompletionModeAndRejectsUnknownModes() {
        contextRunner.run(context -> assertEquals(AiStreamCompletionProperties.Mode.COMPATIBILITY,
                context.getBean(AiStreamCompletionProperties.class).getMode()));
        contextRunner.withPropertyValues("shenyu.ai.proxy.stream-completion.mode=STRICT").run(context -> {
            assertEquals(AiStreamCompletionProperties.Mode.STRICT, context.getBean(AiStreamCompletionProperties.class).getMode());
            AiUpstreamResponse response = context.getBean(OpenAiChat.class).encodeResponse(new AiUpstreamResponse(200, Map.of(), Flux.empty()), true);
            assertThrows(AiProxyException.class, () -> response.getBody().blockLast(Duration.ofSeconds(5)));
        });
        contextRunner.withPropertyValues("shenyu.ai.proxy.stream-completion.mode=UNRECOGNIZED")
                .run(context -> org.assertj.core.api.Assertions.assertThat(context).hasFailed());
    }

    @Test
    void createsTheMigratedPluginAndAllExistingProviderIdentifiers() {
        new ApplicationContextRunner().withUserConfiguration(AiProxyPluginConfiguration.class).run(context -> {
            org.assertj.core.api.Assertions.assertThat(context).hasNotFailed().hasSingleBean(AiProxyPlugin.class).hasSingleBean(AiProxyEngine.class)
                    .hasSingleBean(AiProtocolConverterFactory.class).hasSingleBean(ConnectResponsesToChatConverter.class)
                    .hasSingleBean(AiProtocolRouteResolver.class)
                    .doesNotHaveBean(AiModelFactoryRegistry.class);
            AiProxyProviderFactory factory = context.getBean(AiProxyProviderFactory.class);
            org.junit.jupiter.api.Assertions.assertTrue(context.getBean(AiProtocolConverterFactory.class)
                    .supports(OpenAiResponses.NAME, OpenAiChat.NAME));
            assertSame(context.getBean(OpenAiResponses.class), context.getBean(AiProxyProtocolFactory.class).getProtocol(OpenAiResponses.NAME));
            AiProxyProvider openAi = factory.getProvider("OpenAI");
            assertEquals("openai", openAi.name());
            org.junit.jupiter.api.Assertions.assertTrue(openAi.supports(OpenAiChat.NAME));
            org.junit.jupiter.api.Assertions.assertTrue(openAi.supports(OpenAiResponses.NAME));
            AiProxyProvider deepSeek = factory.getProvider("DeepSeek");
            assertEquals("deepseek", deepSeek.name().toLowerCase(java.util.Locale.ROOT));
            org.junit.jupiter.api.Assertions.assertTrue(deepSeek.supports(OpenAiChat.NAME));
            org.junit.jupiter.api.Assertions.assertFalse(deepSeek.supports(OpenAiResponses.NAME));
            for (String provider : List.of("ALiYun", "OpenAPI", "Moonshot", "OpenAICompatible")) {
                assertEquals(provider.toLowerCase(java.util.Locale.ROOT), factory.getProvider(provider).name().toLowerCase(java.util.Locale.ROOT));
                org.junit.jupiter.api.Assertions.assertTrue(factory.getProvider(provider).supports(OpenAiChat.NAME));
                org.junit.jupiter.api.Assertions.assertFalse(factory.getProvider(provider).supports(OpenAiResponses.NAME));
            }
        });
    }

    @Test
    void discoversAnotherCompatibleProviderWithoutEngineProtocolOrTransportChanges() {
        OpenAiCompatible provider = new OpenAiCompatible("tenant-profile", OpenAiProviderOptions.generic(null));
        new ApplicationContextRunner().withUserConfiguration(AiProxyPluginConfiguration.class)
                .withBean("tenantProvider", AiProxyProvider.class, () -> provider).run(context -> {
                    org.assertj.core.api.Assertions.assertThat(context).hasNotFailed();
                    assertSame(provider, context.getBean(AiProxyProviderFactory.class).getProvider("TENANT_PROFILE"));
                    AiProxyPluginHandler handler = context.getBean(AiProxyPluginHandler.class);
                    PluginData defaults = new PluginData();
                    defaults.setConfig("{\"provider\":\"TENANT_PROFILE\",\"baseUrl\":\"https://example.org\",\"apiKey\":\"key\"}");
                    handler.handlerPlugin(defaults);
                    AiCommonConfig config = handler.getGlobalConfig();
                    assertEquals("TENANT_PROFILE", config.getProvider());
                    defaults.setConfig("{\"provider\":\"not-registered\"}");
                    handler.handlerPlugin(defaults);
                    assertEquals(config, handler.getGlobalConfig());
                    AiUpstreamRequest request = context.getBean(AiProxyEngine.class).buildRequest("{\"messages\":[{\"role\":\"user\"}]}", config);
                    assertEquals("https://example.org/v1/chat/completions", request.getUri().toString());
                });
    }

    @Test
    void allowsACustomTransportAndHonorsTheEnableFlag() {
        AiProxyTransport custom = request -> Mono.empty();
        new ApplicationContextRunner().withUserConfiguration(AiProxyPluginConfiguration.class).withBean(AiProxyTransport.class, () -> custom).run(context -> {
            org.assertj.core.api.Assertions.assertThat(context)
                    .hasNotFailed()
                    .hasSingleBean(AiProxyTransport.class)
                    .doesNotHaveBean(AiProxyHttpClientResources.class);
            assertSame(custom, context.getBean(AiProxyTransport.class));
        });
        new ApplicationContextRunner().withUserConfiguration(AiProxyPluginConfiguration.class).withPropertyValues("shenyu.plugins.ai.proxy.enabled=false")
                .run(context -> org.assertj.core.api.Assertions.assertThat(context).doesNotHaveBean(AiProxyPlugin.class).doesNotHaveBean(AiProxyEngine.class));
    }

    @Test
    void allowsCustomHttpClientResourcesWithTheDefaultTransport() {
        AiProxyHttpClientResources custom = new AiProxyHttpClientResources(new AiProxyTransportProperties());
        new ApplicationContextRunner().withUserConfiguration(AiProxyPluginConfiguration.class)
                .withBean(AiProxyHttpClientResources.class, () -> custom)
                .run(context -> {
                    org.assertj.core.api.Assertions.assertThat(context)
                            .hasNotFailed()
                            .hasSingleBean(AiProxyHttpClientResources.class)
                            .hasSingleBean(AiProxyTransport.class)
                            .hasSingleBean(NettyAiProxyTransport.class);
                    assertSame(custom, context.getBean(AiProxyHttpClientResources.class));
                });
    }

    @Test
    void shouldUseDefaultConnectTimeout() {
        contextRunner.run(context -> {
            AiProxyTransportProperties properties = context.getBean(AiProxyTransportProperties.class);
            assertEquals(Duration.ofSeconds(30), properties.getConnectTimeout());
            assertEquals(Duration.ofSeconds(30), properties.getResponseHeaderTimeout());
            assertEquals(Duration.ofSeconds(60), properties.getStreamingIdleTimeout());
            assertEquals(Duration.ofMinutes(10), properties.getTotalStreamDuration());
            assertEquals(0, properties.getMaxRequestBytes());
            assertEquals(0, properties.getMaxResponseBytes());
            assertEquals(30, properties.getPool().getMaxConnections());
            assertEquals(60, properties.getPool().getPendingAcquireMaxCount());
            assertEquals(Duration.ofSeconds(3), properties.getPool().getPendingAcquireTimeout());
            assertEquals(Duration.ofSeconds(60), properties.getPool().getMaxIdleTime());
            assertEquals(Duration.ofMinutes(30), properties.getPool().getMaxLifeTime());
            assertEquals(Duration.ofSeconds(30), properties.getPool().getEvictionInterval());
            assertEquals(Duration.ofSeconds(30), properties.getPool().getGracefulDisposeTimeout());
        });
    }

    @Test
    void shouldBindConfiguredConnectTimeout() {
        contextRunner
                .withPropertyValues(
                        "shenyu.plugins.ai.proxy.transport.connect-timeout=5s",
                        "shenyu.plugins.ai.proxy.transport.response-header-timeout=7s",
                        "shenyu.plugins.ai.proxy.transport.streaming-idle-timeout=11s",
                        "shenyu.plugins.ai.proxy.transport.total-stream-duration=12m",
                        "shenyu.plugins.ai.proxy.transport.max-request-bytes=512",
                        "shenyu.plugins.ai.proxy.transport.max-response-bytes=1024",
                        "shenyu.plugins.ai.proxy.transport.pool.enabled=false",
                        "shenyu.plugins.ai.proxy.transport.pool.name=test-ai-pool",
                        "shenyu.plugins.ai.proxy.transport.pool.max-connections=17",
                        "shenyu.plugins.ai.proxy.transport.pool.pending-acquire-max-count=23",
                        "shenyu.plugins.ai.proxy.transport.pool.pending-acquire-timeout=2s",
                        "shenyu.plugins.ai.proxy.transport.pool.max-idle-time=45s",
                        "shenyu.plugins.ai.proxy.transport.pool.max-life-time=20m",
                        "shenyu.plugins.ai.proxy.transport.pool.eviction-interval=15s",
                        "shenyu.plugins.ai.proxy.transport.pool.graceful-dispose-timeout=9s",
                        "shenyu.plugins.ai.proxy.transport.tls.verify=false",
                        "shenyu.plugins.ai.proxy.transport.proxy.enabled=true",
                        "shenyu.plugins.ai.proxy.transport.proxy.host=proxy.example.com",
                        "shenyu.plugins.ai.proxy.transport.proxy.port=8080",
                        "shenyu.plugins.ai.proxy.transport.proxy.username=user",
                        "shenyu.plugins.ai.proxy.transport.proxy.password=secret",
                        "shenyu.plugins.ai.proxy.transport.proxy.non-proxy-hosts-pattern=localhost|127\\..*")
                .run(context -> {
                    AiProxyTransportProperties properties = context.getBean(AiProxyTransportProperties.class);
                    assertEquals(Duration.ofSeconds(5), properties.getConnectTimeout());
                    assertEquals(Duration.ofSeconds(7), properties.getResponseHeaderTimeout());
                    assertEquals(Duration.ofSeconds(11), properties.getStreamingIdleTimeout());
                    assertEquals(Duration.ofMinutes(12), properties.getTotalStreamDuration());
                    assertEquals(512, properties.getMaxRequestBytes());
                    assertEquals(1024, properties.getMaxResponseBytes());
                    assertFalse(properties.getPool().isEnabled());
                    assertEquals("test-ai-pool", properties.getPool().getName());
                    assertEquals(17, properties.getPool().getMaxConnections());
                    assertEquals(23, properties.getPool().getPendingAcquireMaxCount());
                    assertEquals(Duration.ofSeconds(2), properties.getPool().getPendingAcquireTimeout());
                    assertEquals(Duration.ofSeconds(45), properties.getPool().getMaxIdleTime());
                    assertEquals(Duration.ofMinutes(20), properties.getPool().getMaxLifeTime());
                    assertEquals(Duration.ofSeconds(15), properties.getPool().getEvictionInterval());
                    assertEquals(Duration.ofSeconds(9), properties.getPool().getGracefulDisposeTimeout());
                    assertFalse(properties.getTls().isVerify());
                    assertEquals("proxy.example.com", properties.getProxy().getHost());
                    assertEquals(8080, properties.getProxy().getPort());
                    assertEquals("user", properties.getProxy().getUsername());
                    assertEquals("secret", properties.getProxy().getPassword());
                    assertEquals("localhost|127\\..*", properties.getProxy().getNonProxyHostsPattern());
                });
    }

    @Test
    void shouldUseDefaultRetryProperties() {
        contextRunner.run(context -> {
            final AiProxyRetryProperties properties = context.getBean(AiProxyRetryProperties.class);
            assertEquals(3, properties.getMaxRetries());
            assertFalse(properties.getCredentialFailureFallback().isEnabled());
            assertTrue(properties.getCredentialFailureFallback().getDeclarations().isEmpty());
            assertEquals(1, properties.getStreamingMaxRetries());
            assertEquals(Duration.ofSeconds(1), properties.getInitialBackoff());
            assertEquals(Duration.ofSeconds(30), properties.getMaxBackoff());
            assertEquals(0.2d, properties.getJitterFraction());
            assertEquals(Duration.ofSeconds(60), properties.getMaxRetryAfter());
            assertEquals(Duration.ofMinutes(5), properties.getRequestDeadline());
            assertEquals(AiProxyRetryProperties.ReplayMode.CONSERVATIVE,
                    properties.getReplay().getResponseStatus());
            assertEquals(AiProxyRetryProperties.ReplayMode.CONSERVATIVE,
                    properties.getReplay().getDefiniteTransport());
            assertEquals(AiProxyRetryProperties.ReplayMode.CONSERVATIVE,
                    properties.getReplay().getAmbiguousTransport());
        });
    }

    @Test
    void shouldBindAndValidateCredentialDeclarationsAfterBinding() {
        contextRunner.withPropertyValues(credentialFailureProperties()).run(context -> {
            org.assertj.core.api.Assertions.assertThat(context).hasNotFailed();
            final AiProxyRetryProperties properties = context.getBean(AiProxyRetryProperties.class);
            assertTrue(properties.getCredentialFailureFallback().isEnabled());
            assertEquals(1, properties.getCredentialFailureFallback().getDeclarations().size());
            final AiProxyRetryProperties.CredentialFailureDeclaration declaration = properties.getCredentialFailureFallback().getDeclarations().get(0);
            assertEquals("https://fixture.example/v1/chat/completions", declaration.getEndpoint());
            assertEquals("openai-chat", declaration.getProtocol());
            assertEquals(401, declaration.getStatus());
            assertEquals("error.code", declaration.getType());
            assertEquals("credential_revoked", declaration.getValue());
            org.assertj.core.api.Assertions.assertThat(context).hasSingleBean(AiProxyEngine.class);
        });
    }

    @Test
    void shouldRejectInvalidCredentialDeclarationsAtEngineCreation() {
        final String prefix = "shenyu.plugins.ai.proxy.retry.credential-failure-fallback.";
        contextRunner.withPropertyValues(prefix + "enabled=true")
                .run(context -> org.assertj.core.api.Assertions.assertThat(context).hasFailed());
        for (String invalid : List.of("endpoint=http://fixture.example/v1/chat/completions", "protocol=unsupported",
                "status=400", "value=", "type=", "type=error.message")) {
            contextRunner.withPropertyValues(credentialFailureProperties())
                    .withPropertyValues(prefix + "declarations[0]." + invalid)
                    .run(context -> org.assertj.core.api.Assertions.assertThat(context).hasFailed());
        }
        contextRunner.withPropertyValues(credentialFailureProperties())
                .withPropertyValues(prefix + "enabled=false", prefix + "declarations[0].status=500")
                .run(context -> org.assertj.core.api.Assertions.assertThat(context).hasFailed());
    }

    @Test
    void shouldBindMultipleCredentialRulesInSameScope() {
        final String prefix = "shenyu.plugins.ai.proxy.retry.credential-failure-fallback.declarations[1].";
        for (String type : List.of("error.code", "error.type")) {
            contextRunner.withPropertyValues(credentialFailureProperties()).withPropertyValues(
                    prefix + "endpoint=https://fixture.example/v1/chat/completions", prefix + "protocol=openai-chat",
                    prefix + "status=401", prefix + "type=" + type, prefix + "value=credential_expired").run(context -> {
                        org.assertj.core.api.Assertions.assertThat(context).hasNotFailed();
                        final List<AiProxyRetryProperties.CredentialFailureDeclaration> rules = context.getBean(AiProxyRetryProperties.class)
                                .getCredentialFailureFallback().getDeclarations();
                        assertEquals(2, rules.size());
                        assertEquals(type, rules.get(1).getType());
                        assertEquals("credential_expired", rules.get(1).getValue());
                        org.assertj.core.api.Assertions.assertThat(context).hasSingleBean(AiProxyEngine.class);
                    });
        }
    }

    @Test
    void shouldRejectDuplicateCredentialRulesAfterBinding() {
        final String prefix = "shenyu.plugins.ai.proxy.retry.credential-failure-fallback.declarations[1].";
        contextRunner.withPropertyValues(credentialFailureProperties()).withPropertyValues(
                prefix + "endpoint=https://FIXTURE.example:443/v1/chat/completions", prefix + "protocol=openai-chat",
                prefix + "status=401", prefix + "type=error.code", prefix + "value=credential_revoked")
                .run(context -> org.assertj.core.api.Assertions.assertThat(context).hasFailed());
    }

    private String[] credentialFailureProperties() {
        final String prefix = "shenyu.plugins.ai.proxy.retry.credential-failure-fallback.";
        return new String[] {prefix + "enabled=true",
            prefix + "declarations[0].endpoint=https://fixture.example/v1/chat/completions",
            prefix + "declarations[0].protocol=openai-chat",
            prefix + "declarations[0].status=401",
            prefix + "declarations[0].value=credential_revoked"};
    }

    @Test
    void shouldBindConfiguredRetryProperties() {
        contextRunner
                .withPropertyValues(
                        "shenyu.plugins.ai.proxy.retry.max-retries=2",
                        "shenyu.plugins.ai.proxy.retry.streaming-max-retries=0",
                        "shenyu.plugins.ai.proxy.retry.initial-backoff=500ms",
                        "shenyu.plugins.ai.proxy.retry.max-backoff=7s",
                        "shenyu.plugins.ai.proxy.retry.jitter-fraction=0.15",
                        "shenyu.plugins.ai.proxy.retry.max-retry-after=8s",
                        "shenyu.plugins.ai.proxy.retry.request-deadline=2m",
                        "shenyu.plugins.ai.proxy.retry.replay.response-status=never",
                        "shenyu.plugins.ai.proxy.retry.replay.definite-transport=provider-declared",
                        "shenyu.plugins.ai.proxy.retry.replay.ambiguous-transport=provider-declared",
                        "shenyu.plugins.ai.proxy.retry.replay.operations[CHAT_COMPLETION]=provider-declared")
                .run(context -> {
                    final AiProxyRetryProperties properties = context.getBean(AiProxyRetryProperties.class);
                    assertEquals(2, properties.getMaxRetries());
                    assertEquals(0, properties.getStreamingMaxRetries());
                    assertEquals(Duration.ofMillis(500), properties.getInitialBackoff());
                    assertEquals(Duration.ofSeconds(7), properties.getMaxBackoff());
                    assertEquals(0.15d, properties.getJitterFraction());
                    assertEquals(Duration.ofSeconds(8), properties.getMaxRetryAfter());
                    assertEquals(Duration.ofMinutes(2), properties.getRequestDeadline());
                    assertEquals(AiProxyRetryProperties.ReplayMode.NEVER,
                            properties.getReplay().getResponseStatus());
                    assertEquals(AiProxyRetryProperties.ReplayMode.PROVIDER_DECLARED,
                            properties.getReplay().getDefiniteTransport());
                    assertEquals(AiProxyRetryProperties.ReplayMode.PROVIDER_DECLARED,
                            properties.getReplay().getAmbiguousTransport());
                    assertEquals(java.util.Map.of(ShenyuAiRequest.Operation.CHAT_COMPLETION.name(),
                            AiProxyRetryProperties.ReplayMode.PROVIDER_DECLARED),
                            properties.getReplay().getOperations());
                });
    }

    @Test
    void shouldRejectInvalidRetryProperties() {
        for (String property : List.of(
                "max-retries=-1",
                "max-retries=31",
                "streaming-max-retries=-1",
                "streaming-max-retries=31",
                "initial-backoff=-1s",
                "max-backoff=-1s",
                "jitter-fraction=1.1",
                "max-retry-after=-1s",
                "request-deadline=0s")) {
            contextRunner
                    .withPropertyValues("shenyu.plugins.ai.proxy.retry." + property)
                    .run(context -> org.assertj.core.api.Assertions.assertThat(context).hasFailed());
        }
    }

    @Test
    void shouldRejectNonPositiveTransportTimeouts() {
        for (String property : List.of(
                "connect-timeout",
                "response-header-timeout",
                "streaming-idle-timeout",
                "total-stream-duration")) {
            contextRunner
                    .withPropertyValues("shenyu.plugins.ai.proxy.transport." + property + "=0s")
                    .run(context -> org.assertj.core.api.Assertions.assertThat(context).hasFailed());
        }
    }

    @Test
    void shouldRejectNegativeMaximumBodyBytes() {
        for (String property : List.of("max-request-bytes", "max-response-bytes")) {
            contextRunner
                    .withPropertyValues("shenyu.plugins.ai.proxy.transport." + property + "=-1")
                    .run(context -> org.assertj.core.api.Assertions.assertThat(context).hasFailed());
        }
    }


    @Test
    void validatesDefaultProtocolAgainstTheActualRegistry() {
        AiProxyProtocol custom = mock(AiProxyProtocol.class);
        when(custom.name()).thenReturn("tenant-chat");
        contextRunner.withBean("tenantProtocol", AiProxyProtocol.class, () -> custom).run(context -> {
            AiProxyPluginHandler handler = context.getBean(AiProxyPluginHandler.class);
            PluginData defaults = new PluginData();
            defaults.setConfig("{\"protocol\":\"tenant-chat\",\"model\":\"tenant-model\"}");
            handler.handlerPlugin(defaults);
            assertEquals("tenant-chat", handler.getGlobalConfig().getProtocol());
            assertSame(custom, context.getBean(AiProxyProtocolFactory.class).getProtocol("tenant-chat"));
            AiCommonConfig original = handler.getGlobalConfig();
            defaults.setConfig("{\"protocol\":\"TENANT-CHAT\"}");
            handler.handlerPlugin(defaults);
            assertEquals(original, handler.getGlobalConfig());
        });
    }

    @Test
    void resolvesPluginUpdatesFromTheAutoConfiguredHandler() {
        contextRunner.run(context -> {
            PluginData plugin = new PluginData();
            plugin.setConfig("{\"provider\":\"OpenAI\",\"baseUrl\":\"https://example.org\",\"apiKey\":\"global-key\",\"model\":\"global-model\"}");
            AiProxyPluginHandler handler = context.getBean(AiProxyPluginHandler.class);
            handler.handlerPlugin(plugin);
            AiCommonConfig resolved = context.getBean(AiProxyConfigService.class).resolvePrimaryConfig(new AiProxyHandle());
            assertEquals("global-model", resolved.getModel());
            assertEquals("global-key", resolved.getApiKey());
            assertEquals("https://example.org", resolved.getBaseUrl());
            handler.removePlugin(plugin);
            org.junit.jupiter.api.Assertions.assertNull(context.getBean(AiProxyConfigService.class).resolvePrimaryConfig(null).getModel());
        });
    }

    @Test
    void shouldRejectInvalidConnectionResourceProperties() {
        for (String property : List.of(
                "pool.max-connections=0",
                "pool.pending-acquire-max-count=0",
                "pool.pending-acquire-timeout=0s",
                "pool.max-idle-time=0s",
                "pool.max-life-time=0s",
                "pool.eviction-interval=0s",
                "pool.graceful-dispose-timeout=0s")) {
            contextRunner
                    .withPropertyValues("shenyu.plugins.ai.proxy.transport." + property)
                    .run(context -> org.assertj.core.api.Assertions.assertThat(context).hasFailed());
        }
    }

    @Test
    void shouldRejectIncompleteProxyConfiguration() {
        contextRunner
                .withPropertyValues("shenyu.plugins.ai.proxy.transport.proxy.enabled=true")
                .run(context -> org.assertj.core.api.Assertions.assertThat(context).hasFailed());
    }
}
