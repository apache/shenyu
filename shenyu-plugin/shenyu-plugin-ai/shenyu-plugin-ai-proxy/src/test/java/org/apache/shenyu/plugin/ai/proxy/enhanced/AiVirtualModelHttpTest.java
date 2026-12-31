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

package org.apache.shenyu.plugin.ai.proxy.enhanced;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import org.apache.shenyu.common.ai.AiPromptRequestFacts;
import org.apache.shenyu.common.config.ShenyuConfig.RuleMatchCache;
import org.apache.shenyu.common.config.ShenyuConfig.SelectorMatchCache;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.ProxyApiKeyData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.AiModelRoutingPolicy;
import org.apache.shenyu.common.dto.convert.rule.AiProxyHandle;
import org.apache.shenyu.common.metrics.AgentRuntimeMetrics;
import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AiFallbackFacts;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.common.metrics.AiTerminalEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiProxyApiKeyCache;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiModelTargetCredentials;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiProxyPluginHandler;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiSelectorCredentials;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiStreamRetirement;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiResponses;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAi;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAiCompatible;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyEngine;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyRetryProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.config.AiProxyConfigService;
import org.apache.shenyu.plugin.ai.proxy.enhanced.subscriber.CommonAiProxyApiKeyDataSubscriber;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransport;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.WebClientAiProxyTransport;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.credential.OutboundCredentialTarget;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.apache.shenyu.plugin.base.credential.MountedOutboundCredentialProvider;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpMethod;
import org.springframework.http.MediaType;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.reactive.function.client.WebClient;
import reactor.core.Disposable;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.SignalType;
import reactor.core.publisher.Sinks;
import reactor.netty.DisposableServer;
import reactor.netty.http.server.HttpServer;
import reactor.test.StepVerifier;

import java.io.IOException;
import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.apache.shenyu.plugin.ai.proxy.enhanced.AiProxyTestUtils.protocolRouteResolver;
import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.AdditionalAnswers.delegatesTo;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verifyNoInteractions;

class AiVirtualModelHttpTest {

    private static final ObjectMapper JSON = new ObjectMapper();

    private static final Duration TIMEOUT = Duration.ofSeconds(8);

    private static final String ALIAS = "assistant";

    private static final String MAPPING_ID = "model-client-id";

    private static final String PROXY_KEY = "model-client-key";

    private static final String CHAT = "{\"model\":\"assistant\",\"messages\":[{\"role\":\"user\",\"content\":\"hello\"}]}";

    private static final String RESPONSE = "{\"id\":\"answer\",\"choices\":[{\"index\":0,\"message\":{\"role\":\"assistant\",\"content\":\"ok\"},"
            + "\"finish_reason\":\"stop\"}],\"usage\":{\"prompt_tokens\":2,\"completion_tokens\":1,\"total_tokens\":3}}";

    private static final Set<String> TEXT = Set.of("TEXT_INPUT", "TEXT_OUTPUT", "STREAMING");

    @TempDir
    private Path mount;

    private final List<String> calls = new CopyOnWriteArrayList<>();

    private final List<AiAttemptEvent> attempts = new CopyOnWriteArrayList<>();

    private final List<AiTerminalEvent> terminals = new CopyOnWriteArrayList<>();

    private final AtomicBoolean forwardedProxyKey = new AtomicBoolean();

    private final AtomicBoolean firstThrottled = new AtomicBoolean();

    private final AtomicBoolean firstUnavailableOnce = new AtomicBoolean();

    private final AtomicBoolean openStream = new AtomicBoolean();

    private final AtomicBoolean holdStatus = new AtomicBoolean();

    private final Sinks.Empty<Void> statusRequested = Sinks.empty();

    private final Sinks.Empty<Void> sendStatus = Sinks.empty();

    private final Sinks.Empty<Void> breakStream = Sinks.empty();

    private long cooldownMillis = 60000;

    private final Sinks.Empty<Void> upstreamClosed = Sinks.empty();

    private final Sinks.Empty<Void> firstBodyWritten = Sinks.empty();

    private DisposableServer first;

    private DisposableServer second;

    private SelectorData selector;

    private AiSelectorCredentials credentials;

    private AiProxyPluginHandler handler;

    private CommonPluginDataSubscriber sync;

    private AiProxyPlugin plugin;

    private AiProxyTransport transport;

    @BeforeEach
    void setUp() throws IOException {
        first = vendor("a");
        second = vendor("b");
        credentials = new AiSelectorCredentials(new MountedOutboundCredentialProvider(mount));
        configureProxy(null);
        selector = new SelectorData();
        selector.setId("model-router");
        selector.setNamespaceId("orders");
        selector.setPluginName(handler.pluginNamed());
        selector.setEnabled(true);
        selector.setSort(1);
        writeCredential("a", "openai", first);
        writeCredential("b", "deepseek", second);
    }

    private void configureProxy(final AiStreamRetirement retirement) {
        AiProxyProviderFactory providers = new AiProxyProviderFactory(List.of(new OpenAi(), new OpenAiCompatible("DeepSeek")));
        AiProxyProtocolFactory protocols = new AiProxyProtocolFactory(List.of(new OpenAiChat(), new OpenAiResponses()));
        handler = new AiProxyPluginHandler(providers, protocols, credentials, retirement);
        sync = new CommonPluginDataSubscriber(List.of(handler), new SelectorMatchCache(), new RuleMatchCache());
        AiCallObserver observer = new AiCallObserver() {
            @Override
            public void record(final AiTerminalEvent event) {
                terminals.add(event);
            }

            @Override
            public void recordAttempt(final AiAttemptEvent event) {
                attempts.add(event);
            }
        };
        transport = mock(AiProxyTransport.class, delegatesTo(new WebClientAiProxyTransport(WebClient.builder().build())));
        AiProxyEngine engine = AiProxyEngine.builder(protocols, providers, protocolRouteResolver(), transport)
                .retryProperties(new AiProxyRetryProperties(3, 1, Duration.ZERO)).observer(observer).build();
        plugin = new AiProxyPlugin(new AiProxyConfigService(handler), engine, handler, observer);
    }

    @AfterEach
    void tearDown() {
        credentials.close();
        first.disposeNow(TIMEOUT);
        second.disposeNow(TIMEOUT);
    }

    @Test
    void realThrottlingFallsBackWithSeparateCredentialsAndActualAttemptObservations() throws IOException {
        publish(1, true, Map.of("a", 1, "b", 1));
        firstThrottled.set(true);
        assertEquals(200, status(CHAT, "alpha"));
        assertEquals(List.of("a:/v1/chat/completions:a-model:Bearer a-key", "b:/chat/completions:b-model:Bearer b-key"), calls);
        assertEquals(List.of(AiAttemptEvent.Kind.PRIMARY, AiAttemptEvent.Kind.FALLBACK), attempts.stream().map(AiAttemptEvent::kind).toList());
        assertEquals(List.of("a-model", "b-model"), attempts.stream().map(e -> e.context().getTarget()).toList());
        assertEquals(List.of(ALIAS, ALIAS), attempts.stream().map(AiAttemptEvent::requestedModel).toList());
        assertEquals(List.of("a-model", "b-model"), attempts.stream().map(AiAttemptEvent::resolvedModel).toList());
        assertEquals(List.of("a", "b"), attempts.stream().map(e -> e.context().getModelRoute().targetId()).toList());
        assertNull(attempts.get(0).fallbackFacts());
        assertEquals(new AiFallbackFacts("openai", "a-model", "DeepSeek", "b-model", AiFallbackFacts.Reason.UPSTREAM_STATUS),
                attempts.get(1).fallbackFacts());
        await().atMost(TIMEOUT).untilAsserted(() -> assertEquals(1, terminals.size()));
        assertEquals(0, terminals.get(0).retryCount());
        assertEquals(ALIAS, terminals.get(0).context().getModelRoute().alias());
        assertEquals(1L, terminals.get(0).context().getModelRoute().revision());
        assertEquals(3, attempts.get(1).usage().totalTokens());
        firstThrottled.set(false);
        assertEquals(200, status(CHAT, "alpha"));
        assertTrue(calls.get(2).startsWith("b:"));
        assertEquals(200, status(CHAT, "beta"));
        assertTrue(calls.get(3).startsWith("a:"));
    }

    @Test
    void concurrentTenantsKeepTheirOwnWeightedPopulationAndMountedCredentials() throws IOException {
        publish(1, true, Map.of("a", 3, "b", 1));
        Flux.range(0, 40).flatMap(index -> {
            MockServerWebExchange exchange = request(CHAT);
            return execute(exchange, index < 24 ? "alpha" : "beta")
                    .then(Mono.fromRunnable(() -> assertEquals(200, exchange.getResponse().getStatusCode().value())));
        }, 8).then().block(TIMEOUT);
        assertEquals(40, calls.size());
        assertEquals(34L, calls.stream().filter("a:/v1/chat/completions:a-model:Bearer a-key"::equals).count());
        assertEquals(6L, calls.stream().filter("b:/chat/completions:b-model:Bearer b-key"::equals).count());
        assertEquals(6L, attempts.stream().filter(event -> "b".equals(event.context().getModelRoute().targetId())
                && "alpha".equals(event.context().getTenant())).count());
        assertEquals(16L, attempts.stream().filter(event -> "a".equals(event.context().getModelRoute().targetId())
                && "beta".equals(event.context().getTenant())).count());
    }

    @Test
    void routingRevisionDoesNotFreezeIndependentProxyKeyAdmission() throws IOException {
        publish(1, true, Map.of("a", 1, "b", 1));
        AiModelTargetCredentials prior = handler.routing(selector, handler.scopedHandle(selector)).retain();
        try {
            selector.setHandle(JSON.writeValueAsString(Map.of("modelRouting", prior.policy(), "proxyEnabled", "true")));
            sync.onSelectorSubscribe(selector);
            assertEquals(401, status(CHAT, "alpha"));
            assertFalse(prior.permits("alpha", ALIAS, "a"));
            assertTrue(calls.isEmpty());
        } finally {
            prior.release();
        }
    }

    @Test
    void disablingBearerAdmissionRevokesPriorGrantsAtTheSameRoutingRevision() throws IOException {
        publish(1, true, Map.of("a", 1));
        AiModelRoutingPolicy policy = handler.scopedHandle(selector).getModelRouting();
        selector.setHandle(JSON.writeValueAsString(Map.of("modelRouting", policy, "proxyEnabled", "true", "proxyBearerEnabled", true)));
        sync.onSelectorSubscribe(selector);
        await().atMost(TIMEOUT).ignoreExceptions().untilAsserted(() ->
                assertTrue(handler.routing(selector, handler.scopedHandle(selector)).permits("alpha", ALIAS, "a")));
        AiModelTargetCredentials prior = handler.routing(selector, handler.scopedHandle(selector)).retain();
        try {
            selector.setHandle(JSON.writeValueAsString(Map.of("modelRouting", policy, "proxyEnabled", "true")));
            sync.onSelectorSubscribe(selector);
            assertFalse(prior.permits("alpha", ALIAS, "a"));
        } finally {
            prior.release();
        }
    }

    @Test
    void enrolledSelectorRetainsTenantAdmissionOnPassthroughUpdateAndRejectsMixedModes() throws IOException {
        publish(1, true, Map.of("a", 1));
        final AiModelRoutingPolicy policy = handler.scopedHandle(selector).getModelRouting();
        String baseUrl = "http://127.0.0.1:" + first.port();
        selector.setHandle(JSON.writeValueAsString(Map.of("mode", "passthrough", "baseUrl", baseUrl)));
        sync.onSelectorSubscribe(selector);
        assertEquals(403, status(CHAT, null));
        assertTrue(calls.isEmpty());
        selector.setHandle(JSON.writeValueAsString(Map.of("modelRouting", policy, "mode", "passthrough", "baseUrl", baseUrl)));
        sync.onSelectorSubscribe(selector);
        assertEquals(503, status(CHAT, "alpha"));
        assertTrue(calls.isEmpty());
    }

    @Test
    void anEnrolledSelectorCannotFallBackToLegacyWhenCredentialSupportIsMissing() throws IOException {
        publish(1, true, Map.of("a", 1));
        AiProxyPluginHandler withoutCredentials = new AiProxyPluginHandler();
        withoutCredentials.handlerSelector(selector);
        assertThrows(AiProxyException.class, () -> withoutCredentials.scopedHandle(selector));
        selector.setHandle("{}");
        withoutCredentials.handlerSelector(selector);
        assertThrows(AiProxyException.class, () -> withoutCredentials.scopedHandle(selector));
        withoutCredentials.removeSelector(selector);
        withoutCredentials.handlerSelector(selector);
        assertNull(withoutCredentials.scopedHandle(selector));
    }

    @Test
    void registeredPromptMustMatchTenantNamespaceAndRealModelOnEveryAttempt() throws IOException {
        publish(1, true, Map.of("a", 3, "b", 1));
        assertEquals(403, promptStatus("other-namespace", "alpha", Set.of("a-model")));
        assertEquals(403, promptStatus("orders", "beta", Set.of("a-model")));
        assertEquals(400, promptStatus("orders", "alpha", Set.of(ALIAS)));
        assertEquals(400, promptStatus("orders", "alpha", Set.of()));
        assertTrue(calls.isEmpty());
        assertEquals(200, promptStatus("orders", "alpha", Set.of("b-model")));
        firstThrottled.set(true);
        assertEquals(429, promptStatus("orders", "alpha", Set.of("a-model")));
        assertEquals(List.of("b:/chat/completions:b-model:Bearer b-key", "a:/v1/chat/completions:a-model:Bearer a-key"), calls);
    }

    private int promptStatus(final String namespace, final String tenant, final Set<String> compatible) {
        MockServerWebExchange exchange = request(CHAT);
        AiPromptRequestFacts.Revision manifest = new AiPromptRequestFacts.Revision("summary", "v1", "digest", "model-family", Map.of());
        exchange.getAttributes().put(AiPromptRequestFacts.EXCHANGE_ATTRIBUTE, new AiPromptRequestFacts(namespace, tenant, manifest, compatible, 1));
        execute(exchange, "alpha").block(TIMEOUT);
        return exchange.getResponse().getStatusCode().value();
    }

    @Test
    void unboundSelectorStillRequiresTheProxyMappingsRealKey() throws IOException {
        publish(1, true, Map.of("a", 1));
        AiModelRoutingPolicy policy = handler.scopedHandle(selector).getModelRouting();
        enableDiscovery(policy, Map.of("proxyEnabled", "true"));
        CommonAiProxyApiKeyDataSubscriber keys = new CommonAiProxyApiKeyDataSubscriber();
        ProxyApiKeyData mapping = proxyMapping(MAPPING_ID, true);
        keys.onSubscribe(mapping);
        try {
            assertEquals(401, proxyStatus("alpha"));
            assertEquals(401, discoverWithKey("alpha").getResponse().getStatusCode().value());
            assertTrue(calls.isEmpty());
        } finally {
            keys.unSubscribe(mapping);
        }
    }

    @Test
    void boundProxyKeyUsesOnlyTheTenantTargetCredentialUntilDisabled() throws IOException {
        publishBinding(1, "alpha");
        CommonAiProxyApiKeyDataSubscriber keys = new CommonAiProxyApiKeyDataSubscriber();
        ProxyApiKeyData mapping = proxyMapping(MAPPING_ID, true);
        keys.onSubscribe(mapping);
        try {
            MockServerWebExchange list = discoverWithKey(null);
            assertEquals(200, list.getResponse().getStatusCode().value());
            assertEquals("no-store", list.getResponse().getHeaders().getCacheControl());
            assertEquals("{\"object\":\"list\",\"data\":[{\"id\":\"assistant\",\"object\":\"model\",\"created\":0,\"owned_by\":\"shenyu\"}]}",
                    list.getResponse().getBodyAsString().block(TIMEOUT));
            assertTrue(terminals.isEmpty());
            verifyNoInteractions(transport);
            assertEquals(200, proxyStatus(null));
            AgentRequestContext admitted = attempts.get(0).context();
            assertEquals("alpha", admitted.getTenant());
            assertEquals("subject", admitted.getSubject());
            assertEquals(MAPPING_ID, admitted.getApiKeyId());
            assertEquals(403, proxyStatus("beta"));
            assertEquals(403, discoverWithKey("beta").getResponse().getStatusCode().value());
            keys.onSubscribe(proxyMapping(MAPPING_ID, false));
            assertEquals(401, proxyStatus(null));
            assertEquals(401, discoverWithKey(null).getResponse().getStatusCode().value());
            assertEquals(List.of("b:/chat/completions:b-model:Bearer b-key"), calls);
            assertFalse(forwardedProxyKey.get());
        } finally {
            keys.unSubscribe(mapping);
        }
    }

    @Test
    void discoveryPublishesTheBoundIdentityToTheGatewayObservation() throws IOException {
        publishBinding(1, "alpha");
        CommonAiProxyApiKeyDataSubscriber keys = new CommonAiProxyApiKeyDataSubscriber();
        ProxyApiKeyData mapping = proxyMapping(MAPPING_ID, true);
        keys.onSubscribe(mapping);
        try {
            AiRequestObservation owner = new AiRequestObservation(terminals::add, new AgentRequestContext("request-id", "llm", "gateway", "rule"));
            MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/v1/models").header(Constants.X_API_KEY, PROXY_KEY));
            execute(exchange, null).contextWrite(context -> context.put(AiRequestObservation.REACTOR_KEY, owner)).block(TIMEOUT);
            assertEquals(200, exchange.getResponse().getStatusCode().value());
            assertEquals("alpha", owner.getContext().getTenant());
            assertEquals("subject", owner.getContext().getSubject());
            assertEquals(MAPPING_ID, owner.getContext().getApiKeyId());
            assertTrue(terminals.isEmpty());
            owner.finish(SignalType.ON_COMPLETE, 200);
            assertEquals(0, terminals.get(0).attemptCount());
            verifyNoInteractions(transport);
        } finally {
            keys.unSubscribe(mapping);
        }
    }

    @Test
    void mappingFromAnotherNamespaceCannotListOrChatWithAnInlineKey() throws IOException {
        publishBinding(1, "alpha");
        CommonAiProxyApiKeyDataSubscriber keys = new CommonAiProxyApiKeyDataSubscriber();
        ProxyApiKeyData mapping = proxyMapping(MAPPING_ID, true);
        mapping.setNamespaceId("other");
        mapping.setRealApiKey("inline-key");
        keys.onSubscribe(mapping);
        try {
            assertEquals(403, discoverWithKey("alpha").getResponse().getStatusCode().value());
            assertEquals(403, proxyStatus("alpha"));
            assertTrue(attempts.isEmpty());
            verifyNoInteractions(transport);
        } finally {
            keys.unSubscribe(mapping);
        }
    }

    @Test
    void rebindingRevokesThePriorGrantAndAnUnknownMappingCannotUseTheTenantHeader() throws IOException {
        publishBinding(1, "alpha");
        AiModelTargetCredentials prior = handler.routing(selector, handler.scopedHandle(selector)).retain();
        CommonAiProxyApiKeyDataSubscriber keys = new CommonAiProxyApiKeyDataSubscriber();
        ProxyApiKeyData mapping = proxyMapping(MAPPING_ID, true);
        try {
            keys.onSubscribe(proxyMapping("unbound-client-id", true));
            assertEquals(403, proxyStatus(null));
            assertEquals(403, discoverWithKey(null).getResponse().getStatusCode().value());
            assertTrue(calls.isEmpty());
            assertTrue(prior.permits("alpha", ALIAS, "b"));
            publishBinding(2, "beta");
            assertFalse(prior.permits("alpha", ALIAS, "b"));
            keys.onSubscribe(mapping);
            assertEquals(200, proxyStatus(null));
            assertEquals(List.of("a:/v1/chat/completions:a-model:Bearer a-key"), calls);
        } finally {
            keys.unSubscribe(mapping);
            prior.release();
        }
    }

    private void publishBinding(final long revision, final String tenant) throws IOException {
        AiModelRoutingPolicy policy = new AiModelRoutingPolicy(revision, Map.of("a", target("a", "openai", first, true),
                "b", target("b", "deepseek", second, true)), Map.of("alpha", Map.of(ALIAS, Map.of("b", 1)),
                "beta", Map.of(ALIAS, Map.of("a", 1), "private", Map.of("a", 1))),
                Map.of(MAPPING_ID, new AiModelRoutingPolicy.ProxyKeyIdentity(tenant, "subject")));
        enableDiscovery(policy, Map.of("proxyEnabled", "true"));
    }

    private ProxyApiKeyData proxyMapping(final String id, final boolean enabled) {
        return ProxyApiKeyData.builder().id(id).proxyApiKey(PROXY_KEY).enabled(enabled)
                .namespaceId(selector.getNamespaceId()).selectorId(selector.getId()).build();
    }

    private int proxyStatus(final String trustedTenant) {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/v1/chat/completions")
                .header(Constants.X_API_KEY, PROXY_KEY).header("X-Tenant-Id", "beta").body(CHAT));
        execute(exchange, trustedTenant).block(TIMEOUT);
        return exchange.getResponse().getStatusCode().value();
    }

    private MockServerWebExchange discoverWithKey(final String trustedTenant) {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/v1/models")
                .header(Constants.X_API_KEY, PROXY_KEY).header("X-Tenant-Id", "beta"));
        execute(exchange, trustedTenant).block(TIMEOUT);
        return exchange;
    }

    @Test
    void ordinaryRetryKeepsTheAuthorizedTargetCredentialAndActualAttemptAttribution() throws IOException {
        publish(1, true, Map.of("a", 1, "b", 1));
        firstUnavailableOnce.set(true);
        assertEquals(200, status(CHAT, "alpha"));
        assertEquals(List.of("a:/v1/chat/completions:a-model:Bearer a-key", "a:/v1/chat/completions:a-model:Bearer a-key"), calls);
        assertEquals(List.of(AiAttemptEvent.Kind.PRIMARY, AiAttemptEvent.Kind.RETRY), attempts.stream().map(AiAttemptEvent::kind).toList());
        assertTrue(attempts.stream().allMatch(event -> "a".equals(event.context().getModelRoute().targetId())));
        assertNull(attempts.get(1).fallbackFacts());
        await().atMost(TIMEOUT).untilAsserted(() -> assertEquals(1, terminals.size()));
        assertEquals(1, terminals.get(0).retryCount());
    }

    @Test
    void mountedProviderMustVerifyItsOwnProviderAndEndpoint() {
        MountedOutboundCredentialProvider source = new MountedOutboundCredentialProvider(mount);
        URI endpoint = URI.create("http://127.0.0.1:" + second.port());
        OutboundCredentialTarget wrongProvider = new OutboundCredentialTarget(OutboundCredentialTarget.Capability.AI_OPENAI,
                "orders", "model-router", endpoint, "b", "v1");
        OutboundCredentialTarget wrongEndpoint = new OutboundCredentialTarget(OutboundCredentialTarget.Capability.AI_DEEPSEEK,
                "orders", "model-router", URI.create("http://127.0.0.1:" + first.port()), "b", "v1");
        assertEquals("Service credential resolution failed", assertThrows(SecurityException.class, () -> source.prepare(wrongProvider)).getMessage());
        assertEquals("Service credential resolution failed", assertThrows(SecurityException.class, () -> source.prepare(wrongEndpoint)).getMessage());
    }

    @Test
    void inheritedBodyPatchCannotReplaceTheAuthorizedProviderModel() throws IOException {
        PluginData pluginData = new PluginData();
        pluginData.setEnabled(true);
        pluginData.setNamespaceId("orders");
        pluginData.setConfig(JSON.writeValueAsString(Map.of("requestBodyOverrides", Map.of("openai-chat", Map.of("model", "other")),
                "requestBodyForceOverride", true)));
        handler.handlerPlugin(pluginData);
        publish(1, true, Map.of("a", 1, "b", 1));
        assertEquals(503, status(CHAT, "alpha"));
        assertTrue(calls.isEmpty());
    }

    @Test
    void conflictingClientProtocolStopsBeforeVirtualModelRouting() throws IOException {
        publish(1, true, Map.of("a", 1));
        MockServerWebExchange exchange = request(CHAT);
        exchange.getAttributes().put(Constants.AI_REQUIRED_CLIENT_PROTOCOL, OpenAiResponses.NAME);
        execute(exchange, "alpha").block(TIMEOUT);

        assertEquals(403, exchange.getResponse().getStatusCode().value());
        assertTrue(calls.isEmpty());
        assertTrue(attempts.isEmpty());
        assertEquals(200, status(CHAT, "alpha"));
    }

    @Test
    void routedBlankProtocolUsesTheRequestPathBeforeTheBodyShape() throws IOException {
        publish(1, true, Map.of("a", 1));
        AiModelRoutingPolicy policy = handler.scopedHandle(selector).getModelRouting();
        selector.setHandle(JSON.writeValueAsString(Map.of("modelRouting", policy, "protocol", "")));
        sync.onSelectorSubscribe(selector);
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/v1/responses").body(CHAT));

        execute(exchange, "alpha").block(TIMEOUT);

        assertEquals(400, exchange.getResponse().getStatusCode().value());
        assertTrue(calls.isEmpty());
        assertTrue(attempts.isEmpty());
        assertEquals(200, status(CHAT, "alpha"));
    }

    @Test
    void missingOrSpoofedTenantAndRawFallbackNeverReachEitherUpstream() throws IOException {
        publish(1, true, Map.of("a", 1, "b", 1));
        assertEquals(403, status(CHAT, null));
        assertEquals(403, status(CHAT, "intruder"));
        assertEquals(400, status(CHAT.replace("\"model\"", "\"fallbackConfig\":{\"target\":\"b\"},\"model\""), "alpha"));
        assertEquals(400, status(CHAT.replace("\"model\":", "\"model\":\"other\",\"model\":"), "alpha"));
        assertTrue(calls.isEmpty());
        assertTrue(attempts.isEmpty());
    }

    @Test
    void retiredPolicyKeepsUnchangedGrantsButRevocationAndRegrantDoNotReviveAnOldCall() throws IOException {
        publish(1, true, Map.of("a", 1, "b", 1));
        AiModelTargetCredentials captured = handler.routing(selector, handler.scopedHandle(selector)).retain();
        try {
            cooldownMillis++;
            publish(2, true, Map.of("a", 2, "b", 1));
            assertTrue(captured.permits("alpha", ALIAS, "b"));
            publish(3, false, Map.of("a", 2, "b", 1));
            assertFalse(captured.permits("alpha", ALIAS, "b"));
            publish(4, true, Map.of("a", 1, "b", 1));
            assertFalse(captured.permits("alpha", ALIAS, "b"));
            assertTrue(captured.permits("alpha", ALIAS, "a"));
            assertEquals(200, status(CHAT, "alpha"));
        } finally {
            captured.release();
        }
    }

    @Test
    void cancellingAfterTheFirstSseEventClosesTheOwningVendorWithoutFallback() throws IOException {
        publish(1, true, Map.of("a", 1, "b", 1));
        openStream.set(true);
        MockServerWebExchange exchange = request(CHAT.replace("\"messages\"", "\"stream\":true,\"messages\""));
        exchange.getResponse().setWriteHandler(body -> body.doOnNext(buffer -> {
            firstBodyWritten.tryEmitEmpty();
            DataBufferUtils.release(buffer);
        }).then());
        Disposable call = execute(exchange, "alpha").subscribe();
        try {
            firstBodyWritten.asMono().block(TIMEOUT);
        } finally {
            call.dispose();
        }
        upstreamClosed.asMono().block(TIMEOUT);
        await().atMost(TIMEOUT).untilAsserted(() -> assertEquals(1, attempts.size()));
        assertEquals(1, calls.size());
        assertEquals("CANCELLED", attempts.get(0).outcome().name());
        assertTrue(calls.get(0).startsWith("a:"));
    }

    @Test
    void exhaustedPoolMakesNoAttemptUntilTheRealUpstreamCooldownExpires() throws IOException {
        cooldownMillis = 700;
        publish(1, true, Map.of("a", 1));
        firstThrottled.set(true);
        assertEquals(429, status(CHAT, "alpha"));
        firstThrottled.set(false);
        assertEquals(503, status(CHAT, "alpha"));
        assertEquals(1, calls.size());
        await().atMost(TIMEOUT).until(() -> status(CHAT, "alpha") == 200);
        assertEquals(2, calls.size());
        assertEquals(List.of("a-model", "a-model"), attempts.stream().map(e -> e.context().getTarget()).toList());
    }

    @Test
    void delayedFailureCannotFallBackToARevokedTarget() throws Exception {
        publish(1, true, Map.of("a", 1, "b", 1));
        firstThrottled.set(true);
        holdStatus.set(true);
        MockServerWebExchange exchange = request(CHAT);
        CompletableFuture<Void> inFlight = execute(exchange, "alpha").toFuture();
        try {
            statusRequested.asMono().block(TIMEOUT);
            publish(2, false, Map.of("a", 1, "b", 1));
            sendStatus.tryEmitEmpty();
            inFlight.get(TIMEOUT.toMillis(), TimeUnit.MILLISECONDS);
            assertEquals(429, exchange.getResponse().getStatusCode().value());
            assertEquals(1, calls.size());
            assertEquals(1, attempts.size());
            assertEquals(1L, attempts.get(0).context().getModelRoute().revision());
        } finally {
            inFlight.cancel(true);
        }
    }

    @Test
    void delayedThrottleOnAnExistingTargetCarriesIntoItsPublishedReplacement() throws Exception {
        publish(1, true, Map.of("a", 1));
        firstThrottled.set(true);
        holdStatus.set(true);
        MockServerWebExchange exchange = request(CHAT);
        CompletableFuture<Void> call = execute(exchange, "alpha").toFuture();
        try {
            statusRequested.asMono().block(TIMEOUT);
            publish(2, true, Map.of("a", 2));
            sendStatus.tryEmitEmpty();
            call.get(TIMEOUT.toMillis(), TimeUnit.MILLISECONDS);
            assertEquals(429, exchange.getResponse().getStatusCode().value());
            firstThrottled.set(false);
            assertEquals(503, status(CHAT, "alpha"));
            assertEquals(200, status(CHAT, "beta"));
            assertEquals(2, calls.size());
        } finally {
            call.cancel(true);
        }
    }

    @Test
    void failureAfterTheFirstSseBytesNeverAppendsAnotherTargetsOutput() throws IOException {
        publish(1, true, Map.of("a", 1, "b", 1));
        openStream.set(true);
        MockServerWebExchange exchange = request(CHAT.replace("\"messages\"", "\"stream\":true,\"messages\""));
        List<String> delivered = new CopyOnWriteArrayList<>();
        exchange.getResponse().setWriteHandler(body -> body.doOnNext(buffer -> {
            delivered.add(buffer.toString(StandardCharsets.UTF_8));
            DataBufferUtils.release(buffer);
            firstBodyWritten.tryEmitEmpty();
        }).then());
        StepVerifier.create(execute(exchange, "alpha"))
                .then(() -> firstBodyWritten.asMono().block(TIMEOUT))
                .then(() -> breakStream.tryEmitEmpty())
                .expectError()
                .verify(TIMEOUT);
        assertTrue(String.join("", delivered).contains("first"));
        assertEquals(1, calls.size());
        assertEquals(1, attempts.size());
        assertEquals("a", attempts.get(0).context().getModelRoute().targetId());
    }

    @Test
    void modelDiscoveryListsOnlyGrantedAliasesWithoutDispatchingOrAdvancingThePool() throws IOException {
        AiModelRoutingPolicy policy = new AiModelRoutingPolicy(1, Map.of("a", target("a", "openai", first, true),
                "b", target("b", "deepseek", second, true)), Map.of("alpha", Map.of("zeta", Map.of("a", 1), ALIAS, Map.of("a", 1, "b", 2)),
                "beta", Map.of("private", Map.of("b", 1))));
        enableDiscovery(policy);
        MockServerWebExchange exchange = discover("alpha");
        assertEquals(200, exchange.getResponse().getStatusCode().value());
        assertEquals(MediaType.APPLICATION_JSON, exchange.getResponse().getHeaders().getContentType());
        assertEquals("no-store", exchange.getResponse().getHeaders().getCacheControl());
        assertEquals("{\"object\":\"list\",\"data\":[{\"id\":\"assistant\",\"object\":\"model\",\"created\":0,\"owned_by\":\"shenyu\"},"
                + "{\"id\":\"zeta\",\"object\":\"model\",\"created\":0,\"owned_by\":\"shenyu\"}]}", exchange.getResponse().getBodyAsString().block(TIMEOUT));
        assertEquals("{\"object\":\"list\",\"data\":[]}", discover("unlisted").getResponse().getBodyAsString().block(TIMEOUT));
        assertEquals(403, discover(null).getResponse().getStatusCode().value());
        assertTrue(calls.isEmpty());
        assertTrue(attempts.isEmpty());
        assertTrue(terminals.isEmpty());
        verifyNoInteractions(transport);
        assertEquals(200, status(CHAT, "alpha"));
        assertEquals(List.of("a:/v1/chat/completions:a-model:Bearer a-key"), calls);
    }

    @Test
    void discoveryStillChecksAuthorizationWhenStreamCapacityIsFull() throws IOException {
        try (AiStreamRetirement retirement = new AiStreamRetirement(Duration.ZERO, 1)) {
            configureProxy(retirement);
            publish(1, true, Map.of("a", 1));
            enableDiscovery(handler.scopedHandle(selector).getModelRouting());
            handler.handlerPlugin(PluginData.builder().namespaceId("other").config("{\"protocol\":\"openai-responses\"}").build());
            StepVerifier.create(retirement.track(selector, new RuleData(), session -> Mono.never()))
                    .then(() -> {
                        assertEquals(503, status(CHAT, "alpha"));
                        assertEquals(403, discover(null).getResponse().getStatusCode().value());
                        MockServerWebExchange exchange = discover("alpha");
                        assertEquals(200, exchange.getResponse().getStatusCode().value());
                        assertTrue(exchange.getResponse().getBodyAsString().block(TIMEOUT).contains(ALIAS));
                        assertEquals(1, retirement.size());
                        verifyNoInteractions(transport);
                    })
                    .thenCancel().verify(TIMEOUT);
            assertEquals(0, retirement.size());
        }
    }

    @Test
    void discoveryChecksProxyKeysWithoutStartingAnLlmObservation() throws IOException {
        publish(1, true, Map.of("a", 1));
        enableDiscovery(handler.scopedHandle(selector).getModelRouting(), Map.of("proxyEnabled", "true"));
        assertEquals(401, discover("alpha").getResponse().getStatusCode().value());
        AgentRuntimeMetrics metrics = mock(AgentRuntimeMetrics.class);
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/v1/models/")
                .header(Constants.X_API_KEY, "discovery-key"));
        exchange.getAttributes().put(AgentRuntimeMetrics.KEY, metrics);
        AiProxyApiKeyCache keys = AiProxyApiKeyCache.getInstance();
        keys.cache(ProxyApiKeyData.builder().id("id").selectorId(selector.getId()).proxyApiKey("discovery-key").realApiKey("key").enabled(true).build());
        try {
            execute(exchange, "alpha").block(TIMEOUT);
            assertEquals(200, exchange.getResponse().getStatusCode().value());
            assertTrue(terminals.isEmpty());
            verifyNoInteractions(metrics, transport);
        } finally {
            keys.removeBySelectorId(selector.getId());
        }
    }

    @Test
    void discoveryAcceptsBearerOnlyAfterSelectorOptIn() throws IOException {
        publish(1, true, Map.of("a", 1));
        AiModelRoutingPolicy policy = handler.scopedHandle(selector).getModelRouting();
        enableDiscovery(policy, Map.of("proxyEnabled", "true"));
        AiProxyApiKeyCache keys = AiProxyApiKeyCache.getInstance();
        keys.cache(ProxyApiKeyData.builder().id("mapping-id").selectorId(selector.getId()).proxyApiKey("discovery-key").realApiKey("key").enabled(true).build());
        try {
            MockServerWebExchange disabled = MockServerWebExchange.from(MockServerHttpRequest.get("/v1/models")
                    .header(HttpHeaders.AUTHORIZATION, "Bearer discovery-key"));
            execute(disabled, "alpha").block(TIMEOUT);
            assertEquals(401, disabled.getResponse().getStatusCode().value());
            StepVerifier.create(disabled.getResponse().getBody()).verifyComplete();

            enableDiscovery(policy, Map.of("proxyEnabled", "true", "proxyBearerEnabled", true));
            MockServerWebExchange accepted = MockServerWebExchange.from(MockServerHttpRequest.get("/v1/models")
                    .header(HttpHeaders.AUTHORIZATION, "Bearer discovery-key"));
            execute(accepted, "alpha").block(TIMEOUT);
            assertEquals(200, accepted.getResponse().getStatusCode().value());
            assertEquals(ALIAS, JSON.readTree(accepted.getResponse().getBodyAsString().block(TIMEOUT)).at("/data/0/id").asText());
            assertTrue(terminals.isEmpty());
            verifyNoInteractions(transport);
        } finally {
            keys.removeBySelectorId(selector.getId());
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"Bearer other-key", "Bearer discovery-key extra", "Basic discovery-key"})
    void discoveryRejectsConflictingOrMalformedBearerEvenWithAValidProxyKey(final String authorization) throws IOException {
        publish(1, true, Map.of("a", 1));
        enableDiscovery(handler.scopedHandle(selector).getModelRouting(), Map.of("proxyEnabled", "true", "proxyBearerEnabled", true));
        AiProxyApiKeyCache keys = AiProxyApiKeyCache.getInstance();
        keys.cache(ProxyApiKeyData.builder().id("mapping-id").selectorId(selector.getId()).proxyApiKey("discovery-key").realApiKey("key").enabled(true).build());
        try {
            MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/v1/models")
                    .header(Constants.X_API_KEY, "discovery-key").header(HttpHeaders.AUTHORIZATION, authorization));
            execute(exchange, "alpha").block(TIMEOUT);
            assertEquals(401, exchange.getResponse().getStatusCode().value());
            StepVerifier.create(exchange.getResponse().getBody()).verifyComplete();
            assertTrue(terminals.isEmpty());
            verifyNoInteractions(transport);
        } finally {
            keys.removeBySelectorId(selector.getId());
        }
    }

    @Test
    void discoveryUsesTheIdentityOfAnExistingGatewayObservation() throws IOException {
        publish(1, true, Map.of("a", 1));
        enableDiscovery(handler.scopedHandle(selector).getModelRouting());
        AgentRequestContext identity = new AgentRequestContext("request-id", "llm", "gateway", "rule").withIdentity("alpha", "subject");
        AiRequestObservation owner = new AiRequestObservation(terminals::add, identity);
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/v1/models"));
        execute(exchange, null).contextWrite(context -> context.put(AiRequestObservation.REACTOR_KEY, owner)).block(TIMEOUT);
        assertEquals(200, exchange.getResponse().getStatusCode().value());
        assertEquals(ALIAS, JSON.readTree(exchange.getResponse().getBodyAsString().block(TIMEOUT)).at("/data/0/id").asText());
        assertTrue(terminals.isEmpty());
        owner.finish(SignalType.ON_COMPLETE, 200);
        assertEquals(1, terminals.size());
        assertEquals(0, terminals.get(0).attemptCount());
        assertNotNull(terminals.get(0).downstreamFlushMillis());
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void discoveryListsTextTargetsRegardlessOfStreamingDefault(final boolean stream) throws IOException {
        AiModelRoutingPolicy.Target textOnly = new AiModelRoutingPolicy.Target("openai", "http://127.0.0.1:" + first.port(), "a-model",
                "a", "v1", true, cooldownMillis, Set.of(OpenAiChat.NAME), Set.of("TEXT_INPUT", "TEXT_OUTPUT"));
        AiModelRoutingPolicy policy = new AiModelRoutingPolicy(1, Map.of("a", textOnly), Map.of("alpha", Map.of(ALIAS, Map.of("a", 1))));
        enableDiscovery(policy, Map.of("stream", stream));
        assertEquals(ALIAS, JSON.readTree(discover("alpha").getResponse().getBodyAsString().block(TIMEOUT)).at("/data/0/id").asText());
        assertEquals(400, status(CHAT.replace("\"messages\"", "\"stream\":true,\"messages\""), "alpha"));
        verifyNoInteractions(transport);
        assertEquals(200, status(CHAT.replace("\"messages\"", "\"stream\":false,\"messages\""), "alpha"));
    }

    @Test
    void discoveryDistinguishesUnknownProtocolsFromEmptyResults() throws IOException {
        publish(1, true, Map.of("a", 1));
        AiModelRoutingPolicy policy = handler.scopedHandle(selector).getModelRouting();
        enableDiscovery(policy, Map.of("protocol", "unknown"));
        assertEquals(503, discover("alpha").getResponse().getStatusCode().value());
        enableDiscovery(policy, Map.of("protocol", OpenAiResponses.NAME));
        MockServerWebExchange exchange = discover("alpha");
        assertEquals(200, exchange.getResponse().getStatusCode().value());
        assertEquals("{\"object\":\"list\",\"data\":[]}", exchange.getResponse().getBodyAsString().block(TIMEOUT));
        verifyNoInteractions(transport);
    }

    @Test
    void modelDiscoveryHonorsPromptAndProtocolConstraints() throws IOException {
        publish(1, true, Map.of("a", 1));
        enableDiscovery(handler.scopedHandle(selector).getModelRouting());
        MockServerWebExchange conflict = MockServerWebExchange.from(MockServerHttpRequest.get("/v1/models"));
        conflict.getAttributes().put(Constants.AI_REQUIRED_CLIENT_PROTOCOL, OpenAiResponses.NAME);
        execute(conflict, "alpha").block(TIMEOUT);
        assertEquals(403, conflict.getResponse().getStatusCode().value());
        MockServerWebExchange filtered = MockServerWebExchange.from(MockServerHttpRequest.get("/v1/models"));
        AiPromptRequestFacts.Revision revision = new AiPromptRequestFacts.Revision("summary", "v1", "digest", "model-family", Map.of());
        filtered.getAttributes().put(AiPromptRequestFacts.EXCHANGE_ATTRIBUTE, new AiPromptRequestFacts("orders", "alpha", revision, Set.of("b-model"), 1));
        execute(filtered, "alpha").block(TIMEOUT);
        assertEquals("{\"object\":\"list\",\"data\":[]}", filtered.getResponse().getBodyAsString().block(TIMEOUT));
        assertTrue(calls.isEmpty());
    }

    @Test
    void discoveryOnlyHandlesTheEnabledSelectorAndModelsPath() throws IOException {
        publish(1, true, Map.of("a", 1));
        assertEquals(400, discover("alpha").getResponse().getStatusCode().value());
        AiModelRoutingPolicy policy = handler.scopedHandle(selector).getModelRouting();
        enableDiscovery(policy);
        final AiProxyHandle enabled = handler.scopedHandle(selector);
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/v1/models").body(CHAT));
        execute(exchange, "alpha").block(TIMEOUT);
        assertEquals(405, exchange.getResponse().getStatusCode().value());
        assertEquals(Set.of(HttpMethod.GET), exchange.getResponse().getHeaders().getAllow());
        MockServerWebExchange other = MockServerWebExchange.from(MockServerHttpRequest.get("/v1/models/extra"));
        execute(other, "alpha").block(TIMEOUT);
        assertEquals(400, other.getResponse().getStatusCode().value());
        publish(1, true, Map.of("a", 1));
        assertThrows(AiProxyException.class, () -> handler.routing(selector, enabled));
        assertEquals(400, discover("alpha").getResponse().getStatusCode().value());
        assertTrue(calls.isEmpty());
    }

    private MockServerWebExchange discover(final String tenant) {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/v1/models"));
        execute(exchange, tenant).block(TIMEOUT);
        return exchange;
    }

    private void enableDiscovery(final AiModelRoutingPolicy policy) throws IOException {
        enableDiscovery(policy, Map.of());
    }

    private void enableDiscovery(final AiModelRoutingPolicy policy, final Map<String, Object> options) throws IOException {
        Map<String, Object> settings = new HashMap<>(options);
        settings.put("modelRouting", policy);
        settings.put("modelDiscoveryEnabled", true);
        selector.setHandle(JSON.writeValueAsString(settings));
        sync.onSelectorSubscribe(selector);
        await().atMost(TIMEOUT).ignoreExceptions().untilAsserted(() ->
                assertEquals(policy, handler.routing(selector, handler.scopedHandle(selector)).policy()));
    }

    private void publish(final long revision, final boolean secondEnabled, final Map<String, Integer> members) throws IOException {
        AiModelRoutingPolicy policy = new AiModelRoutingPolicy(revision, Map.of("a", target("a", "openai", first, true),
                "b", target("b", "deepseek", second, secondEnabled)), Map.of("alpha", Map.of(ALIAS, members), "beta", Map.of(ALIAS, Map.of("a", 1))));
        selector.setHandle(JSON.writeValueAsString(Map.of("modelRouting", policy)));
        sync.onSelectorSubscribe(selector);
        await().atMost(TIMEOUT).ignoreExceptions().untilAsserted(() ->
                assertEquals(revision, handler.routing(selector, handler.scopedHandle(selector)).policy().revision()));
    }

    private AiModelRoutingPolicy.Target target(final String id, final String provider, final DisposableServer server, final boolean enabled) {
        return new AiModelRoutingPolicy.Target(provider, "http://127.0.0.1:" + server.port(), id + "-model", id, "v1",
                enabled, cooldownMillis, Set.of(OpenAiChat.NAME), TEXT);
    }

    private void writeCredential(final String id, final String provider, final DisposableServer server) throws IOException {
        Path directory = Files.createDirectory(mount.resolve(id));
        Files.write(directory.resolve("v1.json"), JSON.writeValueAsBytes(Map.of("name", "model-router", "namespaceId", "orders", "provider", provider,
                "endpoint", "http://127.0.0.1:" + server.port(), "credentialRef", id, "credentialVersion", "v1", "apiKey", id + "-key")));
    }

    private DisposableServer vendor(final String id) {
        return HttpServer.create().host("127.0.0.1").port(0).handle((request, response) -> request.receive().aggregate().asString().flatMap(body -> {
            String model = parseModel(body);
            if (request.requestHeaders().contains(Constants.X_API_KEY) || body.contains(PROXY_KEY)) {
                forwardedProxyKey.set(true);
            }
            calls.add(id + ":" + request.uri() + ":" + model + ":" + request.requestHeaders().get("Authorization"));
            if ("a".equals(id) && firstUnavailableOnce.compareAndSet(true, false)) {
                return response.status(503).header("Content-Type", "application/json").sendString(Mono.just("{}")).then();
            }
            if ("a".equals(id) && firstThrottled.get()) {
                statusRequested.tryEmitEmpty();
                Mono<Void> release = holdStatus.get() ? sendStatus.asMono() : Mono.empty();
                return release.then(Mono.defer(() -> response.status(429).header("Content-Type", "application/json").sendString(Mono.just("{}")).then()));
            }
            if (openStream.get()) {
                response.withConnection(connection -> connection.onDispose(() -> upstreamClosed.tryEmitEmpty()));
                String event = "data: {\"id\":\"one\",\"choices\":[{\"index\":0,\"delta\":{\"content\":\"first\"}}]}\n\n";
                Flux<String> chunks = Flux.just(event).concatWith(breakStream.asMono().then(Mono.error(new IllegalStateException("vendor closed"))));
                return response.header("Content-Type", "text/event-stream").sendString(chunks).then();
            }
            return response.header("Content-Type", "application/json").sendString(Mono.just(RESPONSE)).then();
        })).bindNow(TIMEOUT);
    }

    private String parseModel(final String body) {
        try {
            JsonNode payload = JSON.readTree(body);
            return payload.path("model").asText();
        } catch (IOException error) {
            throw new AssertionError(error);
        }
    }

    private int status(final String body, final String tenant) {
        MockServerWebExchange exchange = request(body);
        execute(exchange, tenant).block(TIMEOUT);
        return exchange.getResponse().getStatusCode().value();
    }

    private MockServerWebExchange request(final String body) {
        // Chat admission must ignore this caller-supplied tenant, including when trusted identity is missing.
        return MockServerWebExchange.from(MockServerHttpRequest.post("/models").header("X-Tenant-Id", "alpha").body(body));
    }

    private Mono<Void> execute(final MockServerWebExchange exchange, final String tenant) {
        Mono<Void> call = plugin.doExecute(exchange, mock(ShenyuPluginChain.class), selector, new RuleData());
        if (Objects.isNull(tenant)) {
            return call;
        }
        AgentRequestContext trusted = new AgentRequestContext("request-id", "llm", selector.getId(), "rule").withIdentity(tenant, "subject");
        return call.contextWrite(context -> context.put(AgentRequestContext.REACTOR_KEY, trusted));
    }
}
