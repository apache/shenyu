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

import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import org.apache.shenyu.common.ai.AiNormalizedRequestView;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.ProxyApiKeyData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.AiProxyHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AiCallOutcome;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.common.metrics.AiTerminalEvent;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.common.view.AiRequestViewOperations;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiProxyApiKeyCache;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiProxyPluginHandler;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAi;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAiCompatible;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyEngine;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyRetryProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.config.AiProxyConfigService;
import org.apache.shenyu.plugin.ai.proxy.enhanced.subscriber.CommonAiProxyApiKeyDataSubscriber;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransport;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiTransportException;
import org.apache.shenyu.plugin.ai.protocol.AiProtocols;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.ArgumentCaptor;
import org.slf4j.LoggerFactory;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.core.io.buffer.DefaultDataBufferFactory;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.SignalType;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.TimeoutException;

import static org.apache.shenyu.plugin.ai.proxy.enhanced.AiProxyTestUtils.protocolRouteResolver;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Compatibility tests through AiProxyEngine instead of Spring AI clients.
 */
class AiProxyPluginTest {

    private static final String SELECTOR_ID = "selector-test";

    private static final String REQUEST_BODY = "{\"messages\":[{\"role\":\"user\",\"content\":\"Hello\"}],\"unknown\":42}";

    private final AiProxyPluginHandler handler = new AiProxyPluginHandler();

    private final SelectorData selector = new SelectorData();

    private final RuleData rule = new RuleData();

    private final List<AiUpstreamRequest> requests = new ArrayList<>();

    private AiProxyHandle handle;

    private MockServerWebExchange exchange;

    @BeforeEach
    void setUp() {
        selector.setId(SELECTOR_ID);
        handle = new AiProxyHandle();
        handle.setProvider("OpenAI");
        handle.setBaseUrl("https://main.example");
        handle.setApiKey("primary-key");
        handle.setModel("primary-model");
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test").body(REQUEST_BODY));
    }

    @AfterEach
    void cleanup() {
        AiProxyApiKeyCache.getInstance().refresh();
        handler.getSelectorCachedHandle().removeHandle(CacheKeyUtils.INST.getKey(SELECTOR_ID, Constants.DEFAULT_RULE));
    }

    @Test
    void testExecuteSuccess() throws Exception {
        AiProxyPlugin plugin = plugin(request -> Mono.just(response(201, "{\"choices\":[],\"vendor\":true}")));
        StepVerifier.create(execute(plugin)).verifyComplete();
        assertEquals(HttpStatus.CREATED, exchange.getResponse().getStatusCode());
        assertEquals("{\"choices\":[],\"vendor\":true}", exchange.getResponse().getBodyAsString().block());
        assertEquals("retained", exchange.getResponse().getHeaders().getFirst("X-Upstream"));
        JsonNode forwarded = new ObjectMapper().readTree(requests.get(0).getBody());
        assertEquals("primary-model", forwarded.get("model").asText());
        assertEquals(42, forwarded.get("unknown").asInt());
        assertEquals("Hello", forwarded.get("messages").get(0).get("content").asText());
    }

    @Test
    void ruleGenerationDefaultsAreAppliedThroughTheRealPluginAndEngine() throws Exception {
        rule.setId("rule-generation");
        rule.setSelectorId(SELECTOR_ID);
        rule.setHandle("{\"generationOverrides\":{\"model\":\"rule-model\",\"temperature\":0.25,\"maxTokens\":12}}");
        handler.handlerRule(rule);
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test").body(
                "{\"messages\":[{\"role\":\"user\",\"content\":\"hello\"}],\"model\":\"client-model\",\"temperature\":1.5,\"max_tokens\":99}"));
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "{}"))))).verifyComplete();
        JsonNode outgoing = new ObjectMapper().readTree(requests.get(0).getBody());
        assertEquals("rule-model", outgoing.get("model").asText());
        assertEquals(0.25, outgoing.get("temperature").asDouble());
        assertEquals(12, outgoing.get("max_completion_tokens").asInt());
        assertEquals(List.of("Bearer primary-key"), requests.get(0).getHeaders().get("Authorization"));
        assertEquals("primary-model", handle.getModel(), "cached Selector config is not request-owned");
        assertEquals("rule-model", handler.getRuleOverrides(SELECTOR_ID, rule.getId()).model());
    }

    @Test
    void ruleClearingRestoresRequestValuesAndExplicitClientGenerationFieldsStillWin() throws Exception {
        rule.setId("rule-generation");
        rule.setSelectorId(SELECTOR_ID);
        rule.setHandle("{\"generationOverrides\":{\"model\":null,\"temperature\":null,\"maxTokens\":null,\"stream\":true}}");
        handler.handlerRule(rule);
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test").body(
                "{\"messages\":[{\"role\":\"user\",\"content\":\"hello\"}],\"model\":\"request-model\",\"temperature\":1.5,\"max_tokens\":99,\"stream\":false}"));
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "{}"))))).verifyComplete();
        JsonNode outgoing = new ObjectMapper().readTree(requests.get(0).getBody());
        assertEquals("request-model", outgoing.get("model").asText());
        assertEquals(1.5, outgoing.get("temperature").asDouble());
        assertEquals(99, outgoing.get("max_completion_tokens").asInt());
        assertFalse(outgoing.get("stream").asBoolean());
    }

    @Test
    void ruleStreamDefaultIsUsedOnlyWhenClientOmitsItAndCanBeExplicitlyCleared() throws Exception {
        handle.setStream(true);
        rule.setId("rule-generation");
        rule.setSelectorId(SELECTOR_ID);
        rule.setHandle("{\"generationOverrides\":{\"stream\":true}}");
        handler.handlerRule(rule);
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "data: [DONE]\n\n"))))).verifyComplete();
        assertTrue(new ObjectMapper().readTree(requests.get(0).getBody()).get("stream").asBoolean());
        rule.setHandle("{\"generationOverrides\":{\"stream\":null}}");
        handler.handlerRule(rule);
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test").body(REQUEST_BODY));
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "{}"))))).verifyComplete();
        assertFalse(new ObjectMapper().readTree(requests.get(1).getBody()).path("stream").asBoolean());
    }

    @Test
    void invalidRuleUpdatesRetainPriorStateAndRemovalCannotAffectAnotherSelector() {
        rule.setId("rule-generation");
        rule.setSelectorId(SELECTOR_ID);
        rule.setHandle("{\"generationOverrides\":{\"model\":\"rule-model\"}}");
        handler.handlerRule(rule);
        var previous = handler.getRuleOverrides(SELECTOR_ID, rule.getId());
        rule.setHandle("{\"generationOverrides\":{\"apiKey\":\"FAKE_SECRET\"}}");
        handler.handlerRule(rule);
        assertSame(previous, handler.getRuleOverrides(SELECTOR_ID, rule.getId()));
        assertTrue(handler.getRuleOverrides("another-selector", rule.getId()).specified().isEmpty());
        handler.removeRule(rule);
        assertTrue(handler.getRuleOverrides(SELECTOR_ID, rule.getId()).specified().isEmpty());
        rule.setHandle("{\"generationOverrides\":{\"model\":\"new-model\"}}");
        handler.handlerRule(rule);
        handler.removeSelector(selector);
        assertTrue(handler.getRuleOverrides(SELECTOR_ID, rule.getId()).specified().isEmpty());
        handler.handlerRule(rule);
        handler.removePlugin(new PluginData());
        assertTrue(handler.getRuleOverrides(SELECTOR_ID, rule.getId()).specified().isEmpty());
    }

    @Test
    void nativeClientCredentialsDoNotEnablePassthroughOnAnExistingSelector() {
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/vendor/v1/messages?key=client-query-key")
                .header("Authorization", "Bearer client-key").header("x-api-key", "client-header-key").body(REQUEST_BODY));
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "{}"))))).verifyComplete();

        assertEquals(HttpStatus.OK, exchange.getResponse().getStatusCode());
        assertEquals(1, requests.size());
        AiUpstreamRequest upstream = requests.get(0);
        assertEquals("https://main.example/v1/chat/completions", upstream.getUri().toString());
        assertEquals(List.of("Bearer primary-key"), upstream.getHeaders().get("Authorization"));
        assertFalse(upstream.getHeaders().keySet().stream().anyMatch(Constants.X_API_KEY::equalsIgnoreCase));
    }

    @ParameterizedTest
    @ValueSource(ints = {400, 401, 429, 500, 503})
    void forwardsUpstreamErrorsAndHeaders(final int status) {
        AiProxyPlugin plugin = plugin(request -> Mono.just(response(status, "{\"error\":\"upstream\",\"vendor\":true}")));
        StepVerifier.create(execute(plugin)).verifyComplete();
        assertEquals(status, exchange.getResponse().getStatusCode().value());
        assertEquals("{\"error\":\"upstream\",\"vendor\":true}", exchange.getResponse().getBodyAsString().block());
        assertEquals(status == 429 || status >= 500 ? 4 : 1, requests.size());
    }

    @Test
    void testExecuteWithDynamicFallback() throws Exception {
        handle.setFallbackConfig(fallback("admin"));
        handle.setDynamicFallbackEnabled(true);
        AiProxyHandle.FallbackConfig dynamic = fallback("dynamic");
        dynamic.setMaxTokens(12);
        handle.setFallbackTargets(Map.of("dynamic", dynamic));
        String body = REQUEST_BODY.substring(0, REQUEST_BODY.length() - 1) + ",\"fallbackConfig\":{\"target\":\"dynamic\"}}";
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test").body(body));
        AiProxyPlugin plugin = plugin(request -> Mono.just(request.getUri().getHost().equals("main.example") ? response(500, "busy") : response(200, "fallback")));
        StepVerifier.create(execute(plugin)).verifyComplete();
        assertEquals(5, requests.size());
        AiUpstreamRequest request = requests.get(4);
        assertEquals("dynamic.example", request.getUri().getHost());
        assertEquals(List.of("Bearer dynamic-key"), request.getHeaders().get("Authorization"));
        JsonNode forwarded = new ObjectMapper().readTree(request.getBody());
        assertEquals("dynamic-model", forwarded.get("model").asText());
        assertEquals(12, forwarded.get("max_tokens").asInt());
        assertFalse(forwarded.has("fallbackConfig"));
        assertEquals("fallback", exchange.getResponse().getBodyAsString().block());
    }

    @Test
    void testExecuteWithAdminFallback() {
        handle.setFallbackConfig(fallback("admin"));
        AiProxyPlugin plugin = plugin(request -> Mono.just(request.getUri().getHost().equals("main.example") ? response(500, "bad") : response(202, "admin")));
        StepVerifier.create(execute(plugin)).verifyComplete();
        assertEquals(5, requests.size());
        assertEquals("admin.example", requests.get(4).getUri().getHost());
        assertEquals(List.of("Bearer admin-key"), requests.get(4).getHeaders().get("Authorization"));
        assertEquals(HttpStatus.ACCEPTED, exchange.getResponse().getStatusCode());
    }

    @Test
    void testExecuteWithBlankProtocolResolvedFromRequestPath() {
        // a fresh handler carries no global defaults, so a blank selector protocol reaches the engine blank
        handle.setProtocol("");
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/v1/responses").body("{\"input\":\"hello\"}"));
        AiProxyEngine engine = mock(AiProxyEngine.class);
        when(engine.execute(any(), any(JsonNode.class), any(), any(), any())).thenReturn(Mono.empty());
        handler.getSelectorCachedHandle().cachedHandle(CacheKeyUtils.INST.getKey(SELECTOR_ID, Constants.DEFAULT_RULE), handle);
        AiProxyPlugin plugin = new AiProxyPlugin(new AiProxyConfigService(handler), engine, handler, null);
        StepVerifier.create(execute(plugin)).verifyComplete();
        ArgumentCaptor<JsonNode> payloadCaptor = ArgumentCaptor.forClass(JsonNode.class);
        ArgumentCaptor<AiCommonConfig> configCaptor = ArgumentCaptor.forClass(AiCommonConfig.class);
        verify(engine).execute(any(), payloadCaptor.capture(), configCaptor.capture(), any(), any());
        assertEquals("openai-responses", configCaptor.getValue().getProtocol());
        assertEquals("hello", payloadCaptor.getValue().get("input").asText());
    }

    @Test
    void blankProtocolPublishesTheResolvedIdentityOnTheView() {
        handle.setProtocol("");
        // the path resolves responses even though the body keeps the chat shape
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/v1/responses").body(REQUEST_BODY));
        AiProxyEngine engine = mock(AiProxyEngine.class);
        when(engine.execute(any(), any(JsonNode.class), any(), any(), any())).thenReturn(Mono.empty());
        handler.getSelectorCachedHandle().cachedHandle(CacheKeyUtils.INST.getKey(SELECTOR_ID, Constants.DEFAULT_RULE), handle);
        AiProxyPlugin plugin = new AiProxyPlugin(new AiProxyConfigService(handler), engine, handler, null);
        StepVerifier.create(execute(plugin)).verifyComplete();

        AiNormalizedRequestView view = AiRequestViewOperations.snapshot(exchange).orElseThrow();
        assertEquals("openai-responses", view.protocol());
        assertFalse(view.supported());
    }

    @Test
    void configuredProtocolStaysAuthoritativeAndReportsADetectionMismatch() {
        Logger logger = (Logger) LoggerFactory.getLogger(AiProxyPlugin.class);
        ListAppender<ILoggingEvent> messages = new ListAppender<>();
        messages.start();
        logger.addAppender(messages);
        try {
            // a preceding AI plugin already published the detected identity
            handle.setProtocol(AiProtocols.OPENAI_CHAT);
            exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/v1/responses").body(REQUEST_BODY));
            exchange.getAttributes().put(Constants.AI_PROTOCOL, AiProtocols.OPENAI_RESPONSES);
            AiProxyEngine engine = mock(AiProxyEngine.class);
            when(engine.execute(any(), any(JsonNode.class), any(), any(), any())).thenReturn(Mono.empty());
            handler.getSelectorCachedHandle().cachedHandle(CacheKeyUtils.INST.getKey(SELECTOR_ID, Constants.DEFAULT_RULE), handle);
            AiProxyPlugin plugin = new AiProxyPlugin(new AiProxyConfigService(handler), engine, handler, null);
            StepVerifier.create(execute(plugin)).verifyComplete();

            ArgumentCaptor<AiCommonConfig> configCaptor = ArgumentCaptor.forClass(AiCommonConfig.class);
            verify(engine).execute(any(), any(JsonNode.class), configCaptor.capture(), any(), any());
            assertEquals(AiProtocols.OPENAI_CHAT, configCaptor.getValue().getProtocol());
            assertTrue(messages.list.stream().map(ILoggingEvent::getFormattedMessage)
                    .anyMatch(message -> message.contains("contradicts") && message.contains("/v1/responses")));
        } finally {
            logger.detachAppender(messages);
            messages.stop();
        }
    }

    @Test
    void detectionMismatchIsNotReportedForACustomProtocol() {
        Logger logger = (Logger) LoggerFactory.getLogger(AiProxyPlugin.class);
        ListAppender<ILoggingEvent> messages = new ListAppender<>();
        messages.start();
        logger.addAppender(messages);
        try {
            // a custom protocol bean is outside the built-in descriptors, so detection cannot contradict it
            handle.setProtocol("custom-chat");
            exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/v1/responses").body(REQUEST_BODY));
            exchange.getAttributes().put(Constants.AI_PROTOCOL, AiProtocols.OPENAI_RESPONSES);
            AiProxyEngine engine = mock(AiProxyEngine.class);
            when(engine.execute(any(), any(JsonNode.class), any(), any(), any())).thenReturn(Mono.empty());
            handler.getSelectorCachedHandle().cachedHandle(CacheKeyUtils.INST.getKey(SELECTOR_ID, Constants.DEFAULT_RULE), handle);
            AiProxyPlugin plugin = new AiProxyPlugin(new AiProxyConfigService(handler), engine, handler, null);
            StepVerifier.create(execute(plugin)).verifyComplete();

            assertTrue(messages.list.stream().map(ILoggingEvent::getFormattedMessage)
                    .noneMatch(message -> message.contains("contradicts")));
        } finally {
            logger.detachAppender(messages);
            messages.stop();
        }
    }

    @ParameterizedTest
    @CsvSource({"false,proxy-valid,", "false,proxy-valid,Bearer unrelated", "true,proxy-valid,",
            "true,,bEaReR   proxy-valid", "true,proxy-valid,Bearer proxy-valid"})
    void testExecuteWithValidProxyApiKey(final boolean bearerEnabled, final String key, final String authorization) {
        handle.setProxyEnabled("true");
        handle.setProxyBearerEnabled(bearerEnabled);
        AiProxyApiKeyCache.getInstance().cache(ProxyApiKeyData.builder().id("internal-id").selectorId(SELECTOR_ID).proxyApiKey("proxy-valid")
                .realApiKey("real-key").enabled(true).build());
        MockServerHttpRequest.BodyBuilder builder = MockServerHttpRequest.post("/test");
        if (Objects.nonNull(key)) {
            builder.header(Constants.X_API_KEY, key);
        }
        if (Objects.nonNull(authorization)) {
            builder.header(HttpHeaders.AUTHORIZATION, authorization);
        }
        exchange = MockServerWebExchange.from(builder.body(REQUEST_BODY));
        List<org.apache.shenyu.common.audit.AgentInvocationAuditEvent> audits = new java.util.concurrent.CopyOnWriteArrayList<>();
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "ok")),
                org.apache.shenyu.common.audit.AgentInvocationAuditBridge.ai(null, audits::add)))).verifyComplete();
        org.awaitility.Awaitility.await().atMost(Duration.ofSeconds(5)).untilAsserted(() -> assertEquals(2, audits.size()));
        assertTrue(audits.stream().allMatch(event -> event.getApiKeyId().orElseThrow().equals("internal-id")));
        assertEquals(List.of("Bearer real-key"), requests.get(0).getHeaders().get("Authorization"));
        assertFalse(requests.get(0).getHeaders().containsKey(Constants.X_API_KEY));
        assertEquals("primary-key", handle.getApiKey());
    }

    @Test
    void testExecuteWithInvalidProxyApiKey() {
        handle.setProxyEnabled("true");
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test").header(Constants.X_API_KEY, "invalid").body(REQUEST_BODY));
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "unexpected"))))).verifyComplete();
        assertEquals(HttpStatus.UNAUTHORIZED, exchange.getResponse().getStatusCode());
        assertTrue(requests.isEmpty());
    }

    @ParameterizedTest
    @ValueSource(strings = {"Bearer other-key", "Bearer PROXY-VALID", "Bearer", "Bearer proxy-valid extra",
            "Bearer proxy-valid, Bearer other-key", "Basic proxy-valid", ""})
    void rejectsConflictingOrMalformedAuthorizationBeforeReadingTheBody(final String authorization) {
        handle.setProxyBearerEnabled(true);
        assertRejectedCredentials(MockServerHttpRequest.post("/test")
                .header(Constants.X_API_KEY, "proxy-valid").header(HttpHeaders.AUTHORIZATION, authorization), SELECTOR_ID);
    }

    @ParameterizedTest
    @CsvSource({"Authorization,Bearer proxy-valid", "X-API-KEY,proxy-valid"})
    void rejectsRepeatedProxyCredentials(final String header, final String value) {
        handle.setProxyBearerEnabled(true);
        assertRejectedCredentials(MockServerHttpRequest.post("/test").header(header, value, value), SELECTOR_ID);
    }

    @ParameterizedTest
    @CsvSource({"false,selector-test", "true,other-selector"})
    void bearerKeysRequireAnOptedInSelectorWithItsOwnMapping(final boolean enabled, final String mappingSelector) {
        handle.setProxyBearerEnabled(enabled);
        assertRejectedCredentials(MockServerHttpRequest.post("/test").header(HttpHeaders.AUTHORIZATION, "Bearer proxy-valid"), mappingSelector);
    }

    private void assertRejectedCredentials(final MockServerHttpRequest.BodyBuilder builder, final String mappingSelector) {
        handle.setProxyEnabled("true");
        AiProxyApiKeyCache.getInstance().cache(ProxyApiKeyData.builder().selectorId(mappingSelector).proxyApiKey("proxy-valid")
                .realApiKey("real-key").enabled(true).build());
        BodyProbe body = new BodyProbe();
        exchange = MockServerWebExchange.from(builder.body(body.flux(REQUEST_BODY)));
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "unexpected"))))).verifyComplete();
        assertEquals(HttpStatus.UNAUTHORIZED, exchange.getResponse().getStatusCode());
        StepVerifier.create(exchange.getResponse().getBody()).verifyComplete();
        assertBodyNotSubscribed(body);
        assertTrue(requests.isEmpty());
    }

    @Test
    void invalidProxyKeyRejectsBeforeReadingRequestBody() {
        handle.setProxyEnabled("true");
        BodyProbe body = new BodyProbe();
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test").header(Constants.X_API_KEY, "invalid")
                .body(body.flux(REQUEST_BODY)));
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "unexpected"))))).verifyComplete();
        assertEquals(HttpStatus.UNAUTHORIZED, exchange.getResponse().getStatusCode());
        assertBodyNotSubscribed(body);
        assertTrue(requests.isEmpty());
    }

    @Test
    void disabledProxyKeyRejectsBeforeReadingRequestBody() {
        handle.setProxyEnabled("true");
        AiProxyApiKeyCache.getInstance().cache(ProxyApiKeyData.builder().selectorId(SELECTOR_ID).proxyApiKey("proxy-disabled")
                .realApiKey("real-key").enabled(false).build());
        BodyProbe body = new BodyProbe();
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test").header(Constants.X_API_KEY, "proxy-disabled")
                .body(body.flux(REQUEST_BODY)));
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "unexpected"))))).verifyComplete();
        assertEquals(HttpStatus.UNAUTHORIZED, exchange.getResponse().getStatusCode());
        assertBodyNotSubscribed(body);
        assertTrue(requests.isEmpty());
    }

    @Test
    void missingProxyKeyIsUnauthorizedBeforeReadingRequestBody() {
        handle.setProxyEnabled("true");
        BodyProbe body = new BodyProbe();
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test").body(body.flux(REQUEST_BODY)));
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "unexpected"))))).verifyComplete();
        assertEquals(HttpStatus.UNAUTHORIZED, exchange.getResponse().getStatusCode());
        assertBodyNotSubscribed(body);
        assertTrue(requests.isEmpty());
    }

    @Test
    void invalidProxyKeyRejectsOversizedBodyWithoutAggregatingIt() {
        handle.setProxyEnabled("true");
        BodyProbe body = new BodyProbe();
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test").header(Constants.X_API_KEY, "invalid")
                .body(body.flux("x".repeat(5 * 1024 * 1024 + 1))));
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "unexpected"))))).verifyComplete();
        assertEquals(HttpStatus.UNAUTHORIZED, exchange.getResponse().getStatusCode());
        assertBodyNotSubscribed(body);
        assertTrue(requests.isEmpty());
    }

    @Test
    void validProxyKeyStillEnforcesBodyLimit() {
        handle.setProxyEnabled("true");
        AiProxyApiKeyCache.getInstance().cache(ProxyApiKeyData.builder().selectorId(SELECTOR_ID).proxyApiKey("proxy-valid")
                .realApiKey("real-key").enabled(true).build());
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test").header(Constants.X_API_KEY, "proxy-valid")
                .body("x".repeat(5 * 1024 * 1024 + 1)));
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "unexpected"))))).verifyComplete();
        assertEquals(HttpStatus.PAYLOAD_TOO_LARGE, exchange.getResponse().getStatusCode());
        assertTrue(requests.isEmpty());
    }

    @Test
    void testRequestBodyTooLarge() {
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test").body("x".repeat(5 * 1024 * 1024 + 1)));
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "unexpected"))))).verifyComplete();
        assertEquals(HttpStatus.PAYLOAD_TOO_LARGE, exchange.getResponse().getStatusCode());
        assertTrue(requests.isEmpty());
    }

    @ParameterizedTest
    @ValueSource(strings = {"", "invalid", "{}", "[]"})
    void invalidRequestBodiesAreRejectedBeforeUpstream(final String body) {
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test").body(body));
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "unexpected"))))).verifyComplete();
        assertEquals(HttpStatus.BAD_REQUEST, exchange.getResponse().getStatusCode());
        assertTrue(requests.isEmpty());
        AiNormalizedRequestView view = AiRequestViewOperations.snapshot(exchange).orElseThrow();
        assertFalse(view.supported());
        assertEquals(AiProtocols.OPENAI_CHAT, view.protocol());
        assertEquals(AiNormalizedRequestView.ViewKind.WIRE, view.viewKind());
    }

    @ParameterizedTest
    @ValueSource(strings = {"", " ", "{", "[]", "{\"input\":1,\"input\":2}", "{\"input\":\"hi\"} {}"})
    void rejectedBodySupersedesAnEarlierInspection(final String body) {
        handle.setProtocol("");
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/v1/responses").body(body));
        final AiNormalizedRequestView wire = AiRequestViewOperations.ensurePublished(exchange, "{\"input\":\"before\"}", null);
        AiRequestViewOperations.snapshotAndRecordInspection(exchange, "consumer");
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "unexpected"))))).verifyComplete();

        assertEquals(HttpStatus.BAD_REQUEST, exchange.getResponse().getStatusCode());
        assertTrue(requests.isEmpty());
        AiNormalizedRequestView view = AiRequestViewOperations.snapshot(exchange).orElseThrow();
        assertFalse(view.supported());
        assertEquals(AiProtocols.OPENAI_RESPONSES, view.protocol());
        assertEquals(wire.generation() + 1, view.generation());
        assertEquals(wire, AiRequestViewOperations.wireSnapshot(exchange).orElseThrow());
        assertFalse(AiRequestViewOperations.inspectionReport(exchange).get(0).current());
    }

    @Test
    void emptyPublisherKeepsTheCachedProtocolOnTheRejectedView() {
        handle.setProtocol("");
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test").build());
        exchange.getAttributes().put(Constants.AI_PROTOCOL, AiProtocols.OPENAI_RESPONSES);
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "unexpected"))))).verifyComplete();
        assertEquals(HttpStatus.BAD_REQUEST, exchange.getResponse().getStatusCode());
        assertTrue(requests.isEmpty());
        AiNormalizedRequestView view = AiRequestViewOperations.snapshot(exchange).orElseThrow();
        assertFalse(view.supported());
        assertEquals(AiProtocols.OPENAI_RESPONSES, view.protocol());
        assertEquals("request body is empty", view.unsupportedReason());
    }

    @Test
    void streamsWithoutWaitingForCompletionAndCancellationReachesTransport() {
        handle.setStream(true);
        AtomicBoolean cancelled = new AtomicBoolean();
        List<String> received = new ArrayList<>();
        exchange.getResponse().setWriteHandler(body -> body.doOnNext(buffer -> {
            received.add(buffer.toString(StandardCharsets.UTF_8));
            DataBufferUtils.release(buffer);
        }).then());
        AiProxyPlugin plugin = plugin(request -> Mono.just(new AiUpstreamResponse(200, Map.of(), Flux.just(bytes("data: {\"vendor\":true}\n\n"))
                .concatWith(Flux.never()).doOnCancel(() -> cancelled.set(true)))));
        StepVerifier.create(execute(plugin)).thenAwait(Duration.ofMillis(20)).thenCancel().verify(Duration.ofSeconds(3));
        assertEquals(List.of("data: {\"vendor\":true}\n\n"), received);
        assertTrue(cancelled.get());
        assertEquals("text/event-stream", exchange.getResponse().getHeaders().getFirst("Content-Type"));
    }

    @Test
    void explicitClientStreamFalseOverridesSelectorDefault() throws Exception {
        handle.setStream(true);
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test").body(REQUEST_BODY.substring(0, REQUEST_BODY.length() - 1) + ",\"stream\":false}"));
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "normal"))))).verifyComplete();
        assertEquals("normal", exchange.getResponse().getBodyAsString().block());
        assertFalse(new ObjectMapper().readTree(requests.get(0).getBody()).get("stream").asBoolean());
    }

    @Test
    void emitsDoneOnceAndPreservesUnknownSseFields() {
        handle.setStream(true);
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "data: {\"reasoning_content\":\"thought\",\"usage\":{},\"unknown\":true}\n\ndata: [DONE]\n\n"))))).verifyComplete();
        assertEquals("data: {\"reasoning_content\":\"thought\",\"usage\":{},\"unknown\":true}\n\ndata: [DONE]\n\n",
                exchange.getResponse().getBodyAsString().block());
    }

    @Test
    void errorsAfterCommitmentPropagateWithoutFallbackOrAnotherResponse() {
        handle.setStream(true);
        handle.setFallbackConfig(fallback("admin"));
        List<String> received = new ArrayList<>();
        exchange.getResponse().setWriteHandler(body -> body.doOnNext(buffer -> {
            received.add(buffer.toString(StandardCharsets.UTF_8));
            DataBufferUtils.release(buffer);
        }).then());
        AiProxyPlugin plugin = plugin(request -> Mono.just(new AiUpstreamResponse(200, Map.of(),
                Flux.just(bytes("data: {\"first\":true}\n\n")).concatWith(Flux.error(failure())))));
        StepVerifier.create(execute(plugin)).expectError(AiTransportException.class).verify();
        assertEquals(1, requests.size());
        assertEquals(List.of("data: {\"first\":true}\n\n"), received);
        assertEquals(HttpStatus.OK, exchange.getResponse().getStatusCode());
    }

    @Test
    void mapsConnectionFailureBeforeCommitmentToBadGateway() {
        StepVerifier.create(execute(plugin(request -> Mono.error(failure())))).verifyComplete();
        assertEquals(HttpStatus.BAD_GATEWAY, exchange.getResponse().getStatusCode());
        assertEquals(4, requests.size());
    }

    @Test
    void mapsOversizedRequestBeforeCommitmentToPayloadTooLarge() {
        AiTransportException failure = new AiTransportException(
                AiTransportException.Kind.REQUEST_TOO_LARGE, "request too large", null);
        StepVerifier.create(execute(plugin(request -> Mono.error(failure)))).verifyComplete();
        assertEquals(HttpStatus.PAYLOAD_TOO_LARGE, exchange.getResponse().getStatusCode());
        assertEquals(1, requests.size());
    }

    @Test
    void wrappedTimeoutKeepsTimeoutClassificationBeforeRecovery() {
        final List<AiTerminalEvent> events = new ArrayList<>();
        final AiProxyPlugin plugin = plugin(request -> Mono.error(new ShenyuException(new TimeoutException("upstream deadline"))), events::add);
        StepVerifier.create(execute(plugin)).verifyComplete();
        assertEquals(HttpStatus.BAD_REQUEST, exchange.getResponse().getStatusCode());
        assertEquals(AiCallOutcome.TIMEOUT, events.get(0).outcome());
    }

    @Test
    void filtersHopHeadersAndPreservesEndToEndHeaders() {
        AiProxyPlugin plugin = plugin(request -> Mono.just(new AiUpstreamResponse(200, Map.of("Connection", List.of("X-Hop"),
                "X-Hop", List.of("remove"), "Transfer-Encoding", List.of("chunked"), "X-End", List.of("keep")), Flux.just(bytes("ok")))));
        StepVerifier.create(execute(plugin)).verifyComplete();
        assertEquals("keep", exchange.getResponse().getHeaders().getFirst("X-End"));
        assertFalse(exchange.getResponse().getHeaders().containsKey("Connection"));
        assertFalse(exchange.getResponse().getHeaders().containsKey("X-Hop"));
        assertFalse(exchange.getResponse().getHeaders().containsKey("Transfer-Encoding"));
    }

    @Test
    void testGetOrderAndNamed() {
        AiProxyPlugin plugin = plugin(request -> Mono.empty());
        assertEquals(PluginEnum.AI_PROXY.getCode(), plugin.getOrder());
        assertEquals(PluginEnum.AI_PROXY.getName(), plugin.named());
    }

    @Test
    void standaloneSubscriptionsRemainAnonymousAndCannotRestoreExchangeIdentity() {
        final List<AiTerminalEvent> events = new ArrayList<>();
        final AiProxyPlugin plugin = plugin(request -> Mono.just(response(200, "{}")), events::add);
        final Mono<Void> execution = Mono.defer(() -> {
            // Each HTTP request owns its response; a committed response cannot be written twice.
            final MockServerWebExchange current = MockServerWebExchange.from(MockServerHttpRequest.post("/test").body(REQUEST_BODY));
            current.getAttributes().put(AgentRequestContext.EXCHANGE_ATTRIBUTE,
                    new AgentRequestContext("forged", "llm", null, null).withIdentity("forged-tenant", "forged-subject"));
            return plugin.doExecute(current, ignored -> Mono.empty(), selector, rule);
        });
        execution.block();
        execution.block();
        assertEquals(2, events.size());
        assertNull(events.get(0).context().getTenant());
        assertNull(events.get(0).context().getSubject());
        assertNull(events.get(1).context().getTenant());
        assertNull(events.get(1).context().getSubject());
        assertNotEquals("forged", events.get(0).context().getRequestId());
        assertNotEquals(events.get(0).context().getRequestId(), events.get(1).context().getRequestId());
    }

    @Test
    void standaloneProxyKeepsLogicalRequestIdAndRefreshesRouteIdentity() {
        final List<AiTerminalEvent> events = new ArrayList<>();
        final AiProxyPlugin plugin = plugin(request -> Mono.just(response(200, "{}")), events::add);
        final MockServerWebExchange current = MockServerWebExchange.from(
                MockServerHttpRequest.post("/test").body(REQUEST_BODY));
        final AgentRequestContext correlation = new AgentRequestContext(
                "correlation-id", "llm", "aiRequestId-selector", "aiRequestId-rule");
        rule.setId("proxy-rule");

        StepVerifier.create(plugin.doExecute(current, ignored -> Mono.empty(), selector, rule)
                        .contextWrite(context -> context.put(AgentRequestContext.REACTOR_KEY, correlation)))
                .verifyComplete();

        assertEquals(1, events.size());
        assertEquals("correlation-id", events.get(0).context().getRequestId());
        assertEquals(SELECTOR_ID, events.get(0).context().getSelectorId());
        assertEquals("proxy-rule", events.get(0).context().getRuleId());
    }

    @Test
    void standaloneProxyReplacesUnsafeExistingRequestId() {
        final List<AiTerminalEvent> events = new ArrayList<>();
        final AiProxyPlugin plugin = plugin(request -> Mono.just(response(200, "{}")), events::add);
        final MockServerWebExchange current = MockServerWebExchange.from(
                MockServerHttpRequest.post("/test").body(REQUEST_BODY));
        final AgentRequestContext unsafe = new AgentRequestContext(
                "bad id", "llm", "aiRequestId-selector", "aiRequestId-rule");
        rule.setId("proxy-rule");

        StepVerifier.create(plugin.doExecute(current, ignored -> Mono.empty(), selector, rule)
                        .contextWrite(context -> context.put(AgentRequestContext.REACTOR_KEY, unsafe)))
                .verifyComplete();

        assertEquals(1, events.size());
        assertNotEquals("bad id", events.get(0).context().getRequestId());
        assertTrue(AgentRequestContext.isReusableRequestId(events.get(0).context().getRequestId()));
    }

    @Test
    void gatewayStateIsReusedWithoutDoubleTerminalEmission() {
        final List<AiTerminalEvent> events = new ArrayList<>();
        final AiRequestObservation owner = new AiRequestObservation(events::add,
                new AgentRequestContext("gateway", "llm", "selector", "rule").withIdentity("tenant", "subject"));
        execute(plugin(request -> Mono.just(response(200, "{}")), event -> {
            throw new AssertionError("proxy must not publish a second logical event");
        })).contextWrite(context -> context.put(AiRequestObservation.REACTOR_KEY, owner)).block();
        assertTrue(events.isEmpty());
        owner.finish(SignalType.ON_COMPLETE, 200);
        assertEquals(1, events.size());
        assertEquals("subject", events.get(0).context().getSubject());
        assertEquals(1, events.get(0).attemptCount());
    }

    @Test
    void preExecutionApiKeyRejectionHasZeroAttempts() {
        final List<AiTerminalEvent> events = new ArrayList<>();
        handle.setProxyEnabled("true");
        execute(plugin(request -> Mono.error(new AssertionError("must not call upstream")), events::add)).block();
        assertEquals(1, events.size());
        assertEquals(401, events.get(0).httpStatus());
        assertEquals(0, events.get(0).attemptCount());
        assertEquals(AiCallOutcome.REJECTED, events.get(0).outcome());
    }

    @ParameterizedTest
    @ValueSource(ints = {200, 400, 401, 429, 504})
    void responseWriteFailureOverridesSuccessfulOrErrorHttpStatus(final int status) {
        final List<AiTerminalEvent> events = new ArrayList<>();
        final List<AiAttemptEvent> attempts = new ArrayList<>();
        final AiCallObserver observer = new AiCallObserver() {
            @Override
            public void record(final AiTerminalEvent event) {
                events.add(event);
            }

            @Override
            public void recordAttempt(final AiAttemptEvent event) {
                attempts.add(event);
            }
        };
        exchange.getResponse().setWriteHandler(body -> body.doOnNext(DataBufferUtils::release).then(Mono.error(new IllegalStateException("write failed"))));
        StepVerifier.withVirtualTime(() -> execute(plugin(request -> Mono.just(response(status, "{}")), observer)))
                .thenAwait(Duration.ofSeconds(1)).expectError(IllegalStateException.class).verify();
        assertEquals(1, events.size());
        assertEquals(AiCallOutcome.ERROR, events.get(0).outcome());
        assertEquals(status, events.get(0).httpStatus());
        assertEquals(AiCallOutcome.ERROR, attempts.get(attempts.size() - 1).outcome());
    }

    @ParameterizedTest
    @ValueSource(ints = {200, 400, 429, 504})
    void cancellationOfResponseWriteWinsOverAssignedStatus(final int status) {
        final List<AiTerminalEvent> events = new ArrayList<>();
        final AtomicBoolean writing = new AtomicBoolean();
        exchange.getResponse().setWriteHandler(body -> body.doOnNext(DataBufferUtils::release).then(Mono.<Void>never())
                .doOnSubscribe(ignored -> writing.set(true)));
        StepVerifier.withVirtualTime(() -> execute(plugin(request -> Mono.just(response(status, "{}")), events::add)))
                .thenAwait(Duration.ofSeconds(1)).then(() -> assertTrue(writing.get())).thenCancel().verify();
        assertEquals(1, events.size());
        assertEquals(AiCallOutcome.CANCELLED, events.get(0).outcome());
    }

    @ParameterizedTest
    @ValueSource(strings = {"{\"temperature\":-1}", "{\"temperature\":\"NaN\"}", "{\"temperature\":\"Infinity\"}",
            "{\"maxTokens\":0}", "{\"maxTokens\":-1}", "{\"baseUrl\":\"https://example.org/%ZZ\"}",
            "{\"baseUrl\":\"ftp://example.org\"}", "{\"baseUrl\":\"relative\"}", "{\"baseUrl\":\"https:///v1\"}",
            "{\"baseUrl\":\"https://user:secret@example.org\"}", "{\"baseUrl\":\"https://example.org?token=secret\"}",
            "{\"baseUrl\":\"https://example.org#fragment\"}", "{\"baseUrl\":\"https://example.org:0\"}", "{\"baseUrl\":\"https://example.org:65536\"}"})
    void testInvalidSelectorOverrideIsRejectedWithoutChangingDefaults(final String overlay) {
        PluginData defaults = new PluginData();
        defaults.setConfig("{\"provider\":\"OpenAI\",\"baseUrl\":\"https://example.org\",\"apiKey\":\"global-key\",\"temperature\":0.2}");
        handler.handlerPlugin(defaults);
        final AiCommonConfig original = handler.getGlobalConfig();
        handle = GsonUtils.getInstance().fromJson(overlay, AiProxyHandle.class);
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "unexpected"))))).verifyComplete();
        assertEquals(HttpStatus.BAD_GATEWAY, exchange.getResponse().getStatusCode());
        assertTrue(requests.isEmpty());
        assertEquals(original, handler.getGlobalConfig());
    }

    @Test
    void testPartialDefaultsCanBeCompletedBySelectorAndProxyKey() throws Exception {
        PluginData defaults = new PluginData();
        defaults.setConfig("{\"maxTokens\":64}");
        handler.handlerPlugin(defaults);
        final AiCommonConfig original = handler.getGlobalConfig();
        handle.setApiKey(null);
        handle.setProxyEnabled("true");
        AiProxyApiKeyCache.getInstance().cache(ProxyApiKeyData.builder().selectorId(SELECTOR_ID).proxyApiKey("proxy-valid")
                .realApiKey("real-key").enabled(true).build());
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test").header(Constants.X_API_KEY, "proxy-valid").body(REQUEST_BODY));
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "ok"))))).verifyComplete();
        assertEquals(HttpStatus.OK, exchange.getResponse().getStatusCode());
        assertEquals(List.of("Bearer real-key"), requests.get(0).getHeaders().get("Authorization"));
        assertEquals(64, new ObjectMapper().readTree(requests.get(0).getBody()).get("max_completion_tokens").intValue());
        assertEquals(original, handler.getGlobalConfig());
    }

    @Test
    void testInvalidBodyMaxTokensIsStillRejectedBeforeConfigurationOverride() {
        handle.setMaxTokens(64);
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test")
                .body("{\"messages\":[{\"role\":\"user\",\"content\":\"hello\"}],\"max_tokens\":-1}"));
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "unexpected"))))).verifyComplete();
        assertEquals(HttpStatus.BAD_REQUEST, exchange.getResponse().getStatusCode());
        assertTrue(requests.isEmpty());
    }

    @ParameterizedTest
    @CsvSource({"disable,malformed", "disable,semantic", "delete,malformed", "delete,semantic"})
    void testRejectedDefaultsCannotRestoreRevokedProxyKey(final String operation, final String rejection) {
        handle.setProxyEnabled("true");
        PluginData defaults = new PluginData();
        defaults.setConfig("{\"apiKey\":\"global-key\",\"model\":\"global-model\"}");
        handler.handlerPlugin(defaults);
        final AiCommonConfig original = handler.getGlobalConfig();
        CommonAiProxyApiKeyDataSubscriber subscriber = new CommonAiProxyApiKeyDataSubscriber();
        ProxyApiKeyData key = ProxyApiKeyData.builder().selectorId(SELECTOR_ID).proxyApiKey("proxy-revoked")
                .realApiKey("real-key").enabled(true).build();
        subscriber.onSubscribe(key);
        assertEquals("real-key", AiProxyApiKeyCache.getInstance().getRealApiKey(SELECTOR_ID, "proxy-revoked"));
        if ("disable".equals(operation)) {
            key.setEnabled(false);
            subscriber.onSubscribe(key);
        } else {
            subscriber.unSubscribe(key);
        }
        defaults.setConfig("malformed".equals(rejection) ? "{" : "{\"temperature\":-1}");
        handler.handlerPlugin(defaults);
        assertEquals(original, handler.getGlobalConfig());
        BodyProbe body = new BodyProbe();
        exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test").header(Constants.X_API_KEY, "proxy-revoked")
                .body(body.flux(REQUEST_BODY)));
        StepVerifier.create(execute(plugin(request -> Mono.just(response(200, "unexpected"))))).verifyComplete();
        assertEquals(HttpStatus.UNAUTHORIZED, exchange.getResponse().getStatusCode());
        assertBodyNotSubscribed(body);
        assertTrue(requests.isEmpty());
    }

    private AiProxyPlugin plugin(final AiProxyTransport transport) {
        return plugin(transport, null);
    }

    private AiProxyPlugin plugin(final AiProxyTransport transport, final AiCallObserver observer) {
        handler.getSelectorCachedHandle().cachedHandle(CacheKeyUtils.INST.getKey(SELECTOR_ID, Constants.DEFAULT_RULE), handle);
        AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(List.of(new OpenAi(), new OpenAiCompatible("DeepSeek"))), protocolRouteResolver(), request -> {
                    requests.add(request);
                    return transport.execute(request);
                })
                .retryProperties(new AiProxyRetryProperties(3, 1, Duration.ZERO))
                .observer(observer)
                .build();
        return new AiProxyPlugin(new AiProxyConfigService(handler), engine, handler, observer);
    }

    private Mono<Void> execute(final AiProxyPlugin plugin) {
        return plugin.doExecute(exchange, current -> Mono.empty(), selector, rule);
    }

    private AiUpstreamResponse response(final int status, final String body) {
        return new AiUpstreamResponse(status, Map.of("X-Upstream", List.of("retained")), Flux.just(bytes(body)));
    }

    private byte[] bytes(final String value) {
        return value.getBytes(StandardCharsets.UTF_8);
    }

    private void assertBodyNotSubscribed(final BodyProbe body) {
        assertEquals(0, body.subscriptions.get());
        assertEquals(0, body.reads.get());
        assertEquals(0, body.cancellations.get());
    }

    private AiProxyHandle.FallbackConfig fallback(final String prefix) {
        AiProxyHandle.FallbackConfig config = new AiProxyHandle.FallbackConfig();
        config.setProvider("DeepSeek");
        config.setBaseUrl("https://" + prefix + ".example");
        config.setApiKey(prefix + "-key");
        config.setModel(prefix + "-model");
        return config;
    }

    private AiTransportException failure() {
        return new AiTransportException(AiTransportException.Kind.IO_FAILURE, "fixture failure", null);
    }

    private static final class BodyProbe {

        private final AtomicInteger subscriptions = new AtomicInteger();

        private final AtomicInteger reads = new AtomicInteger();

        private final AtomicInteger cancellations = new AtomicInteger();

        private Flux<DataBuffer> flux(final String body) {
            return Flux.<DataBuffer>just(new DefaultDataBufferFactory().wrap(body.getBytes(StandardCharsets.UTF_8)))
                    .doOnSubscribe(subscription -> subscriptions.incrementAndGet())
                    .doOnNext(buffer -> reads.incrementAndGet())
                    .doOnCancel(cancellations::incrementAndGet);
        }
    }
}
