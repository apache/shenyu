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

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.AiProxyHandle;
import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AgentRuntimeMetrics;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiProxyApiKeyCache;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiProxyPluginHandler;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.PreparedAiRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.ShenyuAiRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProviderCapabilities;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProvider;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAi;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAiCompatible;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAiProviderOptions;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyEngine;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyRetryProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.config.AiProxyConfigService;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransportProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.WebClientAiProxyTransport;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.reactive.function.client.ClientResponse;
import org.springframework.web.reactive.function.client.WebClient;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.List;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicInteger;

import static org.apache.shenyu.plugin.ai.proxy.enhanced.AiProxyTestUtils.protocolRouteResolver;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Coverage for the gateway status a request the transport refuses locally produces.
 *
 * <p>The refusal happens on the gateway side, before the upstream is contacted. The status
 * is part of the gateway's outward behavior, so it is locked here. A refusal of the request
 * itself keeps the status the gateway reported for a request it could not build, and a
 * refusal of the destination keeps the status the gateway reported for a destination it
 * could not reach.</p>
 */
class AiProxyPluginLocalRejectionStatusTest {

    private static final String SELECTOR_ID = "selector-local-rejection";

    private static final int MAX_RETRIES = 3;

    private static final String REQUEST_BODY = "{\"messages\":[{\"role\":\"user\",\"content\":\"Hello\"}]}";

    private static final String FALLBACK_PROVIDER = "DeepSeek";

    private static final String NO_UPSTREAM_CALL = "the upstream must not be contacted";

    private static final String EMPTY_BODY = "{}";

    private static final String CHAT_COMPLETIONS_URI = "https://main.example/v1/chat/completions";

    private final AiProxyPluginHandler handler = new AiProxyPluginHandler();

    private final SelectorData selector = new SelectorData();

    private final RuleData rule = new RuleData();

    private final AtomicInteger upstreamCalls = new AtomicInteger();

    private AiProxyHandle handle;

    private MockServerWebExchange exchange;

    @BeforeEach
    void setUp() {
        selector.setId(SELECTOR_ID);
        handle = new AiProxyHandle();
        handle.setProvider("Methodless");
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
    void aRequestTheTransportCannotBuildIsReportedAsAnInternalError() {
        // The gateway could not build an upstream request at all, so it is a fault on the
        // gateway side rather than an upstream fault.
        final AiProxyPlugin plugin = plugin(List.of(new MethodlessProvider(), new OpenAi(), new OpenAiCompatible(FALLBACK_PROVIDER)));

        StepVerifier.create(execute(plugin)).verifyComplete();

        assertEquals(HttpStatus.INTERNAL_SERVER_ERROR, exchange.getResponse().getStatusCode());
        assertEquals(0, upstreamCalls.get(), NO_UPSTREAM_CALL);
    }

    @Test
    void aRequestForADestinationTheTransportCannotReachIsReportedAsABadGateway() {
        // The destination is where the upstream would have been, so the gateway reports the
        // same status it reports for a destination it could not reach.
        handle.setProvider("NonHttp");
        final AiProxyPlugin plugin = plugin(List.of(new NonHttpProvider(), new OpenAi(), new OpenAiCompatible(FALLBACK_PROVIDER)));

        StepVerifier.create(execute(plugin)).verifyComplete();

        assertEquals(HttpStatus.BAD_GATEWAY, exchange.getResponse().getStatusCode());
        assertEquals(0, upstreamCalls.get(), NO_UPSTREAM_CALL);
    }

    @Test
    void aRequestForADestinationWithAPortOutOfRangeIsReportedAsABadGateway() {
        handle.setProvider("OutOfRangePort");
        final AiProxyPlugin plugin = plugin(List.of(new OutOfRangePortProvider(), new OpenAi(), new OpenAiCompatible(FALLBACK_PROVIDER)));

        StepVerifier.create(execute(plugin)).verifyComplete();

        assertEquals(HttpStatus.BAD_GATEWAY, exchange.getResponse().getStatusCode());
        assertEquals(0, upstreamCalls.get(), NO_UPSTREAM_CALL);
    }

    @Test
    void aRequestWithABlankMethodIsReportedAsABadGateway() {
        // A method that is present but cannot form a request line is a malformed address, so
        // it keeps the bad gateway status the gateway reported for a destination it could
        // not reach. Only a request with no method at all is an internal error.
        handle.setProvider("BlankMethod");
        final AiProxyPlugin plugin = plugin(List.of(new BlankMethodProvider(), new OpenAi(), new OpenAiCompatible(FALLBACK_PROVIDER)));

        StepVerifier.create(execute(plugin)).verifyComplete();

        assertEquals(HttpStatus.BAD_GATEWAY, exchange.getResponse().getStatusCode());
        assertEquals(0, upstreamCalls.get(), NO_UPSTREAM_CALL);
    }

    @Test
    void aLocalRefusalProducesNoAttemptMetricBecauseItNeverStartedAnAttempt() {
        // The provider attempt population is measured from the attempts that actually
        // started. A request the gateway refused locally never became one, so it must
        // not be counted as a provider attempt.
        final List<String> attemptMetrics = new CopyOnWriteArrayList<>();
        exchange.getAttributes().put(AgentRuntimeMetrics.KEY, new AgentRuntimeMetrics() {

            @Override
            public void attempt(final AiAttemptEvent.Kind kind, final Outcome outcome, final long millis) {
                attemptMetrics.add(kind.name() + ":" + outcome.name());
            }
        });
        final AiProxyPlugin plugin = plugin(List.of(new MethodlessProvider(), new OpenAi(), new OpenAiCompatible(FALLBACK_PROVIDER)));

        StepVerifier.create(execute(plugin)).verifyComplete();

        assertEquals(0, upstreamCalls.get(), NO_UPSTREAM_CALL);
        assertTrue(attemptMetrics.isEmpty(),
                "a request refused locally must not be counted as a provider attempt, but was: " + attemptMetrics);
    }

    @Test
    void aRequestWhoseMethodCarriesASpaceIsReportedAsABadGateway() {
        handle.setProvider("SpacedMethod");
        final AiProxyPlugin plugin = plugin(List.of(new SpacedMethodProvider(), new OpenAi(), new OpenAiCompatible(FALLBACK_PROVIDER)));

        StepVerifier.create(execute(plugin)).verifyComplete();

        assertEquals(HttpStatus.BAD_GATEWAY, exchange.getResponse().getStatusCode());
        assertEquals(0, upstreamCalls.get(), NO_UPSTREAM_CALL);
    }

    private AiProxyPlugin plugin(final List<AiProxyProvider> providers) {
        handler.getSelectorCachedHandle().cachedHandle(CacheKeyUtils.INST.getKey(SELECTOR_ID, Constants.DEFAULT_RULE), handle);
        final WebClient webClient = WebClient.builder().exchangeFunction(request -> {
            upstreamCalls.incrementAndGet();
            return Mono.just(ClientResponse.create(HttpStatus.OK).build());
        }).build();
        final AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(providers),
                protocolRouteResolver(), new WebClientAiProxyTransport(webClient, new AiProxyTransportProperties(), null))
                .retryProperties(new AiProxyRetryProperties(MAX_RETRIES, 1, Duration.ZERO))
                .build();
        return new AiProxyPlugin(new AiProxyConfigService(handler), engine, handler, event -> {
        });
    }

    private Mono<Void> execute(final AiProxyPlugin plugin) {
        return plugin.doExecute(exchange, current -> Mono.empty(), selector, rule);
    }

    /**
     * A provider that builds an upstream request without an HTTP method, which the transport
     * cannot send.
     */
    private static final class MethodlessProvider implements AiProxyProvider {

        private final AiProviderCapabilities capabilities = OpenAiProviderOptions.openAi().capabilities();

        @Override
        public String name() {
            return "Methodless";
        }

        @Override
        public AiProviderCapabilities capabilities() {
            return capabilities;
        }

        @Override
        public PreparedAiRequest prepareRequest(final ShenyuAiRequest request, final AiCommonConfig config) {
            final AiUpstreamRequest upstream = new AiUpstreamRequest();
            upstream.setUri(java.net.URI.create(CHAT_COMPLETIONS_URI));
            upstream.setBody(EMPTY_BODY.getBytes(StandardCharsets.UTF_8));
            return PreparedAiRequest.identity(upstream);
        }
    }

    /**
     * A provider that builds an upstream request for a destination the transport does not
     * speak, which the transport cannot reach.
     */
    private static final class NonHttpProvider implements AiProxyProvider {

        private final AiProviderCapabilities capabilities = OpenAiProviderOptions.openAi().capabilities();

        @Override
        public String name() {
            return "NonHttp";
        }

        @Override
        public AiProviderCapabilities capabilities() {
            return capabilities;
        }

        @Override
        public PreparedAiRequest prepareRequest(final ShenyuAiRequest request, final AiCommonConfig config) {
            final AiUpstreamRequest upstream = new AiUpstreamRequest();
            upstream.setMethod("POST");
            upstream.setUri(java.net.URI.create("ftp://main.example/v1/chat/completions"));
            upstream.setBody(EMPTY_BODY.getBytes(StandardCharsets.UTF_8));
            return PreparedAiRequest.identity(upstream);
        }
    }

    /**
     * A provider that builds an upstream request for a destination whose port is above the
     * highest port, which the transport cannot reach.
     */
    private static final class OutOfRangePortProvider implements AiProxyProvider {

        private final AiProviderCapabilities capabilities = OpenAiProviderOptions.openAi().capabilities();

        @Override
        public String name() {
            return "OutOfRangePort";
        }

        @Override
        public AiProviderCapabilities capabilities() {
            return capabilities;
        }

        @Override
        public PreparedAiRequest prepareRequest(final ShenyuAiRequest request, final AiCommonConfig config) {
            final AiUpstreamRequest upstream = new AiUpstreamRequest();
            upstream.setMethod("POST");
            upstream.setUri(java.net.URI.create("https://main.example:65536/v1/chat/completions"));
            upstream.setBody(EMPTY_BODY.getBytes(StandardCharsets.UTF_8));
            return PreparedAiRequest.identity(upstream);
        }
    }

    /**
     * A provider that builds an upstream request whose method is blank, which cannot form a
     * request line.
     */
    private static final class BlankMethodProvider implements AiProxyProvider {

        private final AiProviderCapabilities capabilities = OpenAiProviderOptions.openAi().capabilities();

        @Override
        public String name() {
            return "BlankMethod";
        }

        @Override
        public AiProviderCapabilities capabilities() {
            return capabilities;
        }

        @Override
        public PreparedAiRequest prepareRequest(final ShenyuAiRequest request, final AiCommonConfig config) {
            final AiUpstreamRequest upstream = new AiUpstreamRequest();
            upstream.setMethod("  ");
            upstream.setUri(java.net.URI.create(CHAT_COMPLETIONS_URI));
            upstream.setBody(EMPTY_BODY.getBytes(StandardCharsets.UTF_8));
            return PreparedAiRequest.identity(upstream);
        }
    }

    /**
     * A provider that builds an upstream request whose method carries a space, which cannot
     * form a request line.
     */
    private static final class SpacedMethodProvider implements AiProxyProvider {

        private final AiProviderCapabilities capabilities = OpenAiProviderOptions.openAi().capabilities();

        @Override
        public String name() {
            return "SpacedMethod";
        }

        @Override
        public AiProviderCapabilities capabilities() {
            return capabilities;
        }

        @Override
        public PreparedAiRequest prepareRequest(final ShenyuAiRequest request, final AiCommonConfig config) {
            final AiUpstreamRequest upstream = new AiUpstreamRequest();
            upstream.setMethod("PO ST");
            upstream.setUri(java.net.URI.create(CHAT_COMPLETIONS_URI));
            upstream.setBody(EMPTY_BODY.getBytes(StandardCharsets.UTF_8));
            return PreparedAiRequest.identity(upstream);
        }
    }
}
