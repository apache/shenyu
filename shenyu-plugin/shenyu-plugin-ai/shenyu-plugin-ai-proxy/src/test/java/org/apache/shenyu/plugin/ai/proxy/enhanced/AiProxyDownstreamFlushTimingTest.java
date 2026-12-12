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
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AiTerminalEvent;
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
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransport;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import static org.apache.shenyu.plugin.ai.proxy.enhanced.AiProxyTestUtils.protocolRouteResolver;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * The downstream handover boundary belongs to the logical request: it is measured when the
 * response bytes are handed to the downstream write path, not when the client receives them.
 */
class AiProxyDownstreamFlushTimingTest {

    private static final String SELECTOR_ID = "selector-flush";

    private static final String REQUEST_BODY = "{\"messages\":[{\"role\":\"user\",\"content\":\"Hello\"}],\"unknown\":42}";

    private final AiProxyPluginHandler handler = new AiProxyPluginHandler();

    private final SelectorData selector = new SelectorData();

    private final RuleData rule = new RuleData();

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
    void theHandoverToTheDownstreamWritePathIsReportedOnTheLogicalRequest() {
        final Sink sink = new Sink();
        final AiProxyPlugin plugin = plugin(request -> Mono.just(response(200, "{\"choices\":[],\"vendor\":true}")), sink);
        StepVerifier.create(plugin.doExecute(exchange, current -> Mono.empty(), selector, rule)).verifyComplete();
        assertEquals(1, sink.events.size());
        final AiTerminalEvent event = sink.events.get(0);
        assertNotNull(event.downstreamFlushMillis());
        assertTrue(event.downstreamFlushMillis() <= event.elapsedMillis());
        assertEquals(1, sink.attempts.size());
        final AiAttemptEvent attempt = sink.attempts.get(0);
        assertNotNull(attempt.timing().headersMillis());
        assertNotNull(attempt.timing().firstByteMillis());
        assertTrue(attempt.timing().firstByteMillis() >= attempt.timing().headersMillis());
    }

    @Test
    void aRequestThatNeverReachedTheUpstreamReportsNoHandover() {
        final Sink sink = new Sink();
        final AiProxyPlugin plugin = plugin(request -> Mono.error(new IllegalStateException("upstream refused")), sink);
        StepVerifier.create(plugin.doExecute(exchange, current -> Mono.empty(), selector, rule)).verifyComplete();
        assertEquals(1, sink.events.size());
        // the upstream never produced a response, so nothing was handed to the downstream write path
        assertNull(sink.events.get(0).downstreamFlushMillis());
        assertEquals(1, sink.attempts.size());
        assertNull(sink.attempts.get(0).timing().firstByteMillis());
    }

    @Test
    void aResponseWithoutAnyByteReportsNoHandover() {
        final Sink sink = new Sink();
        final AiProxyPlugin plugin = plugin(request -> Mono.just(emptyResponse(200)), sink);
        StepVerifier.create(plugin.doExecute(exchange, current -> Mono.empty(), selector, rule)).verifyComplete();
        assertEquals(1, sink.events.size());
        // no byte entered the write path, so nothing was handed over
        assertNull(sink.events.get(0).downstreamFlushMillis());
        assertEquals(1, sink.attempts.size());
        assertNull(sink.attempts.get(0).timing().firstByteMillis());
    }

    @Test
    void aResponseWhoseChunksAreAllEmptyReportsNoHandover() {
        final Sink sink = new Sink();
        final AiProxyPlugin plugin = plugin(request -> Mono.just(new AiUpstreamResponse(200, Map.of(),
                Flux.just(new byte[0], new byte[0]))), sink);
        StepVerifier.create(plugin.doExecute(exchange, current -> Mono.empty(), selector, rule)).verifyComplete();
        assertEquals(1, sink.events.size());
        assertNull(sink.events.get(0).downstreamFlushMillis());
        assertEquals(1, sink.attempts.size());
        assertNull(sink.attempts.get(0).timing().firstByteMillis());
    }

    @Test
    void aResponseThatCarriesBytesReportsExactlyOneHandover() {
        final Sink sink = new Sink();
        final AiProxyPlugin plugin = plugin(request -> Mono.just(new AiUpstreamResponse(200, Map.of(),
                Flux.just(new byte[]{1}, new byte[]{2}))), sink);
        StepVerifier.create(plugin.doExecute(exchange, current -> Mono.empty(), selector, rule)).verifyComplete();
        assertEquals(1, sink.events.size());
        assertNotNull(sink.events.get(0).downstreamFlushMillis());
        assertEquals(1, sink.attempts.size());
        assertNotNull(sink.attempts.get(0).timing().firstByteMillis());
    }

    @Test
    void aBinaryResponseReportsTheFirstByteThroughTheWholeExecutionPath() {
        final Sink sink = new Sink();
        final AiProxyPlugin plugin = plugin(request -> Mono.just(new AiUpstreamResponse(200,
                Map.of("Content-Type", List.of("application/octet-stream")), Flux.just(new byte[]{7}))), sink);
        StepVerifier.create(plugin.doExecute(exchange, current -> Mono.empty(), selector, rule)).verifyComplete();
        assertEquals(1, sink.attempts.size());
        // the response carries a byte, so the upstream boundary exists even though no usage can be
        // read from a binary body
        assertNotNull(sink.attempts.get(0).timing().firstByteMillis());
    }

    private AiProxyPlugin plugin(final AiProxyTransport transport, final AiCallObserver observer) {
        handler.getSelectorCachedHandle().cachedHandle(CacheKeyUtils.INST.getKey(SELECTOR_ID, Constants.DEFAULT_RULE), handle);
        final AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(List.of(new OpenAi(), new OpenAiCompatible("DeepSeek"))), protocolRouteResolver(), request -> {
                    final List<AiUpstreamRequest> ignored = new ArrayList<>();
                    ignored.add(request);
                    return transport.execute(request);
                })
                .retryProperties(new AiProxyRetryProperties(0, 1, Duration.ZERO))
                .observer(observer)
                .build();
        return new AiProxyPlugin(new AiProxyConfigService(handler), engine, handler, observer);
    }

    private AiUpstreamResponse response(final int status, final String body) {
        return new AiUpstreamResponse(status, Map.of("X-Upstream", List.of("retained")),
                Flux.just(body.getBytes(StandardCharsets.UTF_8)));
    }

    private AiUpstreamResponse emptyResponse(final int status) {
        return new AiUpstreamResponse(status, Map.of(), Flux.empty());
    }

    private static final class Sink implements AiCallObserver {

        private final List<AiAttemptEvent> attempts = new ArrayList<>();

        private final List<AiTerminalEvent> events = new ArrayList<>();

        @Override
        public void record(final AiTerminalEvent event) {
            events.add(event);
        }

        @Override
        public void recordAttempt(final AiAttemptEvent event) {
            attempts.add(event);
        }
    }
}
