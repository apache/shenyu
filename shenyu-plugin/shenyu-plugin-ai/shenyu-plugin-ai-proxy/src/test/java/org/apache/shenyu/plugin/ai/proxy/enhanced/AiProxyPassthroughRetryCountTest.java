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

import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.metrics.AiTerminalEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiProxyPluginHandler;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyEngine;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyRetryProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.config.AiProxyConfigService;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransport;
import org.junit.jupiter.api.Test;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicInteger;

import static org.apache.shenyu.plugin.ai.proxy.enhanced.AiProxyTestUtils.protocolRouteResolver;
import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * Coverage for the retry count a replayed vendor-native upload reports.
 *
 * <p>The vendor answers a rate limit and the gateway replays the upload from the bytes it
 * buffered. The replay is a retry, so the logical request reports one started retry. The
 * primary attempt is not counted as a retry.</p>
 */
class AiProxyPassthroughRetryCountTest {

    private final List<AiTerminalEvent> events = new CopyOnWriteArrayList<>();

    private final AtomicInteger upstreamCalls = new AtomicInteger();

    private final AiProxyPluginHandler handler = new AiProxyPluginHandler();

    private final SelectorData selector = SelectorData.builder().id("native-retry-count").build();

    @Test
    void aReplayedRateLimitedUploadReportsOneStartedRetry() {
        selector.setHandle("{\"baseUrl\":\"https://vendor.example\",\"mode\":\"passthrough\"}");
        final MockServerWebExchange exchange = MockServerWebExchange.from(
                MockServerHttpRequest.post("/v1/messages").body("payload"));
        final AiProxyTransport transport = new AiProxyTransport() {
            @Override
            public Mono<AiUpstreamResponse> execute(final AiUpstreamRequest request) {
                throw new AssertionError("converted transport invoked");
            }

            @Override
            public Mono<AiUpstreamResponse> prepareStreaming(final AiUpstreamRequest request, final Flux<DataBuffer> upload) {
                final int call = upstreamCalls.incrementAndGet();
                return upload.doOnNext(DataBufferUtils::release).then(Mono.just(new AiUpstreamResponse(
                        call == 1 ? HttpStatus.TOO_MANY_REQUESTS.value() : HttpStatus.OK.value(),
                        call == 1 ? Map.of(HttpHeaders.RETRY_AFTER, List.of("0")) : Map.of(),
                        Flux.just("{}".getBytes(StandardCharsets.UTF_8)))));
            }
        };

        StepVerifier.create(plugin(transport).doExecute(exchange, unused -> Mono.empty(), selector, new RuleData()))
                .verifyComplete();

        assertEquals(2, upstreamCalls.get(), "the rate-limited upload is replayed once");
        // The terminal event is published when the exchange terminates, which is after the
        // call itself completed. Waiting for it keeps the assertion independent of how
        // quickly the scheduler runs the terminating hook.
        await().atMost(Duration.ofSeconds(5)).until(() -> events.size() == 1);
        assertEquals(1, events.size(), "the logical request reports one terminal event");
        assertEquals(2, events.get(0).attemptCount(), "both attempts are reported");
        assertEquals(Optional.of(1), Optional.ofNullable(events.get(0).retryCount()),
                "the replay is a retry, so the logical request reports one started retry");
    }

    private AiProxyPlugin plugin(final AiProxyTransport transport) {
        handler.handlerSelector(selector);
        final AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of()),
                        new AiProxyProviderFactory(List.of()), protocolRouteResolver(), transport)
                .retryProperties(new AiProxyRetryProperties()).build();
        return new AiProxyPlugin(new AiProxyConfigService(handler), engine, handler, events::add);
    }
}
