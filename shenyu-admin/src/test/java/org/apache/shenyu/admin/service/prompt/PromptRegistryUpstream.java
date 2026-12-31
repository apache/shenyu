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

package org.apache.shenyu.admin.service.prompt;

import org.apache.shenyu.common.audit.AgentInvocationAuditBridge;
import org.apache.shenyu.common.audit.AgentInvocationAuditEvent;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.ProxyApiKeyData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.AiProxyHandle;
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.plugin.ai.proxy.enhanced.AiProxyPlugin;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiExactResponseCache;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiResponseCacheProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiResponseCacheScope;
import org.apache.shenyu.plugin.ai.proxy.enhanced.conversion.AiProtocolConverterFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiProxyPluginHandler;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAi;
import org.apache.shenyu.plugin.ai.proxy.enhanced.routing.AiProtocolRouteResolver;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyEngine;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.config.AiProxyConfigService;
import org.apache.shenyu.plugin.ai.proxy.enhanced.subscriber.CommonAiProxyApiKeyDataSubscriber;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.WebClientAiProxyTransport;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.springframework.http.HttpHeaders;
import org.springframework.web.reactive.function.client.WebClient;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.netty.DisposableServer;
import reactor.netty.http.server.HttpServer;

import java.time.Duration;
import java.util.List;
import java.util.concurrent.CopyOnWriteArrayList;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;

/** A loopback provider behind the normal AiProxy transport and request-scoped cache. */
final class PromptRegistryUpstream implements AutoCloseable {

    static final String CALLER_KEY = "registry-test-caller";

    private static final String SELECTOR_ID = "prompt-e2e";

    private static final String RESPONSE = "{\"id\":\"chat-test\",\"object\":\"chat.completion\",\"model\":\"model-1\","
            + "\"choices\":[{\"index\":0,\"message\":{\"role\":\"assistant\",\"content\":\"answer\"},\"finish_reason\":\"stop\"}]}";

    private final List<String> received = new CopyOnWriteArrayList<>();

    private final List<AgentInvocationAuditEvent> audits = new CopyOnWriteArrayList<>();

    private final List<String> authorizations = new CopyOnWriteArrayList<>();

    private final CommonAiProxyApiKeyDataSubscriber mappings = new CommonAiProxyApiKeyDataSubscriber();

    private final DisposableServer server;

    private final Terminal terminal;

    PromptRegistryUpstream() {
        this(false);
    }

    PromptRegistryUpstream(final boolean requireCallerKey) {
        server = HttpServer.create().host("127.0.0.1").port(0)
                .handle((req, rsp) -> req.receive().aggregate().asString().doOnNext(body -> {
                    received.add(body);
                    authorizations.add(req.requestHeaders().get(HttpHeaders.AUTHORIZATION));
                })
                        .then(rsp.header("Content-Type", "application/json").sendString(Mono.just(RESPONSE)).then())).bindNow();
        final AiProxyPluginHandler handler = new AiProxyPluginHandler();
        AiProxyHandle handle = new AiProxyHandle();
        handle.setProvider("OpenAI");
        handle.setProtocol(OpenAiChat.NAME);
        handle.setModel("model-1");
        handle.setApiKey("fixture");
        handle.setProxyEnabled(Boolean.toString(requireCallerKey));
        handle.setBaseUrl("http://127.0.0.1:" + server.port());
        handle.setStream(false);
        handler.getSelectorCachedHandle().cachedHandle(CacheKeyUtils.INST.getKey(SELECTOR_ID, Constants.DEFAULT_RULE), handle);
        AiResponseCacheProperties properties = new AiResponseCacheProperties();
        properties.setEnabled(true);
        AiCallObserver observer = AgentInvocationAuditBridge.ai(event -> { }, audits::add);
        AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                        new AiProxyProviderFactory(List.of(new OpenAi())), new AiProtocolRouteResolver(new AiProtocolConverterFactory(List.of())),
                        new WebClientAiProxyTransport(WebClient.builder().build()))
                .observer(observer).responseCache(new AiExactResponseCache(properties)).build();
        terminal = new Terminal(engine, handler, observer);
    }

    Mono<Void> forward(final ServerWebExchange exchange) {
        return terminal.call(exchange);
    }

    List<String> authorizations() {
        return authorizations;
    }

    void setCallerCredential(final String realKey, final boolean enabled) {
        mappings.onSubscribe(ProxyApiKeyData.builder().id("registry-test-mapping").selectorId(SELECTOR_ID)
                .proxyApiKey(CALLER_KEY).realApiKey(realKey).enabled(enabled).build());
    }

    List<String> received() {
        return received;
    }

    void awaitLogicalVersions(final String... versions) {
        await().atMost(Duration.ofSeconds(5)).untilAsserted(() -> assertEquals(List.of(versions), audits.stream()
                .filter(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.LOGICAL)
                .map(event -> event.getPromptVersion().orElseThrow()).toList()));
    }

    @Override
    public void close() {
        mappings.unSubscribe(ProxyApiKeyData.builder().selectorId(SELECTOR_ID).proxyApiKey(CALLER_KEY).build());
        server.disposeNow();
    }

    private static final class Terminal extends AiProxyPlugin {
        Terminal(final AiProxyEngine engine, final AiProxyPluginHandler handler, final AiCallObserver observer) {
            super(new AiProxyConfigService(handler), engine, handler, observer,
                    (exchange, selector, rule) -> exchange.getPrincipal().map(principal ->
                            new AiResponseCacheScope("a", principal.getName(), "access", "policy", "legacy-scope", selector, rule)));
        }

        Mono<Void> call(final ServerWebExchange exchange) {
            return doExecute(exchange, next -> Mono.error(new AssertionError("AI proxy should terminate the chain")),
                    SelectorData.builder().id(SELECTOR_ID).build(), RuleData.builder().id("proxy-rule").build());
        }
    }
}
