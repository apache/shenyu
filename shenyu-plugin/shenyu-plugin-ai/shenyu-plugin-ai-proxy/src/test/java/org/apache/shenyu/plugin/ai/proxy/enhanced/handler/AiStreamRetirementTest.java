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

package org.apache.shenyu.plugin.ai.proxy.enhanced.handler;

import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.ProxyApiKeyData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.subscriber.CommonAiProxyApiKeyDataSubscriber;
import org.apache.shenyu.plugin.api.credential.OutboundCredentialTarget;
import org.apache.shenyu.plugin.api.credential.PreparedOutboundCredential;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.net.URI;
import java.time.Duration;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;

class AiStreamRetirementTest {

    private final SelectorData selector = SelectorData.builder().id("chat").namespaceId("a").handle("{}").enabled(true).build();

    private final RuleData rule = new RuleData().setId("rule").setSelectorId("chat").setNamespaceId("a");

    private final SelectorData replacement = SelectorData.builder().id("chat").namespaceId("a").handle("{\"model\":\"next\"}").build();

    @Test
    void onlyTheNamespaceWhoseDefaultsChangedEntersGrace() {
        try (AiStreamRetirement registry = new AiStreamRetirement(Duration.ofMinutes(1), 2)) {
            AiProxyPluginHandler handler = new AiProxyPluginHandler(new AiProxyProviderFactory(List.of()), new AiProxyProtocolFactory(List.of(new OpenAiChat())), null, registry);
            PluginData first = PluginData.builder().namespaceId("a").enabled(true).config("{\"model\":\"first\",\"maxTokens\":42}").build();
            PluginData second = PluginData.builder().namespaceId("b").enabled(true).config("{\"model\":\"second\"}").build();
            SelectorData other = SelectorData.builder().id("chat").namespaceId("b").handle("{}").build();
            RuleData otherRule = new RuleData().setId("rule").setSelectorId("chat").setNamespaceId("b");
            handler.handlerPlugin(first);
            handler.handlerPlugin(second);
            Mono<Void> otherCall = registry.track(other, otherRule, session -> Mono.never()).onErrorComplete(AiProxyException.class);
            StepVerifier.create(Mono.when(registry.track(selector, rule, session -> Mono.never()), otherCall))
                    .then(() -> {
                        first.setConfig("{\"maxTokens\":42,\"model\":\"first\"}");
                        handler.handlerPlugin(first);
                        assertEquals(0, registry.snapshot().retiring());
                        second.setConfig("{\"model\":\"updated\"}");
                        handler.handlerPlugin(second);
                        handler.handlerPlugin(first);
                        assertEquals(1, registry.snapshot().retiring());
                        assertEquals("updated", handler.getGlobalConfig("b").getModel());
                        handler.removePlugin(second);
                        assertNull(handler.getGlobalConfig("b"));
                        assertEquals("first", handler.getGlobalConfig("a").getModel());
                        assertEquals(1, registry.size());
                        assertEquals(0, registry.snapshot().retiring());
                        handler.handlerPlugin(first);
                        assertEquals(0, registry.snapshot().retiring());
                        handler.onPluginSnapshotAbsent("a");
                    })
                    .expectError(AiProxyException.class).verify(Duration.ofSeconds(2));
            assertEquals(0, registry.size());
            assertNull(handler.getGlobalConfig("a"));
        }
    }

    @Test
    void clearingDisablingAndRemovingDefaultsAreScopedToTheirNamespace() {
        AiProxyPluginHandler handler = new AiProxyPluginHandler();
        PluginData first = PluginData.builder().namespaceId("a").config("{\"model\":\"first\"}").build();
        PluginData second = PluginData.builder().namespaceId("b").config("{\"model\":\"second\"}").build();
        handler.handlerPlugin(first);
        handler.handlerPlugin(second);
        assertNull(handler.getGlobalConfig());
        assertNull(handler.getGlobalConfig(null));
        handler.getGlobalConfig("a").setModel("local");
        first.setConfig("{\"maxTokens\":-1}");
        handler.handlerPlugin(first);
        assertEquals("first", handler.getGlobalConfig("a").getModel());
        for (String clear : List.of("", "null")) {
            handler.handlerPlugin(PluginData.builder().namespaceId("b").config(clear).build());
            assertNull(handler.getGlobalConfig("b"));
            assertEquals("first", handler.getGlobalConfig("a").getModel());
            handler.handlerPlugin(second);
        }
        second.setEnabled(false);
        handler.handlerPlugin(second);
        assertNull(handler.getGlobalConfig("b"));
        assertEquals("first", handler.getGlobalConfig("a").getModel());
        handler.removePlugin(first);
        assertNull(handler.getGlobalConfig("a"));
    }

    @Test
    void replayRejectedDefaultsAndOtherScopesLeaveTheStreamAlone() {
        try (AiStreamRetirement registry = new AiStreamRetirement(Duration.ofMinutes(1), 1)) {
            AiProxyPluginHandler handler = new AiProxyPluginHandler(new AiProxyProviderFactory(List.of()), new AiProxyProtocolFactory(List.of(new OpenAiChat())), null, registry);
            PluginData plugin = PluginData.builder().namespaceId("a").enabled(true).config("{\"model\":\"first\"}").build();
            handler.handlerPlugin(plugin);
            assertEquals("first", handler.getGlobalConfig().getModel());
            handler.handlerSelector(selector);
            StepVerifier.create(registry.track(selector, rule, session -> Mono.never()))
                    .then(() -> {
                        handler.handlerPlugin(plugin);
                        handler.handlerSelector(selector);
                        registry.selectorChanged(selector, true);
                        plugin.setConfig("{");
                        handler.handlerPlugin(plugin);
                        handler.onPluginSnapshotAbsent("b");
                        handler.removeRule(new RuleData().setId("other").setSelectorId("chat").setNamespaceId("a"));
                        handler.removeSelector(SelectorData.builder().namespaceId("b").id("chat").build());
                        assertEquals(1, registry.size());
                        assertEquals(0, registry.snapshot().retiring());
                        plugin.setConfig("{\"model\":\"second\"}");
                        handler.handlerPlugin(plugin);
                        assertEquals(1, registry.snapshot().retiring());
                        plugin.setEnabled(false);
                        handler.handlerPlugin(plugin);
                    })
                    .expectError(AiProxyException.class).verify(Duration.ofSeconds(2));
            assertEquals(0, registry.size());
            assertEquals(0, registry.snapshot().remainingMillis());
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"fixture", "rotated"})
    void disabledKeyInterruptsOnlyItsOwnAdmissionDuringGrace(final String disabledKey) {
        try (AiStreamRetirement registry = new AiStreamRetirement(Duration.ofMinutes(1), 1)) {
            CommonAiProxyApiKeyDataSubscriber keys = new CommonAiProxyApiKeyDataSubscriber(registry);
            ProxyApiKeyData key = ProxyApiKeyData.builder().id("one").namespaceId("a").selectorId("chat").proxyApiKey("fixture").enabled(true).build();
            keys.onSubscribe(key);
            Mono<Void> call = registry.track(selector, rule, session -> {
                session.authorize(key);
                return Mono.never();
            });
            try {
                StepVerifier.create(call).then(() -> {
                    registry.selectorChanged(replacement, false);
                    keys.unSubscribe(ProxyApiKeyData.builder().id("two").selectorId("chat").proxyApiKey("other").build());
                    assertEquals(1, registry.snapshot().retiring());
                    keys.onSubscribe(ProxyApiKeyData.builder().id("one").namespaceId("a").selectorId("chat")
                            .proxyApiKey(disabledKey).enabled(false).build());
                }).expectError(AiProxyException.class).verify(Duration.ofSeconds(2));
                // Revocation between lookup and registration must also fail closed.
                StepVerifier.create(call).expectError(AiProxyException.class).verify(Duration.ofSeconds(2));
                assertEquals(0, registry.size());
            } finally {
                keys.unSubscribe(key);
            }
        }
    }

    @Test
    void zeroGraceCancelsAndClosesTheRequestOwnedLease() {
        OutboundCredentialTarget target = new OutboundCredentialTarget(OutboundCredentialTarget.Capability.AI_OPENAI,
                "a", "chat", URI.create("https://upstream.example"), "orders", "v1");
        try (AiStreamRetirement registry = new AiStreamRetirement(Duration.ZERO, 1);
                PreparedOutboundCredential credential = new PreparedOutboundCredential(target, "fixture")) {
            PreparedOutboundCredential.Lease lease = credential.acquire(target);
            StepVerifier.create(registry.track(selector, rule, session -> Mono.using(() -> lease, held -> Mono.never(), PreparedOutboundCredential.Lease::close)))
                    .then(() -> registry.selectorChanged(replacement, false))
                    .expectError(AiProxyException.class).verify(Duration.ofSeconds(2));
            assertThrows(IllegalStateException.class, () -> lease.apply(key -> key));
            assertEquals(0, registry.size());
        }
    }

    @Test
    void untrackedResponseAndTerminalErrorsFreeCapacity() {
        try (AiStreamRetirement registry = new AiStreamRetirement(Duration.ZERO, 1)) {
            StepVerifier.create(registry.track(selector, rule, session -> {
                session.close();
                registry.ruleRemoved(rule);
                assertEquals(0, registry.size());
                return Mono.empty();
            })).verifyComplete();
            StepVerifier.create(registry.track(selector, rule, session -> Mono.error(new IllegalStateException())))
                    .expectError(IllegalStateException.class).verify();
            assertEquals(0, registry.size());
        }
    }
}
