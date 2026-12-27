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

package org.apache.shenyu.plugin.ai.prompt;

import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.apache.shenyu.common.ai.AiPromptRequestFacts;
import org.apache.shenyu.common.ai.prompt.PromptManifest;
import org.apache.shenyu.common.ai.prompt.PromptReleaseSnapshot;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.ai.prompt.handler.AiPromptPluginDataHandler;
import org.apache.shenyu.plugin.ai.protocol.AiProtocols;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.http.codec.ServerCodecConfigurer;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class PromptGatewayRegistryTest {

    private static final String NAMESPACE = "namespace";

    private static final PromptGatewayRegistry.Binding BINDING = new PromptGatewayRegistry.Binding(NAMESPACE, "reply");

    private static final String BODY = "{\"input\":\"hello\"}";

    private final PromptGatewayRegistry gateway = new PromptGatewayRegistry(Map.of(NAMESPACE, Map.of("alice", "tenant-a", "bob", "tenant-b")));

    @Test
    void httpRefreshAndReconnectRequireAnAuthoritativeRowAfterWithdrawal() {
        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(new AiPromptPluginDataHandler(gateway)),
                event -> { }, new ShenyuConfig.SelectorMatchCache(), new ShenyuConfig.RuleMatchCache());
        PluginData initial = release(1, "v1");
        initial.setName("aiPrompt");
        PluginData next = release(2, "v2");
        next.setName("aiPrompt");
        BaseDataCache cache = BaseDataCache.getInstance();
        PluginData previous = cache.obtainPluginData("aiPrompt");
        try {
            subscriber.onSubscribe(initial);
            assertRejected("alice", BODY, HttpStatus.SERVICE_UNAVAILABLE);
            assertTrue(subscriber.trySubscribePlugin(initial));
            assertEquals("v1", admit().revision().promptVersion());
            subscriber.reconcilePluginResources(NAMESPACE, null);
            assertEquals("v1", admit().revision().promptVersion());
            subscriber.reconcilePluginResources(NAMESPACE, List.of());
            subscriber.onSubscribe(next);
            assertRejected("alice", BODY, HttpStatus.SERVICE_UNAVAILABLE);
            subscriber.applyPluginDataSnapshot(NAMESPACE, List.of(next));
            assertEquals("v2", admit().revision().promptVersion());
        } finally {
            if (Objects.isNull(previous)) {
                cache.removePluginDataByPluginName("aiPrompt");
            } else {
                cache.cachePluginData(previous);
            }
        }
    }

    @Test
    void incrementalUpdatesWaitForAuthoritativeSyncAndCannotResurrectAWithdrawnVersion() {
        PluginData first = release(1, "v1");
        gateway.install(first, false);
        assertRejected("alice", BODY, HttpStatus.SERVICE_UNAVAILABLE);
        gateway.install(first, true);
        AiPromptRequestFacts admitted = admit();
        assertEquals("v1", admitted.revision().promptVersion());
        gateway.remove(first);
        gateway.install(first, true);
        assertRejected("alice", BODY, HttpStatus.SERVICE_UNAVAILABLE);
        gateway.install(release(2, "v2"), false);
        gateway.install(first, false);
        assertEquals("v2", admit().revision().promptVersion());
        assertEquals(1, admitted.generation());
        assertEquals("v1", admitted.revision().promptVersion());
        gateway.removeNamespace(NAMESPACE);
        PluginData third = release(3, "v3");
        gateway.install(third, false);
        assertRejected("alice", BODY, HttpStatus.SERVICE_UNAVAILABLE);
        gateway.install(third, true);
        assertEquals(3, admit().generation());
    }

    @Test
    void snapshotsPublishedBeforeTransportSuspensionWasIntroducedStillLoad() {
        PluginData first = release(1, "v1");
        JsonObject wire = JsonParser.parseString(first.getPromptRegistry()).getAsJsonObject();
        wire.remove("transportSuspended");
        first.setPromptRegistry(wire.toString());
        gateway.install(first, true);
        gateway.install(release(1, "v1"), false);
        assertEquals("v1", admit().revision().promptVersion());
    }

    @Test
    void anOlderAdminRedactionWaitsForAFullRefreshAtTheLatestObservedGeneration() {
        PluginData first = release(1, "v1");
        gateway.install(first, true);
        PluginData redacted = release(1, "v1");
        redacted.setPromptRegistry("{\"namespaceId\":\"namespace\",\"generation\":1,\"releases\":[]}");
        gateway.install(redacted, false);
        assertRejected("alice", BODY, HttpStatus.SERVICE_UNAVAILABLE);
        PluginData newer = release(2, "v2");
        gateway.install(newer, false);
        gateway.install(first, true);
        assertRejected("alice", BODY, HttpStatus.SERVICE_UNAVAILABLE);
        gateway.install(newer, true);
        assertEquals("v2", admit().revision().promptVersion());
    }

    @Test
    void aDisabledReleaseRemainsImmutableAndAStaleEnableCannotRestoreIt() {
        PluginData first = release(1, "v1");
        gateway.install(first, true);
        PluginData second = release(2, "v2");
        second.setEnabled(false);
        gateway.install(second, false);
        gateway.install(first, true);
        assertRejected("alice", BODY, HttpStatus.SERVICE_UNAVAILABLE);
        assertThrows(IllegalArgumentException.class, () -> gateway.install(release(2, "different"), true));
        assertRejected("alice", BODY, HttpStatus.SERVICE_UNAVAILABLE);
        gateway.install(release(2, "v2"), false);
        assertEquals("v2", admit().revision().promptVersion());
    }

    @Test
    void anUnversionedDisableCannotReopenAnExplicitlyDeletedRelease() {
        PluginData first = release(1, "v1");
        gateway.install(first, true);
        PluginData disabled = new PluginData();
        disabled.setNamespaceId(NAMESPACE);
        disabled.setEnabled(false);
        gateway.install(disabled, false);
        assertRejected("alice", BODY, HttpStatus.SERVICE_UNAVAILABLE);
        gateway.install(first, true);
        assertEquals("v1", admit().revision().promptVersion());
        gateway.remove(first);
        gateway.install(disabled, false);
        gateway.install(first, true);
        assertRejected("alice", BODY, HttpStatus.SERVICE_UNAVAILABLE);
        gateway.install(release(2, "v1"), true);
        assertEquals("v1", admit().revision().promptVersion());
    }

    @Test
    void tenantScopeAndInvalidRequestsAreRejectedBeforeDispatch() {
        gateway.install(release(1, "v1"), true);
        assertRejected("unmapped", BODY, HttpStatus.FORBIDDEN);
        assertRejected("bob", BODY, HttpStatus.SERVICE_UNAVAILABLE);
        assertRejected("alice", "{\"input\":42}", HttpStatus.BAD_REQUEST);
        assertEquals("tenant-a", admit().tenant());
    }

    @Test
    void boundResponsesRequireValidJsonAndTheOriginalClientProtocol() {
        gateway.install(release(1, "v1"), true);
        assertRejected("alice", "{\"input\":\"one\",\"input\":\"two\"}", HttpStatus.BAD_REQUEST);
        assertRejected("alice", BODY + " {}", HttpStatus.BAD_REQUEST);
        ServerWebExchange unsupported = request("alice", BODY).mutate().request(req -> req.path("/generateContent")).build();
        assertRejected(unsupported, HttpStatus.BAD_REQUEST);
        ServerWebExchange request = request("alice", BODY);
        request.getAttributes().put(Constants.AI_PROTOCOL, AiProtocols.OPENAI_CHAT);
        assertRejected(request, HttpStatus.FORBIDDEN);
        ServerWebExchange restricted = request("alice", BODY);
        restricted.getAttributes().put(Constants.AI_REQUIRED_CLIENT_PROTOCOL, AiProtocols.OPENAI_CHAT);
        assertRejected(restricted, HttpStatus.FORBIDDEN);
        assertEquals(AiProtocols.OPENAI_CHAT, restricted.getAttribute(Constants.AI_REQUIRED_CLIENT_PROTOCOL));
    }

    @Test
    void conflictingReplayOrWrongNamespaceCannotReplaceTheCurrentRelease() {
        gateway.install(release(2, "v2"), true);
        assertThrows(IllegalArgumentException.class, () -> gateway.install(release(2, "different"), true));
        PluginData mismatched = release(3, "v3");
        mismatched.setPromptRegistry(GsonUtils.getGson().toJson(new PromptReleaseSnapshot("another-namespace", 3, List.of())));
        assertThrows(IllegalArgumentException.class, () -> gateway.install(mismatched, true));
        assertEquals("v2", admit().revision().promptVersion());
    }

    private void assertRejected(final String subject, final String body, final HttpStatus status) {
        assertRejected(request(subject, body), status);
    }

    private void assertRejected(final ServerWebExchange request, final HttpStatus status) {
        gateway.execute(request, ignored -> Mono.error(new AssertionError("Rejected request was dispatched")),
                BINDING, ServerCodecConfigurer.create().getReaders()).block();
        assertEquals(status, request.getResponse().getStatusCode());
        assertFalse(request.getAttributes().containsKey(AiPromptRequestFacts.EXCHANGE_ATTRIBUTE));
    }

    private AiPromptRequestFacts admit() {
        ServerWebExchange request = request("alice", BODY);
        gateway.execute(request, exchange -> exchange.getResponse().setComplete(), BINDING, ServerCodecConfigurer.create().getReaders()).block();
        assertEquals(AiProtocols.OPENAI_RESPONSES, request.getAttribute(Constants.AI_REQUIRED_CLIENT_PROTOCOL));
        return request.getRequiredAttribute(AiPromptRequestFacts.EXCHANGE_ATTRIBUTE);
    }

    private ServerWebExchange request(final String subject, final String body) {
        return MockServerWebExchange.from(MockServerHttpRequest.post("/v1/responses").contentType(MediaType.APPLICATION_JSON).body(body))
                .mutate().principal(Mono.just(() -> subject)).build();
    }

    private PluginData release(final long generation, final String version) {
        PromptManifest.Target target = new PromptManifest.Target("reply", "family", Set.of("model"),
                Map.of("tool_schema_version", "unused", "retriever_version", "unused", "index_version", "unused",
                        "safety_policy_version", "unused", "eval_set_version", "eval"), "b".repeat(64));
        PromptManifest manifest = PromptManifest.freeze(new PromptManifest.Identity(NAMESPACE, "tenant-a", "reply", version),
                new PromptManifest.Definition("answer", Map.of(), target), new PromptManifest.Creation("owner", "editor", 1, "publish"));
        PromptReleaseSnapshot snapshot = new PromptReleaseSnapshot(NAMESPACE, generation,
                List.of(new PromptReleaseSnapshot.Release(manifest, null, 0, 1, generation)));
        PluginData data = new PluginData();
        data.setNamespaceId(NAMESPACE);
        data.setEnabled(true);
        data.setPromptRegistry(GsonUtils.getGson().toJson(snapshot));
        return data;
    }
}
