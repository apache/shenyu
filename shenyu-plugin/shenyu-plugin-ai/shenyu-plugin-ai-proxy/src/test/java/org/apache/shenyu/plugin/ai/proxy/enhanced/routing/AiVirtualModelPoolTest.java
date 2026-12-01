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

package org.apache.shenyu.plugin.ai.proxy.enhanced.routing;

import com.fasterxml.jackson.databind.ObjectMapper;
import org.apache.shenyu.common.dto.convert.rule.AiModelRoutingPolicy;
import org.apache.shenyu.common.dto.convert.rule.AiModelRoutingPolicy.Target;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.junit.jupiter.api.Test;

import java.io.IOException;
import java.time.Duration;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;
import java.util.stream.Collectors;
import java.util.stream.IntStream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class AiVirtualModelPoolTest {

    private static final ObjectMapper JSON = new ObjectMapper();

    private static final String CHAT = "openai-chat";

    private static final AiModelRequirements TEXT = new AiModelRequirements(CHAT, Set.of("TEXT_OUTPUT"));

    private final AtomicLong time = new AtomicLong(-100);

    private final Target text = target(Set.of("TEXT_INPUT", "TEXT_OUTPUT"));

    private final Target imageTool = target(Set.of("TEXT_INPUT", "TEXT_OUTPUT", "IMAGE_INPUT", "TOOL_CALLING", "JSON_SCHEMA", "STREAMING"));

    private final Map<String, Integer> weights = Map.of("expensive", 1, "ordinary", 3);

    private final AiVirtualModelPool pool = new AiVirtualModelPool(new AiModelRoutingPolicy(1, Map.of("expensive", imageTool, "ordinary", text),
            Map.of("alice", Map.of("chat", weights, "other", weights), "bob", Map.of("chat", weights))), time::get);

    @Test
    void concurrentPrimariesAndFallbacksOwnSeparateWeightedSequences() {
        Map<String, Long> selected = IntStream.range(0, 1200).parallel().mapToObj(index -> {
            final AiVirtualModelPool.Route route = pool.route("alice", "chat", TEXT);
            route.selectFallback(id -> true);
            return route.select(id -> true);
        }).collect(Collectors.groupingBy(id -> id, Collectors.counting()));
        assertEquals(Map.of("ordinary", 900L, "expensive", 300L), selected);
    }

    @Test
    void cooldownIsBoundedMonotonicAndSharedOnlyByTheSameTenantsTarget() {
        final AiVirtualModelPool.Route alice = pool.route("alice", "chat", TEXT);
        final AiVirtualModelPool.Route otherAlias = pool.route("alice", "other", TEXT);
        final AiVirtualModelPool.Route bob = pool.route("bob", "chat", TEXT);
        alice.throttled("expensive", Duration.ofDays(800));
        alice.throttled("expensive", Duration.ofMillis(1));
        assertFalse(otherAlias.eligible("expensive"));
        assertTrue(bob.eligible("expensive"));
        assertEquals("ordinary", alice.select(id -> true));
        time.addAndGet(TimeUnit.MILLISECONDS.toNanos(AiModelRoutingPolicy.MAX_COOLDOWN_MILLIS) - 1);
        assertFalse(alice.eligible("expensive"));
        time.incrementAndGet();
        assertTrue(alice.eligible("expensive"));
        alice.throttled("expensive");
        assertFalse(alice.eligible("expensive"));
        time.addAndGet(TimeUnit.MILLISECONDS.toNanos(text.cooldownMillis()));
        assertTrue(alice.eligible("expensive"));
    }

    @Test
    void laterThrottleCountsAcrossWeightChangesOnlyForTheSameAuthorizedBinding() {
        AiModelRoutingPolicy reordered = new AiModelRoutingPolicy(2, Map.of("expensive", imageTool, "ordinary", text),
                Map.of("alice", Map.of("chat", Map.of("expensive", 3, "ordinary", 1)), "new-tenant", Map.of("chat", weights)));
        var next = new AiVirtualModelPool(reordered, pool);
        pool.route("alice", "chat", TEXT).throttled("expensive");
        assertFalse(next.route("alice", "chat", TEXT).eligible("expensive"));
        assertTrue(next.route("new-tenant", "chat", TEXT).eligible("expensive"));
        var rotated = new Target(text.provider(), text.baseUrl(), text.model(), text.credentialRef(), "v2",
                true, text.cooldownMillis(), text.protocols(), text.capabilities());
        var changed = new AiVirtualModelPool(new AiModelRoutingPolicy(3, Map.of("expensive", rotated, "ordinary", text), reordered.tenants()), next);
        assertTrue(changed.route("alice", "chat", TEXT).eligible("expensive"));
    }

    @Test
    void grantsCapabilitiesAndTemporaryExhaustionHaveDistinctOutcomes() throws IOException {
        var need = AiModelRequirements.from(CHAT, JSON.readTree("""
                {"tools":[{"type":"function"}],"messages":[{"role":"user","content":[{"type":"image_url"}]}],
                 "response_format":{"type":"json_schema","json_schema":{"schema":{"type":"object","properties":{"x":{"type":"string"}}}}}}
                """), true);
        var route = pool.route("alice", "chat", need);
        assertEquals("expensive", route.select(id -> true));
        assertFalse(route.eligible("ordinary"));
        assertEquals(AiProxyException.Kind.ROUTE_UNAVAILABLE, assertThrows(AiProxyException.class, () -> route.select(id -> false)).getKind());
        var noAudio = pool.route("alice", "chat", new AiModelRequirements(CHAT, Set.of("AUDIO_INPUT")));
        assertEquals(AiProxyException.Kind.REQUEST, assertThrows(AiProxyException.class, () -> noAudio.select(id -> true)).getKind());
        assertEquals(AiProxyException.Kind.ACCESS_DENIED, assertThrows(AiProxyException.class, () -> pool.route("unbound", "chat", TEXT)).getKind());
        assertEquals(AiProxyException.Kind.ACCESS_DENIED, assertThrows(AiProxyException.class, () -> pool.route("alice", "private", TEXT)).getKind());
    }

    @Test
    void responsesFormatAndUnknownModalitiesNeverSilentlyLoseRequirements() throws IOException {
        var body = JSON.readTree("""
                {"input":[{"role":"user","content":[{"type":"input_image"}]}],"text":{"format":{"type":"json_object"}}}
                """);
        assertEquals(Set.of("TEXT_OUTPUT", "IMAGE_INPUT", "JSON_MODE"),
                AiModelRequirements.from("openai-responses", body, false).capabilities());
        assertThrows(AiProxyException.class, () -> AiModelRequirements.from(CHAT, JSON.readTree("""
                {"messages":[{"role":"user","content":[{"type":"unsupported-media"}]}]}
                """), false));
        assertThrows(AiProxyException.class, () -> AiModelRequirements.from(CHAT, JSON.readTree("""
                {"response_format":{"type":"json_schema","json_schema":{"schema":{"type":"string","pattern":"foo"}}}}
                """), false));
    }

    private static Target target(final Set<String> capabilities) {
        return new Target("openai", "https://models.example", "model", "ref", "v1", true, 5000, Set.of(CHAT), capabilities);
    }
}
