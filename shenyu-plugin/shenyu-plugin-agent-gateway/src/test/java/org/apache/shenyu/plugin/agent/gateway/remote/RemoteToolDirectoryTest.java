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

package org.apache.shenyu.plugin.agent.gateway.remote;

import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ObjectNode;
import com.google.gson.JsonObject;
import io.modelcontextprotocol.spec.McpSchema;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentToolInvocation;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentToolProvider;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentToolRegistry;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Mono;
import reactor.core.scheduler.Schedulers;

import java.math.BigDecimal;
import java.time.Duration;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class RemoteToolDirectoryTest {

    private static final Duration WAIT = Duration.ofSeconds(5);

    private static final ObjectMapper JSON = new ObjectMapper();

    @Test
    void forwardsExactDecimalArgumentsToRawToolCallbacks() {
        BigDecimal amount = new BigDecimal("0.1234567890123456789");
        RemoteToolDirectory.Target source = new RemoteToolDirectory.Target("alpha", cursor -> Mono.just(page("lookup")),
                request -> Mono.error(new UnsupportedOperationException()), request -> {
                    assertEquals(amount, request.arguments().get("amount"));
                    return Mono.just(JSON.createObjectNode());
                });
        RemoteToolDirectory directory = RemoteToolDirectory.discover(List.of(source), 4, 16).block(WAIT);
        assertNotNull(directory);
        Set<String> allowed = Set.of("alpha.lookup");
        assertNotNull(directory.callRaw("alpha.lookup", allowed, allowed, Map.of("amount", amount)).block(WAIT));
    }

    @Test
    void serialAndBoundedDiscoveryProduceIdenticalDirectories() {
        List<RemoteToolDirectory.Target> source = List.of(target("alpha"), target("beta"), target("gamma"));
        RemoteToolDirectory serial = RemoteToolDirectory.discover(source, 4, 16, 1).block(WAIT);
        RemoteToolDirectory bounded = RemoteToolDirectory.discover(source, 4, 16, 3).block(WAIT);
        assertNotNull(serial);
        assertNotNull(bounded);
        assertEquals(serial.names(), bounded.names());
        assertEquals(Set.of("alpha.lookup", "beta.lookup", "gamma.lookup"), bounded.names());
    }

    @Test
    void boundedConcurrencyOverlapsIndependentTargetDiscovery() {
        int targets = 4;
        // Every target blocks until all four have been subscribed; only genuine overlap can release the barrier.
        CountDownLatch barrier = new CountDownLatch(targets);
        List<RemoteToolDirectory.Target> source = new ArrayList<>();
        for (int index = 0; index < targets; index++) {
            String name = "srv" + index;
            source.add(new RemoteToolDirectory.Target(
                name,
                cursor -> Mono.fromCallable(() -> {
                    barrier.countDown();
                    assertTrue(barrier.await(3, TimeUnit.SECONDS), "targets were not discovered concurrently");
                    return page("lookup");
                }).subscribeOn(Schedulers.boundedElastic()),
                request -> Mono.error(new UnsupportedOperationException()),
                request -> Mono.error(new UnsupportedOperationException())
            ));
        }
        RemoteToolDirectory directory = RemoteToolDirectory.discover(source, 4, 16, targets).block(WAIT);
        assertNotNull(directory);
        assertEquals(targets, directory.names().size());
        assertEquals(0, barrier.getCount());
    }

    @Test
    void defaultDiscoverOverloadStaysSerialized() {
        var first = reactor.core.publisher.Sinks.<McpSchema.ListToolsResult>one();
        var second = reactor.core.publisher.Sinks.<McpSchema.ListToolsResult>one();
        List<RemoteToolDirectory.Target> source = List.of(
            new RemoteToolDirectory.Target(
                "alpha", cursor -> first.asMono(),
                request -> Mono.error(new UnsupportedOperationException()),
                request -> Mono.error(new UnsupportedOperationException())
            ),
            new RemoteToolDirectory.Target(
                "beta", cursor -> second.asMono(),
                request -> Mono.error(new UnsupportedOperationException()),
                request -> Mono.error(new UnsupportedOperationException())
            )
        );
        var pending = RemoteToolDirectory.discover(source, 4, 16).toFuture();
        try {
            assertEquals(1, first.currentSubscriberCount());
            assertEquals(0, second.currentSubscriberCount());
            first.tryEmitValue(page("lookup"));
            assertEquals(1, second.currentSubscriberCount());
            second.tryEmitValue(page("lookup"));
            RemoteToolDirectory directory = Mono.fromFuture(pending).block(WAIT);
            assertNotNull(directory);
            assertEquals(Set.of("alpha.lookup", "beta.lookup"), directory.names());
        } finally {
            pending.cancel(true);
        }
    }

    @Test
    void duplicateServerNameIsRejectedRegardlessOfConcurrency() {
        List<RemoteToolDirectory.Target> source = List.of(target("dup"), target("dup"));
        assertThrows(IllegalArgumentException.class, () -> RemoteToolDirectory.discover(source, 4, 16, 2).block(WAIT));
    }

    @Test
    void totalToolLimitIsEnforcedUnderBoundedConcurrency() {
        List<RemoteToolDirectory.Target> source = List.of(target("a"), target("b"), target("c"));
        assertThrows(IllegalArgumentException.class, () -> RemoteToolDirectory.discover(source, 4, 2, 3).block(WAIT));
    }

    @Test
    void concurrencyOutsideBoundedRangeIsRejected() {
        List<RemoteToolDirectory.Target> source = List.of(target("alpha"));
        assertThrows(IllegalArgumentException.class, () -> RemoteToolDirectory.discover(source, 4, 16, 0).block(WAIT));
        assertThrows(IllegalArgumentException.class, () -> RemoteToolDirectory.discover(source, 4, 16, 9).block(WAIT));
    }

    @Test
    void validDescriptionAllowsRemoteToolDiscovery() {
        RemoteToolDirectory.Target alpha = targetWithTools("alpha", List.of(toolWithDescription("lookup", "Look up an item")));
        RemoteToolDirectory directory = RemoteToolDirectory.discover(List.of(alpha), 4, 16).block(WAIT);
        assertNotNull(directory);
        assertEquals(Set.of("alpha.lookup"), directory.names());
        assertEquals("Look up an item", directory.definitions(Set.of("alpha.lookup"), Set.of("alpha.lookup")).get("alpha.lookup").description());
    }

    @Test
    void omittedDescriptionIsAllowedForRemoteTools() {
        RemoteToolDirectory.Target alpha = targetWithTools("alpha", List.of(toolWithoutDescription("lookup")));
        RemoteToolDirectory directory = RemoteToolDirectory.discover(List.of(alpha), 4, 16).block(WAIT);
        assertNotNull(directory);
        assertEquals(Set.of("alpha.lookup"), directory.names());
        assertNull(directory.definitions(Set.of("alpha.lookup"), Set.of("alpha.lookup")).get("alpha.lookup").description());
    }

    @Test
    void nullDescriptionIsAllowedForRemoteTools() {
        RemoteToolDirectory.Target alpha = targetWithTools("alpha", List.of(toolWithDescription("lookup", null)));
        RemoteToolDirectory directory = RemoteToolDirectory.discover(List.of(alpha), 4, 16).block(WAIT);
        assertNotNull(directory);
        assertEquals(Set.of("alpha.lookup"), directory.names());
        assertNull(directory.definitions(Set.of("alpha.lookup"), Set.of("alpha.lookup")).get("alpha.lookup").description());
    }

    @Test
    void blankDescriptionIsAllowedForRemoteTools() {
        RemoteToolDirectory.Target alpha = targetWithTools("alpha", List.of(toolWithDescription("lookup", "   \t  ")));
        RemoteToolDirectory directory = RemoteToolDirectory.discover(List.of(alpha), 4, 16).block(WAIT);
        assertNotNull(directory);
        assertEquals(Set.of("alpha.lookup"), directory.names());
        assertEquals("   \t  ", directory.definitions(Set.of("alpha.lookup"), Set.of("alpha.lookup")).get("alpha.lookup").description());
    }

    @Test
    void mixedDirectoryDiscoversAllToolsWhenSomeOmitOrHaveBlankDescription() {
        RemoteToolDirectory.Target sameTargetMixed = targetWithTools("alpha", List.of(
            toolWithDescription("valid", "Valid sibling tool"),
            toolWithoutDescription("missing_desc")
        ));
        RemoteToolDirectory sameTargetDirectory = RemoteToolDirectory.discover(List.of(sameTargetMixed), 4, 16).block(WAIT);
        assertNotNull(sameTargetDirectory);
        assertEquals(Set.of("alpha.valid", "alpha.missing_desc"), sameTargetDirectory.names());

        RemoteToolDirectory.Target healthy = targetWithTools("alpha", List.of(toolWithDescription("valid", "Valid remote tool")));
        RemoteToolDirectory.Target blankDesc = targetWithTools("beta", List.of(toolWithDescription("blank_desc", " ")));
        RemoteToolDirectory crossTargetDirectory = RemoteToolDirectory.discover(List.of(healthy, blankDesc), 4, 16).block(WAIT);
        assertNotNull(crossTargetDirectory);
        assertEquals(Set.of("alpha.valid", "beta.blank_desc"), crossTargetDirectory.names());
    }

    @Test
    void remoteToolWithoutDescriptionStillValidatesInputSchema() {
        Map<String, Object> invalidHeader = new LinkedHashMap<>();
        invalidHeader.put("name", "bad");
        invalidHeader.put("inputSchema", Map.of("type", "object", "properties",
            Map.of("x", Map.of("type", "string", "x-mcp-header", "X-Bad"))));
        RemoteToolDirectory.Target alpha = targetWithTools("alpha", List.of(invalidHeader));
        assertThrows(IllegalArgumentException.class,
            () -> RemoteToolDirectory.discover(List.of(alpha), 4, 16).block(WAIT));

        Map<String, Object> externalRef = new LinkedHashMap<>();
        externalRef.put("name", "bad_ref");
        externalRef.put("inputSchema", Map.of("type", "object", "properties",
            Map.of("x", Map.of("$ref", "https://example.invalid/schema.json"))));
        RemoteToolDirectory.Target beta = targetWithTools("beta", List.of(externalRef));
        assertThrows(IllegalArgumentException.class,
            () -> RemoteToolDirectory.discover(List.of(beta), 4, 16).block(WAIT));

        Map<String, Object> nonObject = new LinkedHashMap<>();
        nonObject.put("name", "bad_type");
        nonObject.put("inputSchema", Map.of("type", "string"));
        RemoteToolDirectory.Target gamma = targetWithTools("gamma", List.of(nonObject));
        assertThrows(IllegalArgumentException.class,
            () -> RemoteToolDirectory.discover(List.of(gamma), 4, 16).block(WAIT));
    }

    @Test
    void nullToolEntryIsRejectedWithIllegalArgumentException() {
        List<Map<String, Object>> tools = new ArrayList<>();
        tools.add(null);
        RemoteToolDirectory.Target alpha = targetWithTools("alpha", tools);
        IllegalArgumentException error = assertThrows(IllegalArgumentException.class,
            () -> RemoteToolDirectory.discover(List.of(alpha), 4, 16).block(WAIT));
        assertEquals("Invalid tool definition", error.getMessage());
    }

    @Test
    void localToolsStillRequireNonBlankDescription() {
        McpSchema.Tool nullDesc = JSON.convertValue(toolWithDescription("local", null), McpSchema.Tool.class);
        McpSchema.Tool blankDesc = JSON.convertValue(toolWithDescription("local", "  "), McpSchema.Tool.class);
        assertThrows(IllegalArgumentException.class, () -> new RemoteToolDirectory.LocalTool(nullDesc, req -> Mono.empty()));
        assertThrows(IllegalArgumentException.class, () -> new RemoteToolDirectory.LocalTool(blankDesc, req -> Mono.empty()));
        assertThrows(NullPointerException.class, () -> new AgentToolRegistry(List.of(localProvider("local", null))));
        assertThrows(IllegalArgumentException.class, () -> new AgentToolRegistry(List.of(localProvider("local", "  "))));
    }

    private static AgentToolProvider localProvider(final String name, final String description) {
        JsonObject schema = new JsonObject();
        schema.addProperty("type", "object");
        return new AgentToolProvider() {
            @Override
            public String getName() {
                return name;
            }

            @Override
            public String getDescription() {
                return description;
            }

            @Override
            public JsonObject getInputSchema() {
                return schema;
            }

            @Override
            public void validate(final JsonObject arguments) {
            }

            @Override
            public Mono<JsonObject> invoke(final AgentToolInvocation invocation) {
                return Mono.just(new JsonObject());
            }
        };
    }

    private static RemoteToolDirectory.Target target(final String name) {
        return new RemoteToolDirectory.Target(
            name,
            cursor -> Mono.just(page("lookup")),
            request -> Mono.error(new UnsupportedOperationException()),
            request -> Mono.error(new UnsupportedOperationException())
        );
    }

    private static RemoteToolDirectory.Target targetWithTools(final String name, final List<Map<String, Object>> tools) {
        ObjectNode node = JSON.createObjectNode();
        node.set("tools", JSON.valueToTree(tools));
        McpSchema.ListToolsResult result = JSON.convertValue(node, McpSchema.ListToolsResult.class);
        return new RemoteToolDirectory.Target(
            name,
            cursor -> Mono.just(result),
            request -> Mono.error(new UnsupportedOperationException()),
            request -> Mono.error(new UnsupportedOperationException())
        );
    }

    private static Map<String, Object> toolWithDescription(final String toolName, final String description) {
        Map<String, Object> tool = new LinkedHashMap<>();
        tool.put("name", toolName);
        tool.put("description", description);
        tool.put("inputSchema", Map.of("type", "object", "properties", Map.of("token", Map.of("type", "string"))));
        return tool;
    }

    private static Map<String, Object> toolWithoutDescription(final String toolName) {
        Map<String, Object> tool = new LinkedHashMap<>();
        tool.put("name", toolName);
        tool.put("inputSchema", Map.of("type", "object", "properties", Map.of("token", Map.of("type", "string"))));
        return tool;
    }

    private static McpSchema.ListToolsResult page(final String toolName) {
        Map<String, Object> tool = Map.of("name", toolName, "description", "unit tool",
            "inputSchema", Map.of("type", "object", "properties", Map.of("token", Map.of("type", "string"))));
        ObjectNode node = JSON.createObjectNode();
        node.set("tools", JSON.valueToTree(List.of(tool)));
        return JSON.convertValue(node, McpSchema.ListToolsResult.class);
    }
}
