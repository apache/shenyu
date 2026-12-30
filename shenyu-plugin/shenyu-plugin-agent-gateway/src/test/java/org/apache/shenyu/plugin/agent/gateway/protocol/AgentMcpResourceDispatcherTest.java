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

package org.apache.shenyu.plugin.agent.gateway.protocol;

import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ObjectNode;
import com.google.gson.JsonObject;
import org.apache.shenyu.common.dto.AgentGatewayResultFilterConfig;
import org.apache.shenyu.plugin.agent.gateway.resource.AgentResourceContent;
import org.apache.shenyu.plugin.agent.gateway.resource.AgentResourceDefinition;
import org.apache.shenyu.plugin.agent.gateway.resource.AgentResourceInvocation;
import org.apache.shenyu.plugin.agent.gateway.resource.AgentResourceProvider;
import org.apache.shenyu.plugin.agent.gateway.resource.AgentResourceRegistry;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.time.Instant;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AgentMcpResourceDispatcher}.
 */
public final class AgentMcpResourceDispatcherTest {

    private static final ObjectMapper MAPPER = new ObjectMapper();

    @Test
    public void testValidateChecksCollisionsLimitsAndUnregisteredRuleResources() {
        AgentResourceRegistry registry = new AgentResourceRegistry(List.of(
                localProvider("local-doc", "docs://readme", false, "readme-body")));
        final AgentMcpResourceDispatcher dispatcher = new AgentMcpResourceDispatcher(registry);

        AgentMcpRemoteCatalog.Snapshot validRemote = snapshot(Map.of(
                "remote-doc", remoteMeta("remote-doc", "mcp-resource://srv/a", false)), null);
        dispatcher.validate(context(Set.of("local-doc", "remote-doc"), Set.of("local-doc", "remote-doc")), validRemote);

        AgentMcpRemoteCatalog.Snapshot colliding = snapshot(Map.of(
                "local-doc", remoteMeta("local-doc", "mcp-resource://srv/dup", false)), null);
        assertThrows(IllegalStateException.class,
                () -> dispatcher.validate(context(Set.of("local-doc"), Set.of("local-doc")), colliding));

        Map<String, ObjectNode> tooMany = new LinkedHashMap<>();
        for (int i = 0; i < 32; i++) {
            tooMany.put("r-" + i, remoteMeta("r-" + i, "mcp-resource://srv/" + i, false));
        }
        assertThrows(IllegalStateException.class,
                () -> dispatcher.validate(context(Set.of("local-doc"), Set.of("local-doc")), snapshot(tooMany, null)));

        assertThrows(IllegalStateException.class,
                () -> dispatcher.validate(context(Set.of("missing-res"), Set.of("missing-res")), validRemote));
    }

    @Test
    public void testDispatchListAndTemplatesFilterByAuthorizationAndRejectCursor() {
        AgentResourceRegistry registry = new AgentResourceRegistry(List.of(
                localProvider("local-static", "docs://static", false, "static"),
                localProvider("local-tmpl", "docs://items/{id}", true, "tmpl")));
        final AgentMcpResourceDispatcher dispatcher = new AgentMcpResourceDispatcher(registry);

        Map<String, ObjectNode> remoteDefs = new LinkedHashMap<>();
        remoteDefs.put("remote-static", remoteMeta("remote-static", "mcp-resource://srv/s", false));
        remoteDefs.put("remote-denied", remoteMeta("remote-denied", "mcp-resource://srv/d", false));
        remoteDefs.put("remote-tmpl", remoteMeta("remote-tmpl", "mcp-resource://srv/t/{id}", true));
        AgentMcpRemoteCatalog.Snapshot remote = snapshot(remoteDefs, null);

        AgentMcpExecutionContext ctx = context(
                Set.of("local-static", "local-tmpl", "remote-static", "remote-denied", "remote-tmpl"),
                Set.of("local-static", "local-tmpl", "remote-static", "remote-tmpl"));

        ObjectNode cursorParams = MAPPER.createObjectNode().put("cursor", "page-2");
        StepVerifier.create(dispatcher.dispatch(request("resources/list", cursorParams), ctx, remote))
                .expectErrorSatisfies(error -> {
                    AgentMcpProtocolException ex = (AgentMcpProtocolException) error;
                    assertEquals(400, ex.getHttpStatus());
                    assertEquals(-32602, ex.getCode());
                })
                .verify();

        StepVerifier.create(dispatcher.dispatch(request("resources/list", MAPPER.createObjectNode()), ctx, remote))
                .assertNext(result -> {
                    assertEquals(2, result.path("resources").size());
                    assertTrue(result.path("resources").toString().contains("local-static"));
                    assertTrue(result.path("resources").toString().contains("remote-static"));
                })
                .verifyComplete();

        StepVerifier.create(dispatcher.dispatch(request("resources/templates/list", MAPPER.createObjectNode()), ctx, remote))
                .assertNext(result -> {
                    assertEquals(2, result.path("resourceTemplates").size());
                    assertTrue(result.path("resourceTemplates").toString().contains("local-tmpl"));
                    assertTrue(result.path("resourceTemplates").toString().contains("remote-tmpl"));
                })
                .verifyComplete();
    }

    @Test
    public void testDispatchReadRoutesToLocalOrRemoteAndRejectsUnavailableOrAmbiguousUri() {
        AgentResourceRegistry registry = new AgentResourceRegistry(List.of(
                localProvider("local-doc", "docs://readme", false, "hello-local")));
        final AgentMcpResourceDispatcher dispatcher = new AgentMcpResourceDispatcher(registry);

        ObjectNode remoteReadResult = MAPPER.createObjectNode();
        remoteReadResult.putArray("contents").addObject().put("uri", "mcp-resource://srv/r1").put("text", "hello-remote");
        AgentMcpRemoteCatalog.Snapshot remote = snapshot(
                Map.of("remote-doc", remoteMeta("remote-doc", "mcp-resource://srv/r1", false)),
                remoteReadResult);
        AgentMcpExecutionContext ctx = context(Set.of("local-doc", "remote-doc"), Set.of("local-doc", "remote-doc"));

        StepVerifier.create(dispatcher.dispatch(
                        request("resources/read", MAPPER.createObjectNode().put("uri", "docs://readme")), ctx, remote))
                .assertNext(result -> assertEquals("hello-local", result.path("contents").get(0).path("text").asText()))
                .verifyComplete();

        StepVerifier.create(dispatcher.dispatch(
                        request("resources/read", MAPPER.createObjectNode().put("uri", "mcp-resource://srv/r1")), ctx, remote))
                .assertNext(result -> assertEquals("hello-remote", result.path("contents").get(0).path("text").asText()))
                .verifyComplete();

        StepVerifier.create(dispatcher.dispatch(
                        request("resources/read", MAPPER.createObjectNode().put("uri", "docs://unknown")), ctx, remote))
                .expectErrorSatisfies(error -> {
                    AgentMcpProtocolException ex = (AgentMcpProtocolException) error;
                    assertEquals(403, ex.getHttpStatus());
                    assertEquals(-32002, ex.getCode());
                })
                .verify();
    }

    @Test
    public void testDispatchReadRejectsAmbiguousUriWithoutInvokingAnyProvider() {
        AtomicInteger localReads = new AtomicInteger();
        AgentResourceRegistry registry = new AgentResourceRegistry(List.of(
                localProvider("local-direct", "docs://items/1", false, "direct", localReads),
                localProvider("local-template", "docs://items/{id}", true, "template", localReads)));
        final AgentMcpResourceDispatcher dispatcher = new AgentMcpResourceDispatcher(registry);

        AtomicInteger remoteReads = new AtomicInteger();
        Map<String, ObjectNode> remoteDefs = new LinkedHashMap<>();
        remoteDefs.put("remote-direct", remoteMeta("remote-direct", "mcp-resource://srv/r1", false));
        remoteDefs.put("remote-template", remoteMeta("remote-template", "mcp-resource://srv/{id}", true));
        AgentMcpRemoteCatalog.Snapshot remote = snapshot(remoteDefs, MAPPER.createObjectNode(), remoteReads);

        AgentMcpExecutionContext ctx = context(
                Set.of("local-direct", "local-template", "remote-direct", "remote-template"),
                Set.of("local-direct", "local-template", "remote-direct", "remote-template"));

        // Two allowed local definitions match the same URI.
        StepVerifier.create(dispatcher.dispatch(
                        request("resources/read", MAPPER.createObjectNode().put("uri", "docs://items/1")), ctx, remote))
                .expectErrorSatisfies(error -> {
                    AgentMcpProtocolException ex = (AgentMcpProtocolException) error;
                    assertEquals(403, ex.getHttpStatus());
                    assertEquals(-32002, ex.getCode());
                })
                .verify();

        // Two allowed remote definitions match the same URI, where only the dispatcher guard protects the read.
        StepVerifier.create(dispatcher.dispatch(
                        request("resources/read", MAPPER.createObjectNode().put("uri", "mcp-resource://srv/r1")), ctx, remote))
                .expectErrorSatisfies(error -> {
                    AgentMcpProtocolException ex = (AgentMcpProtocolException) error;
                    assertEquals(403, ex.getHttpStatus());
                    assertEquals(-32002, ex.getCode());
                })
                .verify();

        assertEquals(0, localReads.get());
        assertEquals(0, remoteReads.get());
    }

    @Test
    public void testDispatchReadPropagatesTenantAndPreservesUnscopedContext() {
        AtomicReference<AgentResourceInvocation> captured = new AtomicReference<>();
        AgentResourceRegistry registry = new AgentResourceRegistry(List.of(
                capturingLocalProvider("local-doc", "docs://readme", false, "readme-body", captured),
                capturingLocalProvider("local-tmpl", "docs://items/{id}", true, "item-body", captured)));
        final AgentMcpResourceDispatcher dispatcher = new AgentMcpResourceDispatcher(registry);
        Set<String> resources = Set.of("local-doc", "local-tmpl");

        AgentMcpExecutionContext tenantAlpha = context(resources, resources, "tenant-alpha");
        StepVerifier.create(dispatcher.dispatch(
                        request("resources/read", MAPPER.createObjectNode().put("uri", "docs://readme")), tenantAlpha, null))
                .assertNext(result -> assertEquals("readme-body", result.path("contents").get(0).path("text").asText()))
                .verifyComplete();
        assertEquals(Optional.of("tenant-alpha"), captured.get().getContext().getTenant());
        assertEquals("alice", captured.get().getContext().getSubject());
        assertEquals("req-1", captured.get().getContext().getRequestId());
        assertEquals("rule-1", captured.get().getContext().getRuleId());
        assertEquals(1L, captured.get().getContext().getConfigurationVersion());

        StepVerifier.create(dispatcher.dispatch(
                        request("resources/read", MAPPER.createObjectNode().put("uri", "docs://items/42")), tenantAlpha, null))
                .assertNext(result -> assertEquals("item-body", result.path("contents").get(0).path("text").asText()))
                .verifyComplete();
        assertEquals(Optional.of("tenant-alpha"), captured.get().getContext().getTenant());
        assertEquals(Map.of("id", "42"), captured.get().getVariables());

        AgentMcpExecutionContext tenantBeta = context(resources, resources, "tenant-beta");
        StepVerifier.create(dispatcher.dispatch(
                        request("resources/read", MAPPER.createObjectNode().put("uri", "docs://readme")), tenantBeta, null))
                .assertNext(result -> assertEquals("readme-body", result.path("contents").get(0).path("text").asText()))
                .verifyComplete();
        assertEquals(Optional.of("tenant-beta"), captured.get().getContext().getTenant());

        AgentMcpExecutionContext unscoped = context(resources, resources, null);
        StepVerifier.create(dispatcher.dispatch(
                        request("resources/read", MAPPER.createObjectNode().put("uri", "docs://readme")), unscoped, null))
                .assertNext(result -> assertEquals("readme-body", result.path("contents").get(0).path("text").asText()))
                .verifyComplete();
        assertEquals(Optional.empty(), captured.get().getContext().getTenant());
    }

    private static AgentResourceProvider capturingLocalProvider(final String name, final String uri, final boolean template,
                                                                final String text, final AtomicReference<AgentResourceInvocation> captured) {
        AgentResourceDefinition def = new AgentResourceDefinition(name, uri, "desc", "text/plain", template);
        return new AgentResourceProvider() {
            @Override
            public AgentResourceDefinition getDefinition() {
                return def;
            }

            @Override
            public Mono<List<AgentResourceContent>> read(final AgentResourceInvocation invocation) {
                captured.set(invocation);
                return Mono.just(List.of(AgentResourceContent.text(invocation.getUri(), "text/plain", text)));
            }
        };
    }

    private static AgentResourceProvider localProvider(final String name, final String uri,
                                                       final boolean template, final String text) {
        return localProvider(name, uri, template, text, new AtomicInteger());
    }

    private static AgentResourceProvider localProvider(final String name, final String uri, final boolean template,
                                                       final String text, final AtomicInteger reads) {
        AgentResourceDefinition def = new AgentResourceDefinition(name, uri, "desc", "text/plain", template);
        return new AgentResourceProvider() {
            @Override
            public AgentResourceDefinition getDefinition() {
                return def;
            }

            @Override
            public Mono<List<AgentResourceContent>> read(final AgentResourceInvocation invocation) {
                reads.incrementAndGet();
                return Mono.just(List.of(AgentResourceContent.text(invocation.getUri(), "text/plain", text)));
            }
        };
    }

    private static ObjectNode remoteMeta(final String name, final String uri, final boolean template) {
        ObjectNode node = MAPPER.createObjectNode();
        node.put("name", name);
        node.put(template ? "uriTemplate" : "uri", uri);
        node.put("description", "remote");
        node.put("mimeType", "text/plain");
        return node;
    }

    private static AgentMcpRemoteCatalog.Snapshot snapshot(final Map<String, ObjectNode> resources,
                                                           final ObjectNode readResult) {
        return snapshot(resources, readResult, new AtomicInteger());
    }

    private static AgentMcpRemoteCatalog.Snapshot snapshot(final Map<String, ObjectNode> resources,
                                                           final ObjectNode readResult, final AtomicInteger reads) {
        return new AgentMcpRemoteCatalog.Snapshot() {
            @Override
            public Map<String, ObjectNode> definitions() {
                return Map.of();
            }

            @Override
            public Map<String, ObjectNode> resourceDefinitions() {
                return resources;
            }

            @Override
            public Mono<ObjectNode> readResource(final String uri, final AgentMcpExecutionContext context) {
                reads.incrementAndGet();
                return Mono.just(readResult);
            }

            @Override
            public Mono<ObjectNode> invoke(final String toolName, final JsonObject arguments,
                                           final AgentMcpExecutionContext context) {
                return Mono.empty();
            }
        };
    }

    private static AgentMcpExecutionContext context(final Set<String> ruleResources, final Set<String> grants) {
        return context(ruleResources, grants, null);
    }

    private static AgentMcpExecutionContext context(final Set<String> ruleResources, final Set<String> grants, final String tenant) {
        return new AgentMcpExecutionContext("req-1", "alice", "rule-1", 1L,
                Set.of(), Set.of(), Instant.MAX, AgentGatewayResultFilterConfig.empty(), ruleResources, grants, tenant);
    }

    private static AgentMcpRequest request(final String method, final ObjectNode params) {
        ObjectNode meta = params.putObject("_meta");
        meta.putObject("io.modelcontextprotocol/clientCapabilities");
        return new AgentMcpRequest(MAPPER.getNodeFactory().numberNode(1), method, params);
    }
}
