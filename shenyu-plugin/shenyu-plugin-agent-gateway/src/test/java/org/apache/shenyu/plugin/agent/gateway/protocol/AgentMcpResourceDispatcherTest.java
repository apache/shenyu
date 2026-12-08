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
import java.util.Set;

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

    private static AgentResourceProvider localProvider(final String name, final String uri,
                                                       final boolean template, final String text) {
        AgentResourceDefinition def = new AgentResourceDefinition(name, uri, "desc", "text/plain", template);
        return new AgentResourceProvider() {
            @Override
            public AgentResourceDefinition getDefinition() {
                return def;
            }

            @Override
            public Mono<List<AgentResourceContent>> read(final AgentResourceInvocation invocation) {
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
        return new AgentMcpExecutionContext("req-1", "alice", "rule-1", 1L,
                Set.of(), Set.of(), Instant.MAX, AgentGatewayResultFilterConfig.empty(), ruleResources, grants);
    }

    private static AgentMcpRequest request(final String method, final ObjectNode params) {
        ObjectNode meta = params.putObject("_meta");
        meta.putObject("io.modelcontextprotocol/clientCapabilities");
        return new AgentMcpRequest(MAPPER.getNodeFactory().numberNode(1), method, params);
    }
}
