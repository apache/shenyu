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
import com.google.gson.JsonParser;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.AgentGatewayMcpConfig;
import org.apache.shenyu.common.metrics.AgentMcpCallObserver;
import org.apache.shenyu.common.metrics.AgentMcpCallObserver.Outcome;
import org.apache.shenyu.common.metrics.AgentMcpTerminalEvent;
import org.apache.shenyu.common.metrics.AgentMcpTerminalObserver;
import org.apache.shenyu.plugin.agent.gateway.AgentTrafficContext;
import org.apache.shenyu.plugin.agent.gateway.remote.RemoteResourceDirectory;
import org.apache.shenyu.plugin.agent.gateway.resource.AgentResourceContent;
import org.apache.shenyu.plugin.agent.gateway.resource.AgentResourceDefinition;
import org.apache.shenyu.plugin.agent.gateway.resource.AgentResourceInvocation;
import org.apache.shenyu.plugin.agent.gateway.resource.AgentResourceNamespace;
import org.apache.shenyu.plugin.agent.gateway.resource.AgentResourceProvider;
import org.apache.shenyu.plugin.agent.gateway.resource.AgentResourceRegistry;
import org.apache.shenyu.plugin.agent.gateway.security.AgentMcpIdentity;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentToolRegistry;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpHeaders;
import org.springframework.http.MediaType;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import reactor.core.publisher.Mono;

import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Function;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

class AgentMcpResourceReadObservationTest {

    private static final Duration WAIT = Duration.ofSeconds(3);

    private static final String SECRET_BODY = "secret-resource-body";

    private static final String SECRET_TOKEN = "secret-bearer-token";

    private static final String LOCAL_URI = "docs://private/secret-item";

    private static final String REMOTE_TEMPLATE = "orders://item/{id}";

    private final ObjectMapper mapper = new ObjectMapper();

    @Test
    void localResourceReadRecordsAttemptOnlyWhenExecutionStartsAndHidesUriAndContent() {
        RecordingObserver observer = new RecordingObserver();
        AtomicInteger toolCalls = new AtomicInteger();
        AgentMcpHttpHandler success = localHandler(observer,
                input -> Mono.just(List.of(AgentResourceContent.text(input.getUri(), "text/plain", SECRET_BODY))),
                Set.of("local.doc"));
        MockServerWebExchange ok = exchange("resources/read", LOCAL_URI, toolCalls);
        success.handle(ok, config("local.doc", 2000), traffic("local-ok"), 1).block(WAIT);
        assertEquals(200, ok.getResponse().getStatusCode().value());
        assertEquals(1, observer.attempts.size());
        assertEquals(1, observer.terminals.size());
        assertEventSanitized(observer.attempts.get(0), "resources/read", Outcome.SUCCESS, LOCAL_URI);
        assertEventSanitized(observer.terminals.get(0), "resources/read", Outcome.SUCCESS, LOCAL_URI);
        assertEquals(0, toolCalls.get());

        // List and template list never record read attempts.
        for (String method : List.of("resources/list", "resources/templates/list")) {
            RecordingObserver listObserver = new RecordingObserver();
            AgentMcpHttpHandler listHandler = localHandler(listObserver,
                    input -> Mono.just(List.of(AgentResourceContent.text(input.getUri(), "text/plain", SECRET_BODY))),
                    Set.of("local.doc"));
            listHandler.handle(exchange(method, LOCAL_URI, toolCalls), config("local.doc", 2000), traffic("list-" + method), 1).block(WAIT);
            assertEquals(0, listObserver.attempts.size());
            assertEquals(1, listObserver.terminals.size());
            assertEquals(Outcome.SUCCESS, listObserver.terminals.get(0).getOutcome());
        }
        assertEquals(0, toolCalls.get());

        // Denied read never records an attempt.
        RecordingObserver deniedObserver = new RecordingObserver();
        AtomicInteger reads = new AtomicInteger();
        AgentMcpHttpHandler deniedHandler = localHandler(deniedObserver, input -> {
            reads.incrementAndGet();
            return Mono.just(List.of(AgentResourceContent.text(input.getUri(), "text/plain", SECRET_BODY)));
        }, Set.of());
        MockServerWebExchange denied = exchange("resources/read", LOCAL_URI, toolCalls);
        deniedHandler.handle(denied, config("local.doc", 2000), traffic("local-denied"), 1).block(WAIT);
        assertEquals(403, denied.getResponse().getStatusCode().value());
        assertEquals(0, reads.get());
        assertEquals(0, deniedObserver.attempts.size());
        assertEquals(1, deniedObserver.terminals.size());
        assertEventSanitized(deniedObserver.terminals.get(0), "resources/read", Outcome.REJECTED, LOCAL_URI);
        assertEquals(0, toolCalls.get());
    }

    @Test
    void localResourceTimeoutAndCancelRecordSingleAttemptAndTerminalEvent() {
        RecordingObserver timeoutObserver = new RecordingObserver();
        AtomicInteger toolCalls = new AtomicInteger();
        AtomicBoolean localStarted = new AtomicBoolean();
        AgentMcpHttpHandler timeoutHandler = localHandler(timeoutObserver, input -> {
            localStarted.set(true);
            return Mono.never();
        }, Set.of("local.doc"));
        MockServerWebExchange timedOut = exchange("resources/read", LOCAL_URI, toolCalls);
        timeoutHandler.handle(timedOut, config("local.doc", 400), traffic("local-timeout"), 1).block(WAIT);
        await().atMost(WAIT).until(() -> timeoutObserver.terminals.size() == 1);
        assertEquals(504, timedOut.getResponse().getStatusCode().value());
        assertTrue(localStarted.get());
        assertEquals(1, timeoutObserver.attempts.size());
        assertEquals(1, timeoutObserver.terminals.size());
        assertEventSanitized(timeoutObserver.attempts.get(0), "resources/read", Outcome.TIMEOUT, LOCAL_URI);
        assertEventSanitized(timeoutObserver.terminals.get(0), "resources/read", Outcome.TIMEOUT, LOCAL_URI);
        assertEquals(0, toolCalls.get());

        RecordingObserver cancelObserver = new RecordingObserver();
        AtomicBoolean cancelled = new AtomicBoolean();
        AgentMcpHttpHandler cancelHandler = localHandler(cancelObserver,
                input -> Mono.<List<AgentResourceContent>>never().doOnCancel(() -> cancelled.set(true)),
                Set.of("local.doc"));
        var subscription = cancelHandler.handle(exchange("resources/read", LOCAL_URI, toolCalls), config("local.doc", 5000),
                traffic("local-cancel"), 1).subscribe();
        subscription.dispose();
        assertTrue(cancelled.get());
        assertEquals(1, cancelObserver.attempts.size());
        assertEquals(1, cancelObserver.terminals.size());
        assertEventSanitized(cancelObserver.attempts.get(0), "resources/read", Outcome.CANCELLED, LOCAL_URI);
        assertEventSanitized(cancelObserver.terminals.get(0), "resources/read", Outcome.CANCELLED, LOCAL_URI);
        assertEquals(0, toolCalls.get());
    }

    @Test
    void remoteResourceReadCoversSuccessTimeoutCancelDeniedAndInvalidCanonicalUri() {
        String validUri = AgentResourceNamespace.expose("orders", "orders://item/42", false);
        AtomicInteger toolCalls = new AtomicInteger();

        RecordingObserver okObserver = new RecordingObserver();
        AgentMcpHttpHandler okHandler = remoteHandler(okObserver, uri -> Mono.just(remoteContents(uri, SECRET_BODY)), Set.of("orders.item"));
        MockServerWebExchange ok = exchange("resources/read", validUri, toolCalls);
        okHandler.handle(ok, config("orders.item", 2000), traffic("remote-ok"), 1).block(WAIT);
        assertEquals(200, ok.getResponse().getStatusCode().value());
        assertEquals(1, okObserver.attempts.size());
        assertEquals(1, okObserver.terminals.size());
        assertEventSanitized(okObserver.attempts.get(0), "resources/read", Outcome.SUCCESS, validUri);
        assertEventSanitized(okObserver.terminals.get(0), "resources/read", Outcome.SUCCESS, validUri);
        assertEquals(0, toolCalls.get());

        RecordingObserver timeoutObserver = new RecordingObserver();
        AtomicBoolean remoteStarted = new AtomicBoolean();
        AgentMcpHttpHandler timeoutHandler = remoteHandler(timeoutObserver, uri -> {
            remoteStarted.set(true);
            return Mono.never();
        }, Set.of("orders.item"));
        MockServerWebExchange timedOut = exchange("resources/read", validUri, toolCalls);
        timeoutHandler.handle(timedOut, config("orders.item", 400), traffic("remote-timeout"), 1).block(WAIT);
        await().atMost(WAIT).until(() -> timeoutObserver.terminals.size() == 1);
        assertEquals(504, timedOut.getResponse().getStatusCode().value());
        assertTrue(remoteStarted.get());
        assertEquals(1, timeoutObserver.attempts.size());
        assertEquals(1, timeoutObserver.terminals.size());
        assertEventSanitized(timeoutObserver.attempts.get(0), "resources/read", Outcome.TIMEOUT, validUri);
        assertEventSanitized(timeoutObserver.terminals.get(0), "resources/read", Outcome.TIMEOUT, validUri);
        assertEquals(0, toolCalls.get());

        RecordingObserver cancelObserver = new RecordingObserver();
        AtomicBoolean cancelled = new AtomicBoolean();
        AgentMcpHttpHandler cancelHandler = remoteHandler(cancelObserver,
                uri -> Mono.<ObjectNode>never().doOnCancel(() -> cancelled.set(true)), Set.of("orders.item"));
        var subscription = cancelHandler.handle(exchange("resources/read", validUri, toolCalls), config("orders.item", 5000),
                traffic("remote-cancel"), 1).subscribe();
        subscription.dispose();
        assertTrue(cancelled.get());
        assertEquals(1, cancelObserver.attempts.size());
        assertEquals(1, cancelObserver.terminals.size());
        assertEventSanitized(cancelObserver.attempts.get(0), "resources/read", Outcome.CANCELLED, validUri);
        assertEventSanitized(cancelObserver.terminals.get(0), "resources/read", Outcome.CANCELLED, validUri);
        assertEquals(0, toolCalls.get());

        // Denied remote read and non-canonical template expansion both fail without recording attempts.
        RecordingObserver deniedObserver = new RecordingObserver();
        AtomicInteger upstreamReads = new AtomicInteger();
        AgentMcpHttpHandler deniedHandler = remoteHandler(deniedObserver, uri -> {
            upstreamReads.incrementAndGet();
            return Mono.just(remoteContents(uri, SECRET_BODY));
        }, Set.of());
        MockServerWebExchange denied = exchange("resources/read", validUri, toolCalls);
        deniedHandler.handle(denied, config("orders.item", 2000), traffic("remote-denied"), 1).block(WAIT);
        assertEquals(403, denied.getResponse().getStatusCode().value());
        assertEquals(0, upstreamReads.get());
        assertEquals(0, deniedObserver.attempts.size());
        assertEquals(1, deniedObserver.terminals.size());

        RecordingObserver invalidObserver = new RecordingObserver();
        AgentMcpHttpHandler invalidHandler = remoteHandler(invalidObserver, uri -> {
            upstreamReads.incrementAndGet();
            return Mono.just(remoteContents(uri, SECRET_BODY));
        }, Set.of("orders.item"));
        String nonCanonicalTemplateUri = AgentResourceNamespace.expose("orders", REMOTE_TEMPLATE, true).replace("{id}", "bad space");
        MockServerWebExchange invalid = exchange("resources/read", nonCanonicalTemplateUri, toolCalls);
        invalidHandler.handle(invalid, config("orders.item", 2000), traffic("remote-invalid"), 1).block(WAIT);
        assertEquals(0, upstreamReads.get());
        assertEquals(0, invalidObserver.attempts.size());
        assertEquals(1, invalidObserver.terminals.size());
        assertEquals(0, toolCalls.get());
    }

    @Test
    void twoArgCompatibilityDefaultDoesNotFalselyRecordAttempt() {
        RecordingObserver observer = new RecordingObserver();
        AtomicInteger toolCalls = new AtomicInteger();
        String uri = AgentResourceNamespace.expose("orders", "orders://item/42", false);
        ObjectNode metadata = mapper.createObjectNode().put("name", "orders.item").put("uri", uri);
        AgentMcpRemoteCatalog.Snapshot legacyOnlySnapshot = new AgentMcpRemoteCatalog.Snapshot() {
            @Override
            public Map<String, ObjectNode> definitions() {
                return Map.of();
            }

            @Override
            public Map<String, ObjectNode> resourceDefinitions() {
                return Map.of("orders.item", metadata);
            }

            @Override
            public Mono<ObjectNode> readResource(final String requested, final AgentMcpExecutionContext context) {
                return Mono.error(new SecurityException("Resource is not available"));
            }

            @Override
            public Mono<ObjectNode> invoke(final String name, final JsonObject arguments, final AgentMcpExecutionContext context) {
                return Mono.empty();
            }
        };
        AgentMcpDispatcher dispatcher = new AgentMcpDispatcher(new AgentToolRegistry(List.of()), "server", "1",
                operation -> operation.apply(legacyOnlySnapshot), new AgentResourceRegistry(List.of()));
        AgentMcpHttpHandler handler = new AgentMcpHttpHandler(dispatcher,
                exchange -> Mono.just(new AgentMcpIdentity("tenant-a", "alice", Set.of(), Set.of(), Set.of("orders.item"))),
                null, observer);
        MockServerWebExchange response = exchange("resources/read", uri, toolCalls);
        handler.handle(response, config("orders.item", 2000), traffic("legacy-default"), 1).block(WAIT);
        assertEquals(403, response.getResponse().getStatusCode().value());
        assertEquals(0, observer.attempts.size());
        assertEquals(1, observer.terminals.size());
        assertEventSanitized(observer.terminals.get(0), "resources/read", Outcome.REJECTED, uri);
        assertEquals(0, toolCalls.get());
    }

    @Test
    void localAmbiguousInvalidAndProviderFailuresRecordAttemptsAccuratelyAndIsolateObserverErrors() {
        AtomicInteger toolCalls = new AtomicInteger();

        // Ambiguous match fails before starting either provider read -> 0 attempts.
        RecordingObserver ambiguousObserver = new RecordingObserver();
        AgentResourceRegistry ambiguousRegistry = new AgentResourceRegistry(List.of(
                localProvider("local.exact", "docs://items/1", false, input -> Mono.just(List.of(AgentResourceContent.text(input.getUri(), null, SECRET_BODY)))),
                localProvider("local.tmpl", "docs://items/{id}", true, input -> Mono.just(List.of(AgentResourceContent.text(input.getUri(), null, SECRET_BODY))))));
        AgentMcpHttpHandler ambiguousHandler = new AgentMcpHttpHandler(
                new AgentMcpDispatcher(new AgentToolRegistry(List.of()), "server", "1", null, ambiguousRegistry),
                exchange -> Mono.just(new AgentMcpIdentity("tenant-a", "alice", Set.of(), Set.of(), Set.of("local.exact", "local.tmpl"))),
                null, ambiguousObserver);
        AgentGatewayMcpConfig ambiguousConfig = AgentGatewayMcpConfig.parse(JsonParser.parseString(
                "{\"allowedResources\":[\"local.exact\",\"local.tmpl\"],\"timeoutMs\":2000,\"responseMode\":\"json\"}"), true);
        MockServerWebExchange ambiguous = exchange("resources/read", "docs://items/1", toolCalls);
        ambiguousHandler.handle(ambiguous, ambiguousConfig, traffic("local-ambiguous"), 1).block(WAIT);
        assertEquals(403, ambiguous.getResponse().getStatusCode().value());
        assertEquals(0, ambiguousObserver.attempts.size());
        assertEquals(1, ambiguousObserver.terminals.size());

        // Provider errors (Mono.error, Mono.empty, synchronous throw) happen after read starts -> 1 attempt.
        for (String kind : List.of("error", "empty", "sync")) {
            RecordingObserver errObserver = new RecordingObserver();
            AgentMcpHttpHandler errHandler = localHandler(errObserver, input -> switch (kind) {
                case "error" -> Mono.error(new IllegalStateException("boom"));
                case "empty" -> Mono.empty();
                default -> throw new IllegalStateException("sync-boom");
            }, Set.of("local.doc"));
            MockServerWebExchange failed = exchange("resources/read", LOCAL_URI, toolCalls);
            errHandler.handle(failed, config("local.doc", 2000), traffic("local-" + kind), 1).block(WAIT);
            assertEquals(500, failed.getResponse().getStatusCode().value());
            assertEquals(1, errObserver.attempts.size());
            assertEquals(1, errObserver.terminals.size());
            assertEventSanitized(errObserver.attempts.get(0), "resources/read", Outcome.SERVER_ERROR, LOCAL_URI);
            assertEventSanitized(errObserver.terminals.get(0), "resources/read", Outcome.SERVER_ERROR, LOCAL_URI);
        }

        // Invalid URI does not start local read -> 0 attempts.
        RecordingObserver invalidObserver = new RecordingObserver();
        AgentMcpHttpHandler invalidHandler = localHandler(invalidObserver,
                input -> Mono.just(List.of(AgentResourceContent.text(input.getUri(), null, SECRET_BODY))),
                Set.of("local.doc"));
        MockServerWebExchange invalid = exchange("resources/read", "not-a-uri", toolCalls);
        invalidHandler.handle(invalid, config("local.doc", 2000), traffic("local-invalid"), 1).block(WAIT);
        assertEquals(0, invalidObserver.attempts.size());
        assertEquals(1, invalidObserver.terminals.size());

        // Observer throwing inside recordAttempt must not prevent terminal record(event).
        AtomicInteger terminalCount = new AtomicInteger();
        AgentMcpTerminalObserver throwingAttemptObserver = new AgentMcpTerminalObserver() {
            @Override
            public void recordAttempt(final AgentMcpTerminalEvent event) {
                throw new IllegalStateException("observer-failure");
            }

            @Override
            public void record(final AgentMcpTerminalEvent event) {
                terminalCount.incrementAndGet();
            }
        };
        AgentMcpHttpHandler isolatedHandler = localHandler(throwingAttemptObserver,
                input -> Mono.just(List.of(AgentResourceContent.text(input.getUri(), "text/plain", SECRET_BODY))),
                Set.of("local.doc"));
        MockServerWebExchange ok = exchange("resources/read", LOCAL_URI, toolCalls);
        isolatedHandler.handle(ok, config("local.doc", 2000), traffic("observer-isolation"), 1).block(WAIT);
        assertEquals(200, ok.getResponse().getStatusCode().value());
        assertEquals(1, terminalCount.get());
        assertEquals(0, toolCalls.get());
    }

    private AgentMcpHttpHandler localHandler(final AgentMcpTerminalObserver observer,
                                             final Function<AgentResourceInvocation, Mono<List<AgentResourceContent>>> reads,
                                             final Set<String> grants) {
        AgentResourceProvider provider = localProvider("local.doc", LOCAL_URI, false, reads);
        AgentMcpDispatcher dispatcher = new AgentMcpDispatcher(new AgentToolRegistry(List.of()), "server", "1", null,
                new AgentResourceRegistry(List.of(provider)));
        return new AgentMcpHttpHandler(dispatcher, exchange -> Mono.just(new AgentMcpIdentity("tenant-a", "alice", Set.of(), Set.of(), grants)),
                null, observer);
    }

    private AgentResourceProvider localProvider(final String name, final String uri, final boolean template,
                                                final Function<AgentResourceInvocation, Mono<List<AgentResourceContent>>> reads) {
        return new AgentResourceProvider() {
            @Override
            public AgentResourceDefinition getDefinition() {
                return new AgentResourceDefinition(name, uri, "Local doc", "text/plain", template);
            }

            @Override
            public Mono<List<AgentResourceContent>> read(final AgentResourceInvocation invocation) {
                return reads.apply(invocation);
            }
        };
    }

    private AgentMcpHttpHandler remoteHandler(final RecordingObserver observer,
                                              final Function<String, Mono<ObjectNode>> reads,
                                              final Set<String> grants) {
        RemoteResourceDirectory.Target target = new RemoteResourceDirectory.Target("orders",
                cursor -> Mono.just(emptyPage("resources")),
                cursor -> {
                    ObjectNode page = emptyPage("resourceTemplates");
                    page.withArray("resourceTemplates").addObject().put("name", "item").put("uriTemplate", REMOTE_TEMPLATE);
                    return Mono.just(page);
                },
                reads);
        RemoteResourceDirectory directory = RemoteResourceDirectory.discover(List.of(target)).block(WAIT);
        AgentMcpRemoteCatalog.Snapshot snapshot = new AgentMcpRemoteCatalog.Snapshot() {
            @Override
            public Map<String, ObjectNode> definitions() {
                return Map.of();
            }

            @Override
            public Map<String, ObjectNode> resourceDefinitions() {
                return directory.definitions();
            }

            @Override
            public Mono<ObjectNode> readResource(final String uri, final AgentMcpExecutionContext context, final Runnable onAttempt) {
                return directory.read(uri, context.getAllowedResources(), onAttempt);
            }

            @Override
            public Mono<ObjectNode> invoke(final String name, final JsonObject arguments, final AgentMcpExecutionContext context) {
                return Mono.empty();
            }
        };
        AgentMcpRemoteCatalog catalog = operation -> operation.apply(snapshot);
        AgentMcpDispatcher dispatcher = new AgentMcpDispatcher(new AgentToolRegistry(List.of()), "server", "1", catalog,
                new AgentResourceRegistry(List.of()));
        return new AgentMcpHttpHandler(dispatcher, exchange -> Mono.just(new AgentMcpIdentity("tenant-a", "alice", Set.of(), Set.of(), grants)),
                null, observer);
    }

    private void assertEventSanitized(final AgentMcpTerminalEvent event, final String method, final Outcome outcome, final String uri) {
        assertEquals(method, event.getMethod());
        assertEquals(outcome, event.getOutcome());
        assertNull(event.getRequestedTool());
        String summary = String.join("|", String.valueOf(event.getRequestId()), String.valueOf(event.getSelectorId()),
                String.valueOf(event.getRuleId()), String.valueOf(event.getTenant()), String.valueOf(event.getSubject()),
                String.valueOf(event.getMethod()), String.valueOf(event.getRequestedTool()), String.valueOf(event.getProtocolVersion()));
        assertFalse(summary.contains(uri));
        assertFalse(summary.contains(SECRET_BODY));
        assertFalse(summary.contains(SECRET_TOKEN));
    }

    private AgentGatewayMcpConfig config(final String resource, final int timeoutMs) {
        return AgentGatewayMcpConfig.parse(JsonParser.parseString(
                "{\"allowedResources\":[\"" + resource + "\"],\"timeoutMs\":" + timeoutMs + ",\"responseMode\":\"json\"}"), true);
    }

    private AgentTrafficContext traffic(final String id) {
        return new AgentTrafficContext(id, "mcp", "selector", "rule");
    }

    private MockServerWebExchange exchange(final String method, final String uri, final AtomicInteger toolCalls) {
        var builder = MockServerHttpRequest.post("/agent").contentType(MediaType.APPLICATION_JSON)
                .header(HttpHeaders.ACCEPT, "application/json, text/event-stream")
                .header(HttpHeaders.AUTHORIZATION, "Bearer " + SECRET_TOKEN)
                .header("MCP-Protocol-Version", AgentMcpRequestParser.VERSION).header("Mcp-Method", method);
        if ("resources/read".equals(method)) {
            builder.header("Mcp-Name", uri);
        }
        ObjectNode request = mapper.createObjectNode().put("jsonrpc", "2.0").put("id", "rpc-1").put("method", method);
        ObjectNode params = request.putObject("params");
        if ("resources/read".equals(method)) {
            params.put("uri", uri);
        }
        params.putObject("_meta").put("io.modelcontextprotocol/protocolVersion", AgentMcpRequestParser.VERSION)
                .putObject("io.modelcontextprotocol/clientCapabilities");
        MockServerWebExchange exchange = MockServerWebExchange.from(builder.body(request.toString()));
        exchange.getAttributes().put(Constants.METRICS_AGENT_MCP_CALL,
                (AgentMcpCallObserver) (outcome, elapsed) -> toolCalls.incrementAndGet());
        return exchange;
    }

    private ObjectNode emptyPage(final String field) {
        ObjectNode node = mapper.createObjectNode();
        node.putArray(field);
        return node;
    }

    private ObjectNode remoteContents(final String uri, final String text) {
        ObjectNode node = mapper.createObjectNode();
        node.putArray("contents").addObject().put("uri", uri).put("text", text);
        return node;
    }

    private static final class RecordingObserver implements AgentMcpTerminalObserver {

        private final List<AgentMcpTerminalEvent> attempts = new CopyOnWriteArrayList<>();

        private final List<AgentMcpTerminalEvent> terminals = new CopyOnWriteArrayList<>();

        @Override
        public void recordAttempt(final AgentMcpTerminalEvent event) {
            attempts.add(event);
        }

        @Override
        public void record(final AgentMcpTerminalEvent event) {
            terminals.add(event);
        }
    }
}
