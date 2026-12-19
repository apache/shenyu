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

import com.fasterxml.jackson.core.JsonParser;
import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ObjectNode;
import io.modelcontextprotocol.common.McpTransportContext;
import io.modelcontextprotocol.spec.McpSchema;
import org.apache.shenyu.common.tracing.AgentTraceContext;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpRemoteCatalog;
import reactor.core.publisher.Mono;
import reactor.core.publisher.SignalType;
import reactor.core.publisher.Sinks;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.net.HttpURLConnection;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.ByteBuffer;
import java.nio.charset.CodingErrorAction;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.time.Instant;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CompletionException;
import java.util.concurrent.CompletionStage;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.Flow;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Bounded, fixed 2025-06-18 request/one-final-response adapter.
 * This is not a general MCP client: no GET stream/reconnect, notifications, MRTR or OAuth.
 * Uses SDK wire models, but intentionally does not enter its detached sendRequest path.
 */
public final class RequestScopedMcpClient implements RemoteMcpEndpoint {

    private static final String VERSION = "2025-06-18";

    private static final String SESSION_HEADER = "MCP-Session-Id";

    private static final ObjectMapper JSON = new ObjectMapper().enable(JsonParser.Feature.STRICT_DUPLICATE_DETECTION).enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS);

    private static final int MAX_IN_FLIGHT = 64;

    private static final Duration DEFAULT_SESSION_IDLE_TTL = Duration.ofMinutes(5);

    private static final int MAX_CLEANUP_ATTEMPTS = 2;

    private static final Duration CACHE_FOREVER = Duration.ofMillis(Long.MAX_VALUE);

    private final HttpClient http;

    private final URI endpoint;

    private final String name;

    private final int maxRequestBytes;

    private final int maxResponseBytes;

    private final String authorization;

    private final java.util.function.Consumer<Map<String, Object>> observer;

    private final String prefix = UUID.randomUUID().toString();

    private final AtomicLong sequence = new AtomicLong();

    private final AtomicInteger active = new AtomicInteger();

    private final Set<CompletableFuture<?>> inFlight = ConcurrentHashMap.newKeySet();

    private volatile String session;

    private volatile boolean closed;

    private final Object sessionLock = new Object();

    private final AtomicReference<Mono<McpSchema.InitializeResult>> handshake = new AtomicReference<>();

    // Guarded by sessionLock. Requests from an invalidated epoch may still be in flight.
    private long sessionEpoch;

    private int sessionUsers;

    private final Duration sessionIdleTtl;

    private volatile Instant lastUse;

    private volatile boolean handshakeReady;

    private String abandonedSession;

    // Keep one exhausted binding for shutdown without blocking the next idle cycle.
    private String exhaustedSession;

    private Mono<Void> abandonedCleanup;

    private int cleanupAttempts;

    private final AtomicInteger exhaustedCleanups = new AtomicInteger();

    private volatile java.util.function.BooleanSupplier recoveryAllowed = () -> true;

    // Concurrent shutdown subscribers share an attempt; a failed cleanup remains retryable.

    private final AtomicReference<Mono<Void>> shutdown = new AtomicReference<>();

    /**
     * Request Scoped Mcp Client.
     * @param binding trusted binding value
     * @param observer trusted observer value
     */
    public RequestScopedMcpClient(final RemoteServerBinding binding, final java.util.function.Consumer<Map<String, Object>> observer) {
        this(binding, observer, null);
    }

    RequestScopedMcpClient(final RemoteServerBinding binding, final java.util.function.Consumer<Map<String, Object>> observer, final javax.net.ssl.SSLContext testContext) {
        this(binding, observer, testContext, DEFAULT_SESSION_IDLE_TTL);
    }

    RequestScopedMcpClient(final RemoteServerBinding binding, final java.util.function.Consumer<Map<String, Object>> observer,
                           final javax.net.ssl.SSLContext testContext, final Duration sessionIdleTtl) {
        if (Objects.isNull(sessionIdleTtl) || sessionIdleTtl.isZero() || sessionIdleTtl.isNegative()) {
            throw new IllegalArgumentException("Session idle TTL");
        }
        HttpClient.Builder builder = HttpClient.newBuilder().version(HttpClient.Version.HTTP_1_1).proxy(RemoteTransportPolicy.directOnly())
                .followRedirects(HttpClient.Redirect.NEVER).connectTimeout(Duration.ofSeconds(2));
        if (Objects.nonNull(testContext)) {
            builder.sslContext(testContext);
        }
        http = builder.build();
        this.endpoint = binding.config().endpoint();
        this.name = binding.config().name();
        // Trusted, immutable budget snapshot captured at binding time; request metadata cannot change it.
        this.maxRequestBytes = binding.config().requestBytes();
        this.maxResponseBytes = binding.config().responseBytes();
        this.authorization = binding.authorization();
        this.observer = observer;
        this.sessionIdleTtl = sessionIdleTtl;
        handshake.set(createHandshake());
    }

    private Mono<McpSchema.InitializeResult> createHandshake() {
        Mono<McpSchema.InitializeResult> initialized = cacheHandshakeStage(Mono.defer(() -> recoveryAllowed.getAsBoolean()
                ? request("initialize", Map.of("protocolVersion", VERSION, "capabilities", Map.of(),
                "clientInfo", Map.of("name", "shenyu-agent-gateway", "version", "2.7.2-SNAPSHOT")), false)
                : Mono.error(new AgentMcpRemoteCatalog.CatalogUnavailableException()))
            .map(result -> {
                if (!VERSION.equals(result.path("protocolVersion").asText())) {
                    throw new IllegalArgumentException("Unsupported negotiated version");
                }
                return JSON.convertValue(result, McpSchema.InitializeResult.class);
            }));
        // A failed acknowledgement retries only that stage, retaining the allocated session.
        return cacheHandshakeStage(initialized
            .flatMap(result -> request("notifications/initialized", Map.of(), true).thenReturn(result))
            // Session handshake uses fixed service configuration, never the first Agent's context.
            .contextWrite(context -> context.delete(McpTransportContext.KEY).delete(AgentTraceContext.HEADERS_KEY))
            .doOnSuccess(ignored -> {
                synchronized (sessionLock) {
                    lastUse = Instant.now();
                    handshakeReady = true;
                }
            }));
    }

    private static <T> Mono<T> cacheHandshakeStage(final Mono<T> source) {
        // Only a later subscription retries a transient failure; never replay a business call.
        return source.cache(ignored -> CACHE_FOREVER,
                error -> error instanceof IOException || error instanceof TimeoutException
                        || error instanceof RetryableHandshakeHttpException ? Duration.ZERO : CACHE_FOREVER,
                () -> CACHE_FOREVER);
    }

    @Override
    public Mono<McpSchema.InitializeResult> initialize() {
        return Mono.defer(() -> {
            synchronized (sessionLock) {
                if (closed) {
                    return Mono.error(new IllegalStateException("Client closed"));
                }
                Mono<McpSchema.InitializeResult> current = handshake.get();
                if (Objects.nonNull(current)) {
                    return current;
                }
                Mono<McpSchema.InitializeResult> candidate = createHandshake();
                handshake.set(candidate);
                return candidate;
            }
        });
    }

    @Override
    public Mono<McpSchema.ListToolsResult> listTools(final String cursor) {
        return ready().then(
            Mono.defer(() ->
                request("tools/list", Objects.isNull(cursor) ? Map.of() : Map.of("cursor", cursor), false).map(result ->
                    JSON.convertValue(result, McpSchema.ListToolsResult.class)
                )
            )
        );
    }

    @Override
    public Mono<McpSchema.CallToolResult> callTool(final McpSchema.CallToolRequest request) {
        return callRaw(request).map(result -> JSON.convertValue(result, McpSchema.CallToolResult.class));
    }

    @Override
    public Mono<ObjectNode> listResources(final String cursor) {
        return ready().then(Mono.defer(() -> request("resources/list", Objects.isNull(cursor) ? Map.of() : Map.of("cursor", cursor), false)));
    }

    @Override
    public Mono<ObjectNode> listResourceTemplates(final String cursor) {
        return ready().then(Mono.defer(() -> request("resources/templates/list", Objects.isNull(cursor) ? Map.of() : Map.of("cursor", cursor), false)));
    }

    @Override
    public Mono<ObjectNode> readResource(final String uri) {
        return ready().then(Mono.defer(() -> request("resources/read", Map.of("uri", uri), false)));
    }

    /**
     * call Raw.
     * @param request trusted request value
     * @return operation result
     */
    public Mono<ObjectNode> callRaw(final McpSchema.CallToolRequest request) {
        // Defensive JSON snapshot at assembly; each subscription gets its own outbound id.
        ObjectNode snapshot = JSON.valueToTree(request);
        return ready().then(
            Mono.defer(() -> {
                RemoteTransportPolicy.callMetadata(snapshot);
                return request("tools/call", snapshot.deepCopy(), false).map(result -> {
                    RemoteTransportPolicy.resultMetadata(result);
                    return result;
                });
            })
        );
    }

    private Mono<Void> ready() {
        return Mono.deferContextual(context -> {
            McpTransportContext transport = context.getOrDefault(McpTransportContext.KEY, McpTransportContext.EMPTY);
            Instant deadline = transport.get("deadline") instanceof Instant value ? value : Instant.now().plusSeconds(4);
            Duration remaining = Duration.between(Instant.now(), deadline);
            if (remaining.isNegative() || remaining.isZero()) {
                return Mono.error(new TimeoutException("Deadline expired before session recovery"));
            }
            return prepareSession().timeout(remaining);
        });
    }

    private Mono<Void> prepareSession() {
        return Mono.defer(() -> {
            String abandoned;
            synchronized (sessionLock) {
                if (closed) {
                    return Mono.error(new IllegalStateException("Client closed"));
                }
                if (Objects.isNull(abandonedSession) && canReclaimSession()) {
                    abandonedSession = session;
                    abandonedCleanup = null;
                    cleanupAttempts = 0;
                    session = null;
                    handshake.set(null);
                    handshakeReady = false;
                    sessionEpoch++;
                }
                abandoned = abandonedSession;
                if (Objects.isNull(abandoned)) {
                    return handshakeReady ? Mono.empty() : initialize().then();
                }
            }
            return reclaimAbandonedSession(abandoned).onErrorResume(ignored -> Mono.empty())
                    .then(Mono.defer(() -> handshakeReady ? Mono.empty() : initialize().then()));
        });
    }

    private boolean canReclaimSession() {
        return Objects.nonNull(session) && handshakeReady && sessionUsers == 0 && idleTimeoutElapsed();
    }

    private boolean idleTimeoutElapsed() {
        Instant used = lastUse;
        return Objects.nonNull(used) && Duration.between(used, Instant.now()).compareTo(sessionIdleTtl) >= 0;
    }

    private SessionUse acquireSession(final boolean handshaking) {
        synchronized (sessionLock) {
            if (closed) {
                throw new IllegalStateException("Client closed");
            }
            // A concurrent expiry may have invalidated readiness before this request was admitted.
            if (!handshaking && !handshakeReady) {
                throw new AgentMcpRemoteCatalog.CatalogUnavailableException();
            }
            if (active.incrementAndGet() > MAX_IN_FLIGHT) {
                active.decrementAndGet();
                throw new IllegalStateException("Client concurrency limit");
            }
            SessionUse used = new SessionUse(session, sessionEpoch);
            if (Objects.nonNull(used.id())) {
                sessionUsers++;
            }
            return used;
        }
    }

    private void releaseSession(final SessionUse used) {
        synchronized (sessionLock) {
            if (Objects.nonNull(used.id()) && used.epoch() == sessionEpoch) {
                sessionUsers--;
            }
        }
        active.decrementAndGet();
    }

    private Mono<ObjectNode> request(final String method, final Object params, final boolean notification) {
        return Mono.deferContextual(context -> {
            String id = prefix + "-" + sequence.incrementAndGet();
            ObjectNode message = JSON.createObjectNode().put("jsonrpc", "2.0").put("method", method);
            if (!notification) {
                message.put("id", id);
            }
            message.set("params", JSON.valueToTree(params));
            McpTransportContext transportContext = context.getOrDefault(McpTransportContext.KEY, McpTransportContext.EMPTY);
            Instant deadline = transportContext.get("deadline") instanceof Instant value ? value : Instant.now().plusSeconds(4);
            Duration budget = Duration.between(Instant.now(), deadline);
            if (budget.isNegative() || budget.isZero()) {
                return Mono.error(new TimeoutException("Deadline expired before upstream side effect"));
            }
            byte[] requestBytes = message.toString().getBytes(StandardCharsets.UTF_8);
            // Counted on the serialized UTF-8 wire bytes, before any HTTP framing is added.
            if (requestBytes.length > maxRequestBytes) {
                return Mono.error(new IllegalArgumentException("Request byte limit"));
            }
            HttpRequest.Builder builder = HttpRequest.newBuilder(endpoint)
                .timeout(budget)
                .header("Content-Type", "application/json")
                .header("Accept", "application/json, text/event-stream")
                .header("Authorization", authorization)
                .header("MCP-Protocol-Version", VERSION)
                .POST(HttpRequest.BodyPublishers.ofByteArray(requestBytes));
            // A shared handshake, directory refresh or session cleanup never belongs to an Agent call.
            if ("tools/call".equals(method)) {
                AgentTraceContext.headers(transportContext.get(AgentTraceContext.HEADERS_KEY)).forEach(builder::setHeader);
            }
            boolean handshaking = "initialize".equals(method) || "notifications/initialized".equals(method);
            SessionUse used = acquireSession(handshaking);
            var owned = new AtomicReference<CompletableFuture<HttpResponse<byte[]>>>();
            return Mono.defer(() -> send(builder, method, handshaking, used, owned))
                .timeout(budget)
                .map(response -> decodeResponse(response, method, id, notification, used))
                .doFinally(ignored -> {
                    CompletableFuture<?> future = owned.get();
                    if (Objects.nonNull(future)) {
                        future.cancel(true);
                        inFlight.remove(future);
                    }
                    releaseSession(used);
                });
        });
    }

    /**
     * Select the response body subscriber from headers only, so a rejected body is never read.
     *
     * <p>{@code HttpClient} does not inflate, so a compressed or unknown transfer encoding is
     * refused from the headers alone. Every {@code Content-Encoding} header value and every
     * comma-separated token inside it is inspected, so {@code identity, gzip} - or a second
     * {@code Content-Encoding} header - is refused as well.
     *
     * @param info upstream response metadata available before the body
     * @param limit configured remote response byte budget
     * @return bounded body subscriber, or one which cancels the upstream body immediately
     */
    static HttpResponse.BodySubscriber<byte[]> responseBody(final HttpResponse.ResponseInfo info, final int limit) {
        if (hasNonIdentityEncoding(info.headers().allValues("Content-Encoding"))) {
            // Compressed or unknown transfer encodings are refused instead of inflated or silently retried.
            return BoundedBody.rejecting("Unsupported upstream content encoding");
        }
        long declared = info.headers().firstValueAsLong("Content-Length").orElse(-1L);
        if (declared > limit) {
            // Declared length already exceeds the budget: reject before any payload byte is retained.
            return BoundedBody.rejecting("Response byte limit");
        }
        return new BoundedBody(limit);
    }

    /**
     * Whether any declared content encoding is something other than absent/{@code identity}.
     *
     * @param values every {@code Content-Encoding} header value, in order
     * @return true when the body must not be read
     */
    private static boolean hasNonIdentityEncoding(final List<String> values) {
        for (String value : values) {
            for (String token : value.split(",")) {
                String encoding = token.trim();
                if (!encoding.isEmpty() && !"identity".equalsIgnoreCase(encoding)) {
                    return true;
                }
            }
        }
        return false;
    }

    private Mono<HttpResponse<byte[]>> send(final HttpRequest.Builder builder, final String method, final boolean handshaking,
                                            final SessionUse used, final AtomicReference<CompletableFuture<HttpResponse<byte[]>>> owned) {
        if (handshaking && !recoveryAllowed.getAsBoolean()) {
            return Mono.error(new AgentMcpRemoteCatalog.CatalogUnavailableException());
        }
        if (Objects.nonNull(used.id()) && !"initialize".equals(method)) {
            builder.header(SESSION_HEADER, used.id());
        }
        // The subscriber is selected from the configured budget, so an oversized or encoded body is
        // refused before any payload byte is retained.
        CompletableFuture<HttpResponse<byte[]>> future = http.sendAsync(builder.build(), info -> responseBody(info, maxResponseBytes));
        owned.set(future);
        inFlight.add(future);
        if (closed) {
            future.cancel(true);
        }
        return requestSignal(future);
    }

    private ObjectNode decodeResponse(final HttpResponse<byte[]> response, final String method, final String id,
                                      final boolean notification, final SessionUse used) {
        observer.accept(Map.of("event", "http-response", "server", name, "method", method, "id", id,
                "status", response.statusCode(), "contentType", response.headers().firstValue("Content-Type").orElse(""), "bytes", response.body().length));
        if (response.statusCode() < 200 || response.statusCode() >= 300) {
            if (response.statusCode() == HttpURLConnection.HTTP_NOT_FOUND && Objects.nonNull(used.id())) {
                invalidateSession(used.id(), used.epoch());
                throw new RemoteSessionExpiredException();
            }
            if (("initialize".equals(method) || "notifications/initialized".equals(method))
                    && (response.statusCode() == 408 || response.statusCode() == 425 || response.statusCode() == 429 || response.statusCode() >= 500)) {
                throw new RetryableHandshakeHttpException(response.statusCode());
            }
            throw new IllegalStateException("Upstream HTTP " + response.statusCode());
        }
        if ("initialize".equals(method)) {
            String initialized = RemoteTransportPolicy.session(response.headers().allValues(SESSION_HEADER));
            synchronized (sessionLock) {
                session = initialized;
                sessionEpoch++;
                // DELETE only carries the ID, so a retry cannot distinguish a reissued binding.
                if (Objects.nonNull(initialized) && initialized.equals(abandonedSession)) {
                    abandonedSession = null;
                    abandonedCleanup = null;
                }
            }
        }
        if (notification) {
            if (response.statusCode() != 202 || response.body().length != 0) {
                throw new IllegalArgumentException("Invalid notification acknowledgement");
            }
            return JSON.createObjectNode();
        }
        String contentType = response.headers().firstValue("Content-Type").orElse("").split(";")[0].trim();
        ObjectNode envelope = decode(response.body(), contentType);
        if (!"2.0".equals(envelope.path("jsonrpc").asText()) || !id.equals(envelope.path("id").asText())) {
            throw new IllegalArgumentException("Mismatched protocol response id");
        }
        if (envelope.has("error")) {
            throw new IllegalStateException("Upstream JSON-RPC error");
        }
        if (!envelope.path("result").isObject()) {
            throw new IllegalArgumentException("Invalid result shape");
        }
        synchronized (sessionLock) {
            if (used.epoch() == sessionEpoch) {
                lastUse = Instant.now();
            }
        }
        return ((ObjectNode) envelope.get("result")).deepCopy();
    }

    private static ObjectNode decode(final byte[] bytes, final String contentType) {
        try {
            String text = StandardCharsets.UTF_8.newDecoder()
                .onMalformedInput(CodingErrorAction.REPORT)
                .onUnmappableCharacter(CodingErrorAction.REPORT)
                .decode(ByteBuffer.wrap(bytes))
                .toString();
            if ("text/event-stream".equals(contentType)) {
                String[] blocks = text.replace("\r\n", "\n").split("\n\n");
                String data = null;
                for (String block : blocks) {
                    StringBuilder candidate = new StringBuilder();
                    for (String line : block.split("\n")) {
                        if (line.startsWith("data:")) {
                            String value = line.substring(5);
                            if (value.startsWith(" ")) {
                                value = value.substring(1);
                            }
                            if (candidate.length() > 0) {
                                candidate.append('\n');
                            }
                            candidate.append(value);
                        }
                    }
                    if (candidate.length() > 0) {
                        if (Objects.nonNull(data)) {
                            throw new IllegalArgumentException("Only one final response supported");
                        }
                        data = candidate.toString();
                    }
                }
                if (Objects.isNull(data)) {
                    throw new IllegalArgumentException("Missing final SSE response");
                }
                text = data;
            } else if (!"application/json".equals(contentType)) {
                throw new IllegalArgumentException("Unsupported upstream content type");
            }
            JsonNode result = JSON.readTree(text);
            if (!result.isObject()) {
                throw new IllegalArgumentException("Invalid envelope");
            }
            return (ObjectNode) result;
        } catch (Exception e) {
            throw new IllegalArgumentException("Invalid upstream response");
        }
    }

    private Mono<Void> reclaimAbandonedSession(final String expired) {
        return Mono.defer(() -> {
            Mono<Void> cleanup;
            synchronized (sessionLock) {
                if (!Objects.equals(abandonedSession, expired)) {
                    return Mono.empty();
                }
                cleanup = abandonedCleanup;
                if (Objects.isNull(cleanup)) {
                    // Do not retry the old DELETE until the replacement handshake has identified its session.
                    if (cleanupAttempts >= MAX_CLEANUP_ATTEMPTS || cleanupAttempts > 0 && !handshakeReady) {
                        return Mono.empty();
                    }
                    cleanupAttempts++;
                    AtomicReference<Mono<Void>> created = new AtomicReference<>();
                    cleanup = discardSession(expired)
                        .doOnError(ignored -> {
                            synchronized (sessionLock) {
                                if (Objects.equals(abandonedSession, expired) && abandonedCleanup == created.get()) {
                                    abandonedCleanup = null;
                                    if (cleanupAttempts == MAX_CLEANUP_ATTEMPTS) {
                                        exhaustedSession = expired;
                                        abandonedSession = null;
                                        exhaustedCleanups.incrementAndGet();
                                    }
                                }
                            }
                        })
                        .cache();
                    created.set(cleanup);
                    abandonedCleanup = cleanup;
                }
            }
            Mono<Void> attempt = cleanup;
            return attempt.then(Mono.defer(() -> {
                synchronized (sessionLock) {
                    if (abandonedCleanup == attempt) {
                        abandonedSession = null;
                        abandonedCleanup = null;
                    }
                }
                return Mono.empty();
            }));
        });
    }

    private void invalidateSession(final String expired, final long expiredEpoch) {
        synchronized (sessionLock) {
            if (!Objects.equals(session, expired) || sessionEpoch != expiredEpoch) {
                return;
            }
            session = null;
            sessionUsers = 0;
            handshake.set(null);
            handshakeReady = false;
            sessionEpoch++;
        }
    }

    private Mono<Void> discardSession(final String expired) {
        HttpRequest request = HttpRequest.newBuilder(endpoint)
            .timeout(Duration.ofSeconds(2))
            .header(SESSION_HEADER, expired)
            .header("Authorization", authorization)
            .header("MCP-Protocol-Version", VERSION)
            .DELETE()
            .build();
        return Mono.defer(() -> {
            var future = http.sendAsync(request, HttpResponse.BodyHandlers.discarding());
            return requestSignal(future).doFinally(ignored -> future.cancel(true));
        })
            .timeout(Duration.ofSeconds(2))
            .flatMap(response -> response.statusCode() == 404 || response.statusCode() >= 200 && response.statusCode() < 300
                    ? Mono.<Void>empty()
                    : Mono.error(new IllegalStateException("Idle session cleanup HTTP " + response.statusCode())));
    }

    @Override
    public int pending() {
        return active.get();
    }

    @Override
    public Mono<Void> closeGracefully() {
        return Mono.defer(() -> {
            synchronized (sessionLock) {
                Mono<Void> current = shutdown.get();
                if (Objects.isNull(current)) {
                    AtomicReference<Mono<Void>> created = new AtomicReference<>();
                    current = Mono.defer(this::terminate).doOnError(ignored -> shutdown.compareAndSet(created.get(), null)).cache();
                    created.set(current);
                    shutdown.set(current);
                }
                return current;
            }
        });
    }

    @Override
    public void recoveryGuard(final java.util.function.BooleanSupplier valid) {
        recoveryAllowed = Objects.requireNonNull(valid, "recovery validity");
    }

    /**
     * Count stale sessions that exhausted the per-operation cleanup budget.
     * @return bounded cleanup exhaustion count
     */
    public int exhaustedCleanupCount() {
        return exhaustedCleanups.get();
    }

    String currentSessionForTest() {
        return session;
    }

    void invalidateSessionForTest(final String expired, final long expiredEpoch) {
        invalidateSession(expired, expiredEpoch);
    }

    boolean handshakeReadyForTest() {
        return handshakeReady;
    }

    boolean sessionInitializedForTest() {
        return Objects.nonNull(session);
    }

    boolean sessionIdleForTest() {
        return idleTimeoutElapsed();
    }

    private Mono<Void> terminate() {
        closed = true;
        synchronized (sessionLock) {
            handshake.set(null);
        }
        // Whole-client close is shutdown only, never the individual request cancellation path.
        for (CompletableFuture<?> future : inFlight) {
            future.cancel(true);
        }
        String currentSession;
        String abandoned;
        String exhausted;
        synchronized (sessionLock) {
            currentSession = session;
            abandoned = abandonedSession;
            exhausted = exhaustedSession;
        }
        return Mono.whenDelayError(cleanupOnShutdown(currentSession),
                Objects.equals(abandoned, currentSession) ? Mono.empty() : cleanupOnShutdown(abandoned),
                Objects.equals(exhausted, currentSession) || Objects.equals(exhausted, abandoned) ? Mono.empty() : cleanupOnShutdown(exhausted));
    }

    private Mono<Void> cleanupOnShutdown(final String binding) {
        if (Objects.isNull(binding)) {
            return Mono.empty();
        }
        return discardSession(binding).doOnSuccess(ignored -> {
            synchronized (sessionLock) {
                if (Objects.equals(session, binding)) {
                    session = null;
                }
                if (Objects.equals(abandonedSession, binding)) {
                    abandonedSession = null;
                    abandonedCleanup = null;
                }
                if (Objects.equals(exhaustedSession, binding)) {
                    exhaustedSession = null;
                }
            }
        });
    }

    static <T> Mono<T> requestSignal(final CompletableFuture<T> request) {
        Sinks.One<T> signal = Sinks.one();
        request.whenComplete((response, error) -> {
            Throwable failure = error;
            while (failure instanceof CompletionException && Objects.nonNull(failure.getCause())) {
                failure = failure.getCause();
            }
            if (Objects.nonNull(failure)) {
                // Retain active errors, but a detached request has no subscriber to receive late failures.
                signal.tryEmitError(failure);
            } else {
                signal.tryEmitValue(response);
            }
        });
        return signal.asMono().doFinally(type -> {
            if (type == SignalType.CANCEL) {
                request.cancel(true);
            }
        });
    }

    private record SessionUse(String id, long epoch) { }

    private static final class RetryableHandshakeHttpException extends IllegalStateException {

        private static final long serialVersionUID = 1L;

        private RetryableHandshakeHttpException(final int status) {
            super("Upstream HTTP " + status);
        }
    }

    private static final class BoundedBody implements HttpResponse.BodySubscriber<byte[]> {

        private final int limit;

        private final String rejection;

        private final ByteArrayOutputStream bytes = new ByteArrayOutputStream();

        private final CompletableFuture<byte[]> result = new CompletableFuture<>();

        private Flow.Subscription subscription;

        private BoundedBody(final int limit) {
            this(limit, null);
        }

        private BoundedBody(final int limit, final String rejection) {
            this.limit = limit;
            this.rejection = rejection;
        }

        private static BoundedBody rejecting(final String reason) {
            return new BoundedBody(0, reason);
        }

        @Override
        public CompletionStage<byte[]> getBody() {
            return result;
        }

        @Override
        public void onSubscribe(final Flow.Subscription value) {
            subscription = value;
            if (Objects.nonNull(rejection)) {
                // Release the upstream body without requesting a single part.
                value.cancel();
                result.completeExceptionally(new IllegalArgumentException(rejection));
                return;
            }
            value.request(1);
        }

        @Override
        public void onNext(final List<ByteBuffer> parts) {
            long incoming = parts.stream().mapToLong(ByteBuffer::remaining).sum();
            if (incoming > limit - bytes.size()) {
                // Stop at the bound during receipt: no growth beyond the configured budget.
                subscription.cancel();
                result.completeExceptionally(new IllegalArgumentException("Response byte limit"));
                return;
            }
            for (ByteBuffer part : parts) {
                byte[] chunk = new byte[part.remaining()];
                part.get(chunk);
                bytes.writeBytes(chunk);
            }
            subscription.request(1);
        }

        @Override
        public void onError(final Throwable error) {
            result.completeExceptionally(error);
        }

        @Override
        public void onComplete() {
            result.complete(bytes.toByteArray());
        }
    }
}
