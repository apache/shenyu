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

package org.apache.shenyu.plugin.ai.proxy.enhanced.cache;

import com.fasterxml.jackson.core.JsonParser;
import com.fasterxml.jackson.core.JsonToken;
import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ArrayNode;
import com.fasterxml.jackson.databind.node.ObjectNode;
import com.github.benmanes.caffeine.cache.Cache;
import com.github.benmanes.caffeine.cache.Caffeine;
import com.github.benmanes.caffeine.cache.Ticker;
import org.apache.shenyu.common.ai.AiPromptRequestFacts;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.semantic.AiSemanticFailureMode;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.semantic.AiSemanticRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.semantic.AiSemanticResponseCache;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.time.Duration;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.LongAdder;
import java.util.function.Function;

/**
 * Local, bounded exact cache for explicitly authorized native text Chat requests.
 * It never subscribes to a body itself or turns a failed consumer into another attempt.
 */
public final class AiExactResponseCache {

    private static final ObjectMapper MAPPER = new ObjectMapper().enable(JsonParser.Feature.STRICT_DUPLICATE_DETECTION)
            .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS);

    private static final Set<String> REQUEST_FIELDS = Set.of("messages", "model", "stream", "max_tokens", "max_completion_tokens", "temperature", "top_p",
            "presence_penalty", "frequency_penalty", "stop", "seed", "n", "logit_bias");

    private static final Set<String> ROLES = Set.of("system", "user", "assistant");

    private static final Set<String> UNSUPPORTED_HEADERS = Set.of("set-cookie", "set-cookie2", "vary", "content-encoding", "content-range", "www-authenticate", "proxy-authenticate");

    private static final Set<String> REPLAY_HEADERS = Set.of("content-type", "content-language");

    private static final int MAX_DEPTH = 32;

    private static final int ENTRY_OVERHEAD = 256;

    private static final int MAX_SCOPE_VALUE_LENGTH = 256;

    private final AiResponseCacheProperties properties;

    private final Cache<String, Entry> cache;

    private final AtomicInteger fills = new AtomicInteger();

    private final AtomicLong generation = new AtomicLong();

    private final LongAdder hits = new LongAdder();

    private final LongAdder misses = new LongAdder();

    private final LongAdder bypasses = new LongAdder();

    private final LongAdder writes = new LongAdder();

    private final LongAdder semanticHits = new LongAdder();

    private final LongAdder semanticLookupFailures = new LongAdder();

    private final LongAdder semanticWrites = new LongAdder();

    private final AiSemanticResponseCache semanticCache;

    /**
     * Create a cache using the system monotonic clock.
     *
     * @param properties bounded cache configuration
     */
    public AiExactResponseCache(final AiResponseCacheProperties properties) {
        this(properties, Ticker.systemTicker(), null);
    }

    /**
     * Create a cache with an optional semantic lookup adapter.
     *
     * @param properties bounded cache configuration
     * @param semanticCache semantic lookup adapter, or null for exact matching only
     */
    public AiExactResponseCache(final AiResponseCacheProperties properties, final AiSemanticResponseCache semanticCache) {
        this(properties, Ticker.systemTicker(), semanticCache);
    }

    AiExactResponseCache(final AiResponseCacheProperties properties, final Ticker ticker) {
        this(properties, ticker, null);
    }

    AiExactResponseCache(final AiResponseCacheProperties properties, final Ticker ticker,
                         final AiSemanticResponseCache semanticCache) {
        this.properties = Objects.requireNonNull(properties);
        this.semanticCache = semanticCache;
        cache = Caffeine.newBuilder().maximumWeight(properties.getMaxWeightBytes())
                .weigher((final String key, final Entry entry) -> entry.weight())
                .expireAfterWrite(Duration.ofSeconds(properties.getTtlSeconds())).ticker(ticker).build();
    }

    /**
     * Execute against the cache after authentication, routing and request preparation.
     *
     * @param request prepared cache request and independently verified identity
     * @param consumer downstream response writer
     * @param upstream original transport operation accepting a response writer
     * @return lazy response completion
     */
    public Mono<Void> execute(final CacheRequest request,
                              final Function<AiUpstreamResponse, Mono<Void>> consumer,
                              final Function<Function<AiUpstreamResponse, Mono<Void>>, Mono<Void>> upstream) {
        return Mono.deferContextual(context -> {
            final long epoch = generation.get();
            Object scope = context.getOrDefault(AiResponseCacheScope.REACTOR_KEY, null);
            if (!properties.isEnabled() || !request.eligible()
                    || !(scope instanceof AiResponseCacheScope)) {
                return bypass(consumer, upstream);
            }
            String key;
            Entry entry;
            try {
                key = key(request, (AiResponseCacheScope) scope);
                if (Objects.isNull(key)) {
                    return bypass(consumer, upstream);
                }
                entry = cache.getIfPresent(key);
            } catch (Exception ignored) {
                return bypass(consumer, upstream);
            }
            if (Objects.nonNull(entry)) {
                hits.increment();
                return Mono.defer(() -> consumer.apply(entry.replay()));
            }
            misses.increment();
            final AiResponseCacheScope verifiedScope = (AiResponseCacheScope) scope;
            final FillKey fillKey = new FillKey(request, key, verifiedScope, epoch);
            if (Objects.nonNull(semanticCache)) {
                return semanticLookup(fillKey)
                        .flatMap(cached -> Mono.defer(() -> consumer.apply(cached.replay())).thenReturn(Boolean.TRUE))
                        .switchIfEmpty(Mono.defer(() -> fill(fillKey, consumer, upstream).thenReturn(Boolean.FALSE)))
                        .then();
            }
            return fill(fillKey, consumer, upstream);
        });
    }

    /**
     * Invalidate entries and prevent active fills from republishing an older generation.
     */
    public synchronized void invalidateAll() {
        generation.incrementAndGet();
        cache.invalidateAll();
    }

    /**
     * Get aggregate counters, without request identity or provider usage accounting.
     *
     * @return current non-transactional counter snapshot
     */
    public Snapshot stats() {
        return new Snapshot(hits.sum(), misses.sum(), bypasses.sum(), writes.sum());
    }

    /**
     * Get counters that separate semantic reuse from exact hits and lookup failures.
     *
     * @return current non-transactional semantic counter snapshot
     */
    public SemanticSnapshot semanticStats() {
        return new SemanticSnapshot(semanticHits.sum(), semanticLookupFailures.sum(), semanticWrites.sum());
    }

    private Mono<Entry> semanticLookup(final FillKey fillKey) {
        return semanticCache.lookup(fillKey.scope(), semanticRequest(fillKey.request()))
                .flatMap(optionalKey -> Mono.justOrEmpty(optionalKey.map(cache::getIfPresent).orElse(null)))
                .doOnNext(entry -> semanticHits.increment())
                .onErrorResume(error -> {
                    semanticLookupFailures.increment();
                    return semanticCache.failureMode() == AiSemanticFailureMode.FAIL_REQUEST
                            ? Mono.error(error) : Mono.empty();
                });
    }

    private Mono<Void> fill(final FillKey fillKey,
                            final Function<AiUpstreamResponse, Mono<Void>> consumer,
                            final Function<Function<AiUpstreamResponse, Mono<Void>>, Mono<Void>> upstream) {
        if (!acquire()) {
            return bypass(consumer, upstream);
        }
        Fill fill = new Fill(fillKey.key(), fillKey.epoch());
        return Mono.defer(() -> upstream.apply(response -> fill.consume(response, consumer)))
                .doOnSuccess(ignored -> {
                    if (fill.publish()) {
                        recordSemantic(fillKey);
                    }
                })
                .doFinally(ignored -> {
                    fill.clear();
                    fills.decrementAndGet();
                });
    }

    private void recordSemantic(final FillKey fillKey) {
        if (Objects.nonNull(semanticCache)) {
            semanticWrites.increment();
            try {
                semanticCache.record(fillKey.scope(), semanticRequest(fillKey.request()), fillKey.key());
            } catch (RuntimeException ignored) {
                // Indexing must never change a successful delivery.
            }
        }
    }

    private AiSemanticRequest semanticRequest(final CacheRequest request) {
        return new AiSemanticRequest(request.keySource().originalBody(),
                request.keySource().preparedRequest(), request.identity().provider(),
                request.identity().clientProtocol(), request.identity().targetProtocol(), request.prompt());
    }

    private Mono<Void> bypass(final Function<AiUpstreamResponse, Mono<Void>> consumer,
                              final Function<Function<AiUpstreamResponse, Mono<Void>>, Mono<Void>> upstream) {
        bypasses.increment();
        return Mono.defer(() -> upstream.apply(consumer));
    }

    private boolean acquire() {
        int current = fills.get();
        while (current < properties.getMaxConcurrentFills()) {
            if (fills.compareAndSet(current, current + 1)) {
                return true;
            }
            current = fills.get();
        }
        return false;
    }

    private String key(final CacheRequest cacheRequest, final AiResponseCacheScope scope) throws IOException, NoSuchAlgorithmException {
        final String original = cacheRequest.keySource().originalBody();
        final AiUpstreamRequest request = cacheRequest.keySource().preparedRequest();
        ArrayNode key = isolationKey(scope, cacheRequest.prompt());
        if (Objects.isNull(key) || !eligibleRequest(original, request)) {
            return null;
        }
        byte[] originalBytes = original.getBytes(StandardCharsets.UTF_8);
        if (originalBytes.length > properties.getMaxRequestBytes()) {
            return null;
        }
        JsonNode originalJson = parse(originalBytes);
        JsonNode effectiveJson = parse(request.getBody());
        if (!textRequest(originalJson, false) || !textRequest(effectiveJson, true)) {
            return null;
        }
        Map<String, List<String>> headers = normalizedHeaders(request.getHeaders());
        if (headerWeight(headers) > properties.getMaxRequestBytes()) {
            return null;
        }
        key.add(canonical(originalJson)).add(canonical(effectiveJson)).add(cacheRequest.identity().provider())
                .add(cacheRequest.identity().clientProtocol()).add(cacheRequest.identity().targetProtocol())
                .add(request.getUri().toString()).add(request.getMethod()).add(MAPPER.valueToTree(headers));
        // Only this digest enters the store: prompts, credentials and identity are not retained as keys.
        return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(MAPPER.writeValueAsBytes(key)));
    }

    private ArrayNode isolationKey(final AiResponseCacheScope scope, final AiPromptRequestFacts prompt) {
        String[] isolation = {scope.tenant(), scope.subject(), scope.accessScope(), scope.policyRevision(), scope.promptVersion(), scope.selectorId(), scope.ruleId()};
        ArrayNode key = MAPPER.createArrayNode();
        for (String value : isolation) {
            if (Objects.isNull(value) || value.isBlank() || value.length() > MAX_SCOPE_VALUE_LENGTH) {
                return null;
            }
            key.add(value);
        }
        if (Objects.nonNull(prompt)) {
            if (!scope.tenant().equals(prompt.tenant())) {
                return null;
            }
            key.addArray().add(prompt.namespaceId()).add(prompt.revision().promptId())
                    .add(prompt.revision().promptVersion()).add(prompt.revision().digest());
        }
        return key;
    }

    private boolean eligibleRequest(final String original, final AiUpstreamRequest request) {
        return Objects.nonNull(original) && original.length() <= properties.getMaxRequestBytes()
                && Objects.nonNull(request) && eligiblePreparedRequest(request);
    }

    private boolean eligiblePreparedRequest(final AiUpstreamRequest request) {
        return Objects.nonNull(request.getBody()) && request.getBody().length <= properties.getMaxRequestBytes()
                && Objects.nonNull(request.getUri()) && "POST".equalsIgnoreCase(request.getMethod());
    }

    private JsonNode parse(final byte[] bytes) throws IOException {
        // Bound nesting before constructing a tree or recursively canonicalizing it.
        try (JsonParser parser = MAPPER.createParser(bytes)) {
            int depth = 0;
            JsonToken token;
            while (Objects.nonNull(token = parser.nextToken())) {
                if ((token == JsonToken.START_OBJECT || token == JsonToken.START_ARRAY) && ++depth > MAX_DEPTH) {
                    throw new IOException("Cache JSON nesting limit exceeded");
                }
                if (token == JsonToken.END_OBJECT || token == JsonToken.END_ARRAY) {
                    depth--;
                }
            }
        }
        return MAPPER.readTree(bytes);
    }

    private JsonNode canonical(final JsonNode node) {
        if (node.isObject()) {
            ObjectNode result = MAPPER.createObjectNode();
            Map<String, JsonNode> sorted = new TreeMap<>();
            node.fields().forEachRemaining(field -> sorted.put(field.getKey(), field.getValue()));
            sorted.forEach((name, value) -> result.set(name, canonical(value)));
            return result;
        }
        if (node.isArray()) {
            ArrayNode result = MAPPER.createArrayNode();
            node.forEach(value -> result.add(canonical(value)));
            return result;
        }
        return node;
    }

    private boolean textRequest(final JsonNode node, final boolean requireModel) {
        if (Objects.isNull(node) || !node.isObject()) {
            return false;
        }
        List<String> names = new ArrayList<>();
        node.fieldNames().forEachRemaining(names::add);
        if (!REQUEST_FIELDS.containsAll(names)
                || (requireModel || node.has("model")) && (!node.path("model").isTextual() || node.path("model").asText().isBlank())
                || node.has("stream") && (!node.get("stream").isBoolean() || node.get("stream").booleanValue())) {
            return false;
        }
        JsonNode messages = node.path("messages");
        if (!messages.isArray() || messages.isEmpty()) {
            return false;
        }
        for (JsonNode message : messages) {
            if (!message.isObject() || message.size() != 2 || !message.path("role").isTextual()
                    || !ROLES.contains(message.path("role").asText()) || !message.path("content").isTextual()) {
                return false;
            }
        }
        return validParameters(node);
    }

    private boolean validParameters(final JsonNode node) {
        for (String name : List.of("temperature", "top_p", "presence_penalty", "frequency_penalty")) {
            if (node.has(name) && !node.get(name).isNumber()) {
                return false;
            }
        }
        for (String name : List.of("max_tokens", "max_completion_tokens", "seed", "n")) {
            if (node.has(name) && !node.get(name).isIntegralNumber()) {
                return false;
            }
        }
        if (node.has("stop") && !node.get("stop").isTextual()) {
            JsonNode stop = node.get("stop");
            if (!stop.isArray()) {
                return false;
            }
            for (JsonNode value : stop) {
                if (!value.isTextual()) {
                    return false;
                }
            }
        }
        if (node.has("logit_bias")) {
            JsonNode bias = node.get("logit_bias");
            if (!bias.isObject()) {
                return false;
            }
            for (JsonNode value : bias) {
                if (!value.isNumber()) {
                    return false;
                }
            }
        }
        return true;
    }

    private Map<String, List<String>> normalizedHeaders(final Map<String, List<String>> headers) {
        Map<String, List<String>> result = new TreeMap<>();
        headers.forEach((name, values) -> result.computeIfAbsent(name.toLowerCase(Locale.ROOT), ignored -> new ArrayList<>()).addAll(values));
        return result;
    }

    private long headerWeight(final Map<String, List<String>> headers) {
        long weight = 0;
        for (Map.Entry<String, List<String>> header : headers.entrySet()) {
            weight += 64L + 2L * header.getKey().length();
            for (String value : header.getValue()) {
                weight += 40L + 2L * value.length();
            }
        }
        return weight;
    }

    private Map<String, List<String>> replayHeaders(final AiUpstreamResponse response) {
        if (response.getStatusCode() != 200) {
            return null;
        }
        Map<String, List<String>> headers = normalizedHeaders(response.getHeaders());
        if (headerWeight(headers) > properties.getMaxEntryBytes() || headers.keySet().stream().anyMatch(UNSUPPORTED_HEADERS::contains)
                || !String.join(",", headers.getOrDefault("content-type", List.of())).split(";", 2)[0].trim().equalsIgnoreCase("application/json")
                || forbiddenDirective(headers, "cache-control") || forbiddenDirective(headers, "pragma")) {
            return null;
        }
        Set<String> connection = new java.util.HashSet<>();
        headers.getOrDefault("connection", List.of()).forEach(value -> {
            for (String token : value.split(",")) {
                connection.add(token.trim().toLowerCase(Locale.ROOT));
            }
        });
        if (connection.contains("content-type")) {
            return null;
        }
        Map<String, List<String>> result = new TreeMap<>();
        headers.forEach((name, values) -> {
            if (REPLAY_HEADERS.contains(name) && !connection.contains(name)) {
                result.put(name, List.copyOf(values));
            }
        });
        return Map.copyOf(result);
    }

    private boolean forbiddenDirective(final Map<String, List<String>> headers, final String name) {
        for (String value : headers.getOrDefault(name, List.of())) {
            for (String directive : value.split(",")) {
                String token = directive.trim().split("=", 2)[0].trim().toLowerCase(Locale.ROOT);
                if (Set.of("no-store", "no-cache", "private").contains(token)) {
                    return true;
                }
            }
        }
        return false;
    }

    private boolean textResponse(final byte[] body) throws IOException {
        JsonNode root = parse(body);
        if (Objects.isNull(root) || !root.isObject() || root.has("error") || !root.path("choices").isArray() || root.path("choices").isEmpty()) {
            return false;
        }
        for (JsonNode choice : root.get("choices")) {
            JsonNode message = choice.path("message");
            List<String> fields = new ArrayList<>();
            message.fieldNames().forEachRemaining(fields::add);
            if (!"stop".equals(choice.path("finish_reason").asText()) || !message.isObject() || !message.path("content").isTextual()
                    || !"assistant".equals(message.path("role").asText()) || !Set.of("role", "content", "refusal").containsAll(fields)
                    || message.has("refusal") && !message.get("refusal").isNull()) {
                return false;
            }
        }
        return true;
    }

    /**
     * Cache input prepared by the execution coordinator.
     *
     * @param keySource original and effective request representations used to derive the key
     * @param identity independently verified provider and protocol identity
     * @param eligible whether the complete execution profile permits exact caching
     * @param prompt immutable prompt snapshot, or null for an unbound request
     */
    public record CacheRequest(
            CacheKeySource keySource,
            CacheIdentity identity,
            boolean eligible,
            AiPromptRequestFacts prompt) {

        public CacheRequest(final CacheKeySource keySource, final CacheIdentity identity, final boolean eligible) {
            this(keySource, identity, eligible, null);
        }

        public CacheRequest {
            Objects.requireNonNull(keySource, "keySource must not be null");
            Objects.requireNonNull(identity, "identity must not be null");
        }
    }

    /**
     * Original and prepared request representations used to derive an exact cache key.
     *
     * @param originalBody original client JSON
     * @param preparedRequest actual upstream request
     */
    public record CacheKeySource(String originalBody, AiUpstreamRequest preparedRequest) {
    }

    /**
     * Stable identity dimensions used to partition exact cache entries.
     *
     * @param provider native provider identifier
     * @param clientProtocol client protocol
     * @param targetProtocol actual upstream protocol
     */
    public record CacheIdentity(String provider, String clientProtocol, String targetProtocol) {
    }

    /**
     * Fixed-dimension local cache counters.
     *
     * @param hits requests replayed from cache
     * @param misses eligible lookups without an entry
     * @param bypasses requests forwarded without a fill, including capacity bypasses
     * @param writes completed responses inserted into the cache
     */
    public record Snapshot(long hits, long misses, long bypasses, long writes) {
    }

    private record Entry(Map<String, List<String>> headers, byte[] body, int weight) {

        private AiUpstreamResponse replay() {
            return new AiUpstreamResponse(200, headers, Flux.defer(() -> Flux.just(body.clone())));
        }
    }

    private final class Fill {

        private final String key;

        private final long epoch;

        private Candidate candidate;

        private Fill(final String key, final long epoch) {
            this.key = key;
            this.epoch = epoch;
        }

        private Mono<Void> consume(final AiUpstreamResponse response, final Function<AiUpstreamResponse, Mono<Void>> consumer) {
            return Mono.defer(() -> {
                Candidate next = null;
                try {
                    Map<String, List<String>> headers = replayHeaders(response);
                    long overhead = Objects.isNull(headers) ? Long.MAX_VALUE : ENTRY_OVERHEAD + 2L * key.length() + headerWeight(headers);
                    if (overhead < properties.getMaxEntryBytes() && overhead < properties.getMaxWeightBytes()) {
                        next = new Candidate(headers, (int) overhead);
                    }
                } catch (Exception ignored) {
                    // Cache bookkeeping must never fail the proxy exchange.
                }
                clear();
                candidate = next;
                if (Objects.isNull(next)) {
                    return consumer.apply(response);
                }
                Candidate active = next;
                AiUpstreamResponse tapped = new AiUpstreamResponse(response.getStatusCode(), response.getHeaders(), Flux.defer(() -> {
                    if (!active.subscribed.compareAndSet(false, true)) {
                        active.clear();
                    }
                    return response.getBody().doOnNext(active::accept).doOnComplete(active::complete)
                            .doOnError(ignored -> active.clear()).doOnCancel(active::clear);
                }));
                return consumer.apply(tapped).doOnSuccess(ignored -> active.consumed());
            });
        }

        private boolean publish() {
            try {
                Candidate active = candidate;
                Entry entry = Objects.isNull(active) ? null : active.entry();
                // Serialize with explicit invalidation to avoid an old fill repopulating the store.
                synchronized (AiExactResponseCache.this) {
                    if (Objects.nonNull(entry) && epoch == generation.get()) {
                        cache.put(key, entry);
                        writes.increment();
                        return true;
                    }
                }
            } catch (Exception ignored) {
                // A cache failure cannot change successful delivery or retry the upstream.
            }
            return false;
        }

        private void clear() {
            if (Objects.nonNull(candidate)) {
                candidate.clear();
            }
        }
    }

    private final class Candidate {

        private final Map<String, List<String>> headers;

        private final int overhead;

        private final AtomicBoolean subscribed = new AtomicBoolean();

        private ByteArrayOutputStream bytes = new ByteArrayOutputStream();

        private boolean complete;

        private boolean consumed;

        private Candidate(final Map<String, List<String>> headers, final int overhead) {
            this.headers = headers;
            this.overhead = overhead;
        }

        private synchronized void accept(final byte[] chunk) {
            if (Objects.isNull(bytes)) {
                return;
            }
            try {
                long size = (long) overhead + bytes.size() + chunk.length;
                if (size > properties.getMaxEntryBytes() || size > properties.getMaxWeightBytes() || size > Integer.MAX_VALUE) {
                    clear();
                } else {
                    bytes.writeBytes(chunk);
                }
            } catch (Exception ignored) {
                clear();
            }
        }

        private synchronized void complete() {
            complete = true;
        }

        private synchronized void consumed() {
            consumed = true;
        }

        private synchronized Entry entry() throws IOException {
            if (Objects.isNull(bytes) || !complete || !consumed) {
                return null;
            }
            byte[] body = bytes.toByteArray();
            return textResponse(body) ? new Entry(headers, body, overhead + body.length) : null;
        }

        private synchronized void clear() {
            bytes = null;
        }
    }

    /**
     * Semantic reuse counters, separate from exact hits and misses.
     *
     * @param hits semantic lookups replayed from an exact entry
     * @param lookupFailures embedding or index failures observed during a lookup
     * @param writes vectors submitted to the semantic index
     */
    public record SemanticSnapshot(long hits, long lookupFailures, long writes) {
    }

    private record FillKey(CacheRequest request, String key, AiResponseCacheScope scope, long epoch) {
    }
}
