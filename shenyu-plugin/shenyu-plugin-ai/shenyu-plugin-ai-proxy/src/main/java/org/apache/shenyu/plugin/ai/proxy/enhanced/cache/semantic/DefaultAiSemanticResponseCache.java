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

package org.apache.shenyu.plugin.ai.proxy.enhanced.cache.semantic;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ArrayNode;
import com.fasterxml.jackson.databind.node.ObjectNode;
import org.apache.shenyu.common.ai.AiPromptRequestFacts;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiResponseCacheScope;
import org.apache.shenyu.plugin.ai.proxy.enhanced.embedding.AiEmbeddingProvider;
import org.apache.shenyu.plugin.ai.proxy.enhanced.embedding.AiEmbeddingRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import reactor.core.publisher.Mono;
import reactor.core.scheduler.Schedulers;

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
import java.util.Optional;
import java.util.TreeMap;

/**
 * Semantic response matcher backed by an embedding provider and a bounded local index.
 *
 * <p>Only the last user-role message is embedded. Every other answer-changing
 * request dimension (system and earlier messages, generation parameters,
 * provider, protocols, URI, method and headers) is folded into a request digest
 * that partitions the index, so a semantic lookup can only match requests whose
 * non-question fields are identical. The request must already be eligible for
 * exact caching, so tool-bearing, streaming and unsupported request shapes never
 * reach this adapter. Prompts and responses are never logged or retained.</p>
 */
public final class DefaultAiSemanticResponseCache implements AiSemanticResponseCache {

    private static final Logger LOG = LoggerFactory.getLogger(DefaultAiSemanticResponseCache.class);

    private static final ObjectMapper MAPPER = new ObjectMapper();

    private static final String ROLE_USER = "user";

    private static final String FIELD_MESSAGES = "messages";

    private static final String FIELD_ROLE = "role";

    private static final String FIELD_CONTENT = "content";

    private static final String FIELD_MODEL = "model";

    private static final String QUESTION_PLACEHOLDER = "<question>";

    private static final String HASH_ALGORITHM = "SHA-256";

    private final AiEmbeddingProvider embeddingProvider;

    private final AiSemanticIndex index;

    private final AiSemanticCacheProperties properties;

    /**
     * Create the default semantic response matcher.
     *
     * @param embeddingProvider embedding provider
     * @param index bounded semantic index
     * @param properties semantic cache configuration
     */
    public DefaultAiSemanticResponseCache(final AiEmbeddingProvider embeddingProvider,
                                          final AiSemanticIndex index,
                                          final AiSemanticCacheProperties properties) {
        this.embeddingProvider = Objects.requireNonNull(embeddingProvider, "embeddingProvider must not be null");
        this.index = Objects.requireNonNull(index, "index must not be null");
        this.properties = Objects.requireNonNull(properties, "properties must not be null");
    }

    @Override
    public AiSemanticFailureMode failureMode() {
        return properties.getFailureMode();
    }

    @Override
    public Mono<Optional<String>> lookup(final AiResponseCacheScope scope, final AiSemanticRequest request) {
        if (!properties.isEnabled() || Objects.isNull(scope)) {
            return Mono.just(Optional.empty());
        }
        Optional<String> question = question(request);
        AiSemanticScope semanticScope = semanticScope(scope, request);
        if (question.isEmpty() || Objects.isNull(semanticScope)) {
            return Mono.just(Optional.empty());
        }
        return embeddingProvider.embed(new AiEmbeddingRequest(question.get()))
                .timeout(Duration.ofMillis(properties.getLookupTimeoutMillis()))
                .map(result -> index.lookup(semanticScope, result.vector()));
    }

    @Override
    public void record(final AiResponseCacheScope scope, final AiSemanticRequest request, final String exactKey) {
        if (!properties.isEnabled() || Objects.isNull(scope) || Objects.isNull(exactKey) || exactKey.isBlank()) {
            return;
        }
        Optional<String> question = question(request);
        AiSemanticScope semanticScope = semanticScope(scope, request);
        if (question.isEmpty() || Objects.isNull(semanticScope)) {
            return;
        }
        Mono.defer(() -> embeddingProvider.embed(new AiEmbeddingRequest(question.get())))
                .timeout(Duration.ofMillis(properties.getLookupTimeoutMillis()))
                .subscribeOn(Schedulers.boundedElastic())
                .subscribe(result -> index.record(semanticScope, result.vector(), exactKey),
                        error -> LOG.debug("Semantic response indexing skipped", error));
    }

    private AiSemanticScope semanticScope(final AiResponseCacheScope scope, final AiSemanticRequest request) {
        if (Objects.nonNull(request.prompt()) && !request.prompt().tenant().equals(scope.tenant())) {
            return null;
        }
        String model = model(request.prepared());
        String digest = requestDigest(request);
        if (Objects.isNull(model) || model.isBlank() || Objects.isNull(digest)) {
            return null;
        }
        AiSemanticRoute route = new AiSemanticRoute(scope.selectorId(), scope.ruleId(),
                request.provider(), model);
        AiSemanticVectorSpace vectorSpace = new AiSemanticVectorSpace(embeddingProvider.model(),
                embeddingProvider.version(), properties.getKnowledgeRevision());
        return new AiSemanticScope(scope, route, vectorSpace, digest);
    }

    private String requestDigest(final AiSemanticRequest request) {
        try {
            String original = request.originalBody();
            byte[] prepared = request.prepared().getBody();
            if (Objects.isNull(original) || original.isBlank() || Objects.isNull(prepared)) {
                return null;
            }
            JsonNode originalNode = withoutQuestion(original);
            JsonNode preparedNode = withoutQuestion(new String(prepared, StandardCharsets.UTF_8));
            if (Objects.isNull(originalNode) || Objects.isNull(preparedNode)) {
                return null;
            }
            ArrayNode canonical = MAPPER.createArrayNode();
            canonical.add(canonical(originalNode));
            canonical.add(canonical(preparedNode));
            canonical.add(request.provider());
            canonical.add(request.clientProtocol());
            canonical.add(request.targetProtocol());
            canonical.add(Objects.toString(request.prepared().getUri(), ""));
            canonical.add(Objects.toString(request.prepared().getMethod(), ""));
            canonical.add(MAPPER.valueToTree(normalizedHeaders(request.prepared().getHeaders())));
            // Two releases can render identical messages while pinning different dependencies.
            AiPromptRequestFacts prompt = request.prompt();
            if (Objects.nonNull(prompt)) {
                canonical.addArray().add(prompt.namespaceId()).add(prompt.revision().promptId())
                        .add(prompt.revision().promptVersion()).add(prompt.revision().digest());
            }
            byte[] digest = MessageDigest.getInstance(HASH_ALGORITHM).digest(MAPPER.writeValueAsBytes(canonical));
            return HexFormat.of().formatHex(digest);
        } catch (IOException | RuntimeException | NoSuchAlgorithmException error) {
            return null;
        }
    }

    private JsonNode withoutQuestion(final String body) throws IOException {
        JsonNode root = MAPPER.readTree(body);
        if (!root.isObject()) {
            return null;
        }
        JsonNode messages = root.path(FIELD_MESSAGES);
        if (!messages.isArray() || messages.isEmpty()) {
            return null;
        }
        int questionIndex = lastUserIndex(messages);
        if (questionIndex < 0) {
            return null;
        }
        ObjectNode copy = (ObjectNode) root.deepCopy();
        ArrayNode copiedMessages = (ArrayNode) copy.get(FIELD_MESSAGES);
        ObjectNode message = (ObjectNode) copiedMessages.get(questionIndex).deepCopy();
        message.put(FIELD_CONTENT, QUESTION_PLACEHOLDER);
        copiedMessages.set(questionIndex, message);
        return copy;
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

    private Map<String, List<String>> normalizedHeaders(final Map<String, List<String>> headers) {
        Map<String, List<String>> result = new TreeMap<>();
        if (Objects.isNull(headers)) {
            return result;
        }
        headers.forEach((name, values) -> result.computeIfAbsent(name.toLowerCase(Locale.ROOT),
                ignored -> new ArrayList<>()).addAll(values));
        return result;
    }

    private Optional<String> question(final AiSemanticRequest request) {
        String body = request.originalBody();
        if (Objects.isNull(body) || body.isBlank()) {
            byte[] prepared = request.prepared().getBody();
            body = Objects.isNull(prepared) ? null : new String(prepared, StandardCharsets.UTF_8);
        }
        if (Objects.isNull(body) || body.isBlank()) {
            return Optional.empty();
        }
        try {
            JsonNode messages = MAPPER.readTree(body).path(FIELD_MESSAGES);
            if (!messages.isArray()) {
                return Optional.empty();
            }
            int index = lastUserIndex(messages);
            if (index < 0) {
                return Optional.empty();
            }
            String content = messages.get(index).path(FIELD_CONTENT).asText();
            return content.isBlank() ? Optional.empty() : Optional.of(content);
        } catch (IOException error) {
            return Optional.empty();
        }
    }

    private int lastUserIndex(final JsonNode messages) {
        for (int index = messages.size() - 1; index >= 0; index--) {
            JsonNode message = messages.get(index);
            if (ROLE_USER.equals(message.path(FIELD_ROLE).asText()) && message.path(FIELD_CONTENT).isTextual()) {
                return index;
            }
        }
        return -1;
    }

    private String model(final AiUpstreamRequest request) {
        byte[] body = request.getBody();
        if (Objects.isNull(body)) {
            return null;
        }
        try {
            JsonNode model = MAPPER.readTree(body).path(FIELD_MODEL);
            return model.isTextual() ? model.asText() : null;
        } catch (IOException error) {
            return null;
        }
    }
}
