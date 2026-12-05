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
import java.time.Duration;
import java.util.Objects;
import java.util.Optional;

/**
 * Semantic response matcher backed by an embedding provider and a bounded local index.
 *
 * <p>Only the last user-role message is embedded. The request must already be
 * eligible for exact caching, so tool-bearing, streaming and unsupported request
 * shapes never reach this adapter. Prompts and responses are never logged or
 * retained by the index.</p>
 */
public final class DefaultAiSemanticResponseCache implements AiSemanticResponseCache {

    private static final Logger LOG = LoggerFactory.getLogger(DefaultAiSemanticResponseCache.class);

    private static final ObjectMapper MAPPER = new ObjectMapper();

    private static final String ROLE_USER = "user";

    private static final String FIELD_MESSAGES = "messages";

    private static final String FIELD_ROLE = "role";

    private static final String FIELD_CONTENT = "content";

    private static final String FIELD_MODEL = "model";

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
        String model = model(request.prepared());
        if (Objects.isNull(model) || model.isBlank()) {
            return null;
        }
        AiSemanticRoute route = new AiSemanticRoute(scope.selectorId(), scope.ruleId(),
                request.provider(), model);
        AiSemanticVectorSpace vectorSpace = new AiSemanticVectorSpace(embeddingProvider.model(),
                embeddingProvider.version(), properties.getKnowledgeRevision());
        return new AiSemanticScope(scope, route, vectorSpace);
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
            for (int index = messages.size() - 1; index >= 0; index--) {
                JsonNode message = messages.get(index);
                if (ROLE_USER.equals(message.path(FIELD_ROLE).asText()) && message.path(FIELD_CONTENT).isTextual()) {
                    String content = message.path(FIELD_CONTENT).asText();
                    return content.isBlank() ? Optional.empty() : Optional.of(content);
                }
            }
            return Optional.empty();
        } catch (IOException error) {
            return Optional.empty();
        }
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
