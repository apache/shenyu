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

package org.apache.shenyu.plugin.ai.proxy.enhanced.embedding;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ObjectNode;
import org.springframework.http.HttpHeaders;
import org.springframework.http.MediaType;
import org.springframework.web.reactive.function.client.ClientResponse;
import org.springframework.web.reactive.function.client.WebClient;
import reactor.core.publisher.Mono;

import java.time.Duration;
import java.util.Objects;
import java.util.concurrent.TimeoutException;

/**
 * Embedding provider for an OpenAI-compatible {@code /v1/embeddings} endpoint.
 *
 * <p>The provider sends one text input per call, accepts only one numeric vector
 * bounded by the configured dimension limit and never logs the submitted text.
 * A non-2xx response is classified before its body is decoded, so the HTTP
 * status remains available to the caller.</p>
 */
public final class OpenAiCompatibleEmbeddingProvider implements AiEmbeddingProvider {

    private static final ObjectMapper MAPPER = new ObjectMapper();

    private static final String FIELD_MODEL = "model";

    private static final String FIELD_INPUT = "input";

    private static final String FIELD_DATA = "data";

    private static final String FIELD_EMBEDDING = "embedding";

    private final WebClient webClient;

    private final AiEmbeddingProperties properties;

    /**
     * Create an OpenAI-compatible embedding provider.
     *
     * @param webClient HTTP client used for embedding calls
     * @param properties startup embedding configuration
     */
    public OpenAiCompatibleEmbeddingProvider(final WebClient webClient, final AiEmbeddingProperties properties) {
        this.webClient = Objects.requireNonNull(webClient, "webClient must not be null");
        this.properties = Objects.requireNonNull(properties, "properties must not be null");
    }

    @Override
    public String model() {
        return properties.getModel();
    }

    @Override
    public String version() {
        return properties.getModelVersion();
    }

    @Override
    public Mono<AiEmbeddingResult> embed(final AiEmbeddingRequest request) {
        return Mono.defer(() -> {
            if (!properties.isEnabled()) {
                return Mono.error(new AiEmbeddingException(AiEmbeddingException.Kind.DISABLED,
                        "Embedding provider is disabled"));
            }
            if (request.text().length() > properties.getMaxInputChars()) {
                return Mono.error(new AiEmbeddingException(AiEmbeddingException.Kind.INVALID_INPUT,
                        "Embedding input exceeds the configured limit"));
            }
            return send(request.text());
        });
    }

    private Mono<AiEmbeddingResult> send(final String text) {
        ObjectNode payload = MAPPER.createObjectNode();
        payload.put(FIELD_MODEL, properties.getModel());
        payload.put(FIELD_INPUT, text);
        return webClient.post()
                .uri(properties.getEndpoint())
                .headers(this::authorize)
                .contentType(MediaType.APPLICATION_JSON)
                .accept(MediaType.APPLICATION_JSON)
                .bodyValue(payload)
                .exchangeToMono(this::receive)
                .timeout(Duration.ofMillis(properties.getTimeoutMillis()))
                .onErrorMap(this::failure);
    }

    private void authorize(final HttpHeaders headers) {
        if (!properties.getApiKey().isBlank()) {
            headers.setBearerAuth(properties.getApiKey());
        }
    }

    private Mono<AiEmbeddingResult> receive(final ClientResponse response) {
        int status = response.statusCode().value();
        if (!response.statusCode().is2xxSuccessful()) {
            return response.releaseBody()
                    .then(Mono.error(new AiEmbeddingException(AiEmbeddingException.Kind.STATUS, status,
                            "Embedding endpoint returned status " + status)));
        }
        return response.bodyToMono(JsonNode.class)
                .switchIfEmpty(Mono.error(new AiEmbeddingException(AiEmbeddingException.Kind.INVALID_RESPONSE,
                        "Embedding response is empty")))
                .map(this::parse);
    }

    private AiEmbeddingResult parse(final JsonNode body) {
        JsonNode data = body.path(FIELD_DATA);
        if (!data.isArray() || data.isEmpty()) {
            throw invalid("Embedding response contains no vector");
        }
        JsonNode values = data.get(0).path(FIELD_EMBEDDING);
        if (!values.isArray() || values.isEmpty()) {
            throw invalid("Embedding response contains no vector");
        }
        int dimensions = values.size();
        if (dimensions > properties.getMaxDimensions()) {
            throw invalid("Embedding response exceeds the configured dimension limit");
        }
        int expected = properties.getExpectedDimensions();
        if (expected > 0 && dimensions != expected) {
            throw invalid("Embedding response dimension does not match the configured dimension");
        }
        JsonNode model = body.path(FIELD_MODEL);
        if (!model.isTextual() || !properties.getModel().equals(model.asText())) {
            throw invalid("Embedding response model does not match the configured model");
        }
        float[] vector = new float[dimensions];
        for (int index = 0; index < dimensions; index++) {
            JsonNode value = values.get(index);
            if (!value.isNumber()) {
                throw invalid("Embedding response contains a non-numeric value");
            }
            vector[index] = (float) value.asDouble();
        }
        return new AiEmbeddingResult(vector, model(), version(), dimensions);
    }

    private AiEmbeddingException invalid(final String message) {
        return new AiEmbeddingException(AiEmbeddingException.Kind.INVALID_RESPONSE, message);
    }

    private Throwable failure(final Throwable error) {
        if (error instanceof AiEmbeddingException) {
            return error;
        }
        if (error instanceof TimeoutException) {
            return new AiEmbeddingException(AiEmbeddingException.Kind.TIMEOUT,
                    "Embedding call timed out", error);
        }
        return new AiEmbeddingException(AiEmbeddingException.Kind.TRANSPORT,
                "Embedding call failed", error);
    }
}
