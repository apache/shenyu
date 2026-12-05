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

import org.apache.shenyu.plugin.base.support.BodyInserterContext;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpMethod;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.mock.http.client.reactive.MockClientHttpRequest;
import org.springframework.web.reactive.function.client.ClientRequest;
import org.springframework.web.reactive.function.client.ClientResponse;
import org.springframework.web.reactive.function.client.ExchangeFunction;
import org.springframework.web.reactive.function.client.WebClient;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.net.URI;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * Test for {@link OpenAiCompatibleEmbeddingProvider}.
 */
class OpenAiCompatibleEmbeddingProviderTest {

    @Test
    void shouldSendSingleInputAndReturnVector() {
        AtomicReference<ClientRequest> captured = new AtomicReference<>();
        WebClient client = client(request -> {
            captured.set(request);
            return Mono.just(json(HttpStatus.OK, "{\"data\":[{\"embedding\":[0.1,0.2,0.3]}]}"));
        });
        AiEmbeddingProperties properties = new AiEmbeddingProperties();
        properties.setApiKey("secret");
        OpenAiCompatibleEmbeddingProvider provider = new OpenAiCompatibleEmbeddingProvider(client, properties);

        AiEmbeddingResult result = provider.embed(new AiEmbeddingRequest("hello")).block();

        assertArrayEquals(new float[]{0.1f, 0.2f, 0.3f}, result.vector(), 0.0001f);
        assertEquals(3, result.dimensions());
        assertEquals("text-embedding-3-small", result.model());
        assertEquals("2024-01", result.version());
        assertEquals("Bearer secret", captured.get().headers().getFirst(HttpHeaders.AUTHORIZATION));
        assertEquals("{\"model\":\"text-embedding-3-small\",\"input\":\"hello\"}", body(captured.get()));
    }

    @Test
    void shouldOmitAuthorizationWithoutCredential() {
        AtomicReference<ClientRequest> captured = new AtomicReference<>();
        WebClient client = client(request -> {
            captured.set(request);
            return Mono.just(json(HttpStatus.OK, "{\"data\":[{\"embedding\":[1.0]}]}"));
        });
        OpenAiCompatibleEmbeddingProvider provider =
                new OpenAiCompatibleEmbeddingProvider(client, new AiEmbeddingProperties());

        provider.embed(new AiEmbeddingRequest("hello")).block();

        assertNull(captured.get().headers().getFirst(HttpHeaders.AUTHORIZATION));
    }

    @Test
    void shouldFailOnNonSuccessfulStatus() {
        OpenAiCompatibleEmbeddingProvider provider = new OpenAiCompatibleEmbeddingProvider(
                client(request -> Mono.just(json(HttpStatus.UNAUTHORIZED, "{}"))), new AiEmbeddingProperties());

        StepVerifier.create(provider.embed(new AiEmbeddingRequest("hello")))
                .expectError(AiEmbeddingException.class)
                .verify();
    }

    @Test
    void shouldFailOnMissingVector() {
        OpenAiCompatibleEmbeddingProvider provider = new OpenAiCompatibleEmbeddingProvider(
                client(request -> Mono.just(json(HttpStatus.OK, "{\"data\":[]}"))), new AiEmbeddingProperties());

        StepVerifier.create(provider.embed(new AiEmbeddingRequest("hello")))
                .expectError(AiEmbeddingException.class)
                .verify();
    }

    @Test
    void shouldFailOnNonNumericVector() {
        OpenAiCompatibleEmbeddingProvider provider = new OpenAiCompatibleEmbeddingProvider(
                client(request -> Mono.just(json(HttpStatus.OK, "{\"data\":[{\"embedding\":[\"x\"]}]}"))),
                new AiEmbeddingProperties());

        StepVerifier.create(provider.embed(new AiEmbeddingRequest("hello")))
                .expectError(AiEmbeddingException.class)
                .verify();
    }

    @Test
    void shouldRejectOversizedInputWithoutCallingEndpoint() {
        AiEmbeddingProperties properties = new AiEmbeddingProperties();
        properties.setMaxInputChars(2);
        OpenAiCompatibleEmbeddingProvider provider = new OpenAiCompatibleEmbeddingProvider(
                client(request -> {
                    throw new AssertionError("endpoint must not be called");
                }), properties);

        StepVerifier.create(provider.embed(new AiEmbeddingRequest("hello")))
                .expectError(AiEmbeddingException.class)
                .verify();
    }

    private static WebClient client(final ExchangeFunction exchange) {
        return WebClient.builder().exchangeFunction(exchange).build();
    }

    private static ClientResponse json(final HttpStatus status, final String body) {
        return ClientResponse.create(status)
                .header(HttpHeaders.CONTENT_TYPE, MediaType.APPLICATION_JSON_VALUE)
                .body(body)
                .build();
    }

    private static String body(final ClientRequest request) {
        MockClientHttpRequest captured = new MockClientHttpRequest(HttpMethod.POST,
                URI.create("https://api.openai.com/v1/embeddings"));
        request.body().insert(captured, new BodyInserterContext()).block();
        return captured.getBodyAsString().block();
    }
}
