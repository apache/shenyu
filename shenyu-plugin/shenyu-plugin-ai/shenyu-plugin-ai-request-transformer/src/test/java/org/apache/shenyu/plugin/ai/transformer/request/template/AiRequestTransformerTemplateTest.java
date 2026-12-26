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

package org.apache.shenyu.plugin.ai.transformer.request.template;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpHeaders;
import org.springframework.http.MediaType;
import org.springframework.http.server.reactive.ServerHttpRequest;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

class AiRequestTransformerTemplateTest {

    @Test
    void testAssembleMessageWithJsonBody() {

        String jsonBody = "{\"key\":\"value\"}";

        ServerHttpRequest request = MockServerHttpRequest.post("/")
                .contentType(MediaType.APPLICATION_JSON)
                .body(jsonBody);

        String userContent = "Test user content";
        AiRequestTransformerTemplate template = new AiRequestTransformerTemplate(userContent, request);

        Mono<String> result = template.assembleMessage(jsonBody);

        StepVerifier.create(result)
                .assertNext(message -> {
                    assertNotNull(message, "Message should not be null");
                    assertTrue(message.contains("system_prompt"), "Message should contain system_prompt");
                    assertTrue(message.contains("user_prompt"), "Message should contain user_prompt");
                    assertTrue(message.contains("key"), "Message should contain JSON body key");
                })
                .verifyComplete();
    }

    @Test
    void testAssembleMessageWithFormUrlEncodedBody() {

        String formBody = "key1=value1&key2=value2";
        String userContent = "Test user content";
        ServerHttpRequest request = MockServerHttpRequest.post("/")
                .contentType(MediaType.APPLICATION_FORM_URLENCODED)
                .body(formBody);

        AiRequestTransformerTemplate template = new AiRequestTransformerTemplate(userContent, request);

        Mono<String> result = template.assembleMessage(formBody);

        StepVerifier.create(result)
                .assertNext(message -> {
                    assertNotNull(message, "Message should not be null");
                    assertTrue(message.contains("system_prompt"), "Message should contain system_prompt");
                    assertTrue(message.contains("user_prompt"), "Message should contain user_prompt");
                    assertTrue(message.contains("key1"), "Message should contain form data key1");
                    assertTrue(message.contains("value1"), "Message should contain form data value1");
                })
                .verifyComplete();
    }

    @Test
    void testAssembleMessageWithEmptyBody() {

        String userContent = "Test user content";
        ServerHttpRequest request = MockServerHttpRequest.post("/")
                .contentType(MediaType.APPLICATION_JSON)
                .body("");
        AiRequestTransformerTemplate template = new AiRequestTransformerTemplate(userContent, request);

        Mono<String> result = template.assembleMessage("");

        StepVerifier.create(result)
                .assertNext(message -> {
                    assertNotNull(message, "Message should not be null");
                    assertTrue(message.contains("system_prompt"), "Message should contain system_prompt");
                    assertTrue(message.contains("user_prompt"), "Message should contain user_prompt");
                })
                .verifyComplete();
    }

    @Test
    void testAssembleMessageWithHeaders() throws Exception {

        String userContent = "Test user content";
        ServerHttpRequest request = MockServerHttpRequest.post("/")
                .header(HttpHeaders.AUTHORIZATION, "Bearer secret-token")
                .header(HttpHeaders.COOKIE, "SESSION=secret-cookie")
                .header(HttpHeaders.SET_COOKIE, "SESSION=new-secret")
                .header("X-Forwarded-For", "10.0.0.1")
                .header("X-Tenant-Id", "tenant-a")
                .header("X-Internal-Trust", "true")
                .header(HttpHeaders.CONTENT_TYPE, MediaType.APPLICATION_JSON_VALUE)
                .header(HttpHeaders.ACCEPT, MediaType.APPLICATION_JSON_VALUE)
                .header(HttpHeaders.USER_AGENT, "shenyu-test")
                .body("");

        AiRequestTransformerTemplate template = new AiRequestTransformerTemplate(userContent, request);

        Mono<String> result = template.assembleMessage("");

        StepVerifier.create(result)
                .assertNext(message -> {
                    assertNotNull(message, "Message should not be null");
                    assertTrue(message.contains("system_prompt"), "Message should contain system_prompt");
                    assertTrue(message.contains("user_prompt"), "Message should contain user_prompt");
                    JsonNode headers = readHeaders(message, "request");
                    assertEquals(MediaType.APPLICATION_JSON_VALUE, headers.get("Content-Type").asText());
                    assertEquals(MediaType.APPLICATION_JSON_VALUE, headers.get("Accept").asText());
                    assertEquals("shenyu-test", headers.get("User-Agent").asText());
                    assertFalse(headers.has("Authorization"), "Authorization must not reach the model");
                    assertFalse(headers.has("Cookie"), "Cookie must not reach the model");
                    assertFalse(headers.has("Set-Cookie"), "Set-Cookie must not reach the model");
                    assertFalse(headers.has("X-Forwarded-For"), "Forwarding headers must not reach the model");
                    assertFalse(headers.has("X-Tenant-Id"), "Tenant headers must not reach the model");
                    assertFalse(headers.has("X-Internal-Trust"), "Internal trust headers must not reach the model");
                    assertFalse(message.contains("secret-token"), "Authorization value must not reach the model");
                    assertFalse(message.contains("secret-cookie"), "Cookie value must not reach the model");
                    assertFalse(message.contains("new-secret"), "Set-Cookie value must not reach the model");
                })
                .verifyComplete();
    }

    @Test
    void testAssembleMessageRedactsQueryValues() throws Exception {
        ServerHttpRequest request = MockServerHttpRequest.post("/orders?access_token=query-secret&page=2")
                .contentType(MediaType.APPLICATION_JSON)
                .body("");
        AiRequestTransformerTemplate template = new AiRequestTransformerTemplate("Test user content", request);

        String message = template.assembleMessage("").block();

        assertNotNull(message);
        assertFalse(message.contains("query-secret"), "Query values must not reach the model");
        JsonNode root = new ObjectMapper().readTree(message);
        assertEquals("/orders?access_token=***&page=2", root.get("request").get("path").asText());
    }

    @Test
    void testAssembleMessageKeepsNonCredentialQueryValues() throws Exception {
        ServerHttpRequest request = MockServerHttpRequest.post("/orders?page=2&keyword=redshoes&api_key=hidden-key")
                .contentType(MediaType.APPLICATION_JSON)
                .body("");
        AiRequestTransformerTemplate template = new AiRequestTransformerTemplate("Test user content", request);

        String message = template.assembleMessage("").block();

        assertNotNull(message);
        assertFalse(message.contains("hidden-key"), "Credential-like query values must not reach the model");
        JsonNode root = new ObjectMapper().readTree(message);
        assertEquals("/orders?page=2&keyword=redshoes&api_key=***", root.get("request").get("path").asText());
    }

    @Test
    void testAssembleMessageKeepsValuelessQueryParameters() throws Exception {
        ServerHttpRequest request = MockServerHttpRequest.post("/search?debug&access_token=query-secret&flag")
                .contentType(MediaType.APPLICATION_JSON)
                .body("");
        AiRequestTransformerTemplate template = new AiRequestTransformerTemplate("Test user content", request);

        String message = template.assembleMessage("").block();

        assertNotNull(message);
        assertFalse(message.contains("query-secret"), "Credential-like query values must not reach the model");
        JsonNode root = new ObjectMapper().readTree(message);
        assertEquals("/search?debug&access_token=***&flag", root.get("request").get("path").asText());
    }

    private JsonNode readHeaders(final String message, final String section) {
        try {
            JsonNode headers = new ObjectMapper().readTree(message).path(section).path("headers");
            assertFalse(headers.isMissingNode(), "Assembled message must contain the " + section + " headers");
            return headers;
        } catch (Exception e) {
            throw new IllegalStateException("Assembled message is not valid JSON", e);
        }
    }
}
