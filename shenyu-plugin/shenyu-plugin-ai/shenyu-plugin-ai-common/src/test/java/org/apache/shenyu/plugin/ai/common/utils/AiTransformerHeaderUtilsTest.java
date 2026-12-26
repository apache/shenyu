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

package org.apache.shenyu.plugin.ai.common.utils;

import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ObjectNode;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpHeaders;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test for {@link AiTransformerHeaderUtils}.
 */
class AiTransformerHeaderUtilsTest {

    private final ObjectMapper objectMapper = new ObjectMapper();

    @Test
    void testKeepsAllowListedHeadersOnly() {
        HttpHeaders headers = new HttpHeaders();
        headers.add(HttpHeaders.CONTENT_TYPE, "application/json");
        headers.add(HttpHeaders.ACCEPT, "application/json");
        headers.add(HttpHeaders.ACCEPT, "text/plain");
        headers.add(HttpHeaders.USER_AGENT, "shenyu-test");
        headers.add(HttpHeaders.AUTHORIZATION, "Bearer secret-token");
        headers.add(HttpHeaders.COOKIE, "SESSION=secret-cookie");
        headers.add(HttpHeaders.SET_COOKIE, "SESSION=new-secret; HttpOnly");
        headers.add(HttpHeaders.PROXY_AUTHORIZATION, "Basic secret");
        headers.add("X-Forwarded-For", "10.0.0.1");
        headers.add("X-Forwarded-Host", "internal.example");
        headers.add("X-Tenant-Id", "tenant-a");
        headers.add("X-Internal-Trust", "true");
        headers.add("Host", "internal.example");
        headers.add("Referer", "https://example.com/page?token=secret");

        ObjectNode node = AiTransformerHeaderUtils.toSafeJson(headers, objectMapper);

        assertEquals("application/json", node.get("Content-Type").asText());
        assertEquals("application/json,text/plain", node.get("Accept").asText());
        assertEquals("shenyu-test", node.get("User-Agent").asText());
        assertFalse(node.has(HttpHeaders.AUTHORIZATION));
        assertFalse(node.has(HttpHeaders.COOKIE));
        assertFalse(node.has(HttpHeaders.SET_COOKIE));
        assertFalse(node.has(HttpHeaders.PROXY_AUTHORIZATION));
        assertFalse(node.has("X-Forwarded-For"));
        assertFalse(node.has("X-Forwarded-Host"));
        assertFalse(node.has("X-Tenant-Id"));
        assertFalse(node.has("X-Internal-Trust"));
        assertFalse(node.has("Host"));
        assertFalse(node.has("Referer"));
    }

    @Test
    void testHandlesNullHeadersAndEmptyValues() {
        ObjectNode nullNode = AiTransformerHeaderUtils.toSafeJson(null, objectMapper);
        assertTrue(nullNode.isEmpty());

        HttpHeaders headers = new HttpHeaders();
        headers.put(HttpHeaders.ACCEPT, List.of());
        headers.add("X-Empty", "");
        ObjectNode node = AiTransformerHeaderUtils.toSafeJson(headers, objectMapper);
        assertEquals("", node.get(HttpHeaders.ACCEPT).asText());
        assertFalse(node.has("X-Empty"));
    }

    @Test
    void testHeaderNameCheckIsCaseInsensitive() {
        assertTrue(AiTransformerHeaderUtils.isSafeHeader("content-type"));
        assertTrue(AiTransformerHeaderUtils.isSafeHeader("Content-Type"));
        assertFalse(AiTransformerHeaderUtils.isSafeHeader("authorization"));
        assertFalse(AiTransformerHeaderUtils.isSafeHeader("Authorization"));
        assertFalse(AiTransformerHeaderUtils.isSafeHeader(null));
    }
}
