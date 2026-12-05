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
import org.junit.jupiter.api.Test;

import java.io.IOException;
import java.io.InputStream;
import java.util.Optional;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Replays the published semantic evaluation baseline against the real bounded index.
 *
 * <p>Vectors are precomputed so the fixture runs without an external model. See
 * {@code docs/ai-semantic-response-cache.md} for the production evaluation steps.</p>
 */
class AiSemanticCacheEvaluationTest {

    private static final ObjectMapper MAPPER = new ObjectMapper();

    @Test
    void shouldMatchThePublishedEvaluationBaseline() throws IOException {
        JsonNode root = load();
        for (JsonNode item : root.path("cases")) {
            verify(item, root.path("threshold").asDouble());
        }
    }

    private void verify(final JsonNode item, final double threshold) {
        AiSemanticCacheProperties properties = new AiSemanticCacheProperties();
        properties.setEnabled(true);
        properties.setSimilarityThreshold(threshold);
        AiSemanticIndex index = new AiSemanticIndex(properties);
        String key = "key-" + item.path("id").asText();

        index.record(scope(item.path("indexedTenant").asText(), item.path("indexedKnowledgeRevision").asText()),
                vector(item.path("indexedVector")), key);
        Optional<String> found = index.lookup(
                scope(item.path("queryTenant").asText(), item.path("queryKnowledgeRevision").asText()),
                vector(item.path("queryVector")));

        if ("HIT".equals(item.path("expected").asText())) {
            assertEquals(Optional.of(key), found, item.path("id").asText());
        } else {
            assertTrue(found.isEmpty(), item.path("id").asText());
        }
    }

    private JsonNode load() throws IOException {
        try (InputStream stream = AiSemanticCacheEvaluationTest.class
                .getResourceAsStream("/semantic-evaluation/cases.json")) {
            assertNotNull(stream, "evaluation cases are required");
            return MAPPER.readTree(stream);
        }
    }

    private static AiSemanticScope scope(final String tenant, final String knowledgeRevision) {
        return new AiSemanticScope(
                new AiResponseCacheScope(tenant, "subject", "access", "policy", "prompt", "selector", "rule"),
                new AiSemanticRoute("selector", "rule", "OpenAI", "gpt-4o"),
                new AiSemanticVectorSpace("text-embedding-3-small", "2024-01", knowledgeRevision), "digest-1");
    }

    private static float[] vector(final JsonNode node) {
        float[] values = new float[node.size()];
        for (int index = 0; index < node.size(); index++) {
            values[index] = (float) node.get(index).asDouble();
        }
        return values;
    }
}
