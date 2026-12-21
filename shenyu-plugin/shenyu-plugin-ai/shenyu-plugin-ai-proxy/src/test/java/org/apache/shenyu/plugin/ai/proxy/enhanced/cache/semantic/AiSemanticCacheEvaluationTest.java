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
import static org.junit.jupiter.api.Assertions.fail;

/**
 * Replays the published semantic evaluation baseline against the real bounded index.
 *
 * <p>Vectors are precomputed so the fixture runs without an external model. See
 * {@code docs/ai-semantic-response-cache.md} for the production evaluation steps.</p>
 */
class AiSemanticCacheEvaluationTest {

    private static final ObjectMapper MAPPER = new ObjectMapper();

    private static final String OUTCOME_HIT = "HIT";

    private static final String OUTCOME_MISS = "MISS";

    private static final String DEFAULT_PROVIDER = "OpenAI";

    private static final String DEFAULT_MODEL = "gpt-4o";

    private static final String DEFAULT_DIGEST = "digest-1";

    @Test
    void shouldMatchThePublishedEvaluationBaseline() throws IOException {
        JsonNode root = load();
        int expectedCases = root.path("expectedCases").asInt();
        JsonNode cases = root.path("cases");
        assertTrue(cases.isArray() && !cases.isEmpty(), "evaluation fixture must contain cases");
        assertEquals(expectedCases, cases.size(), "fixture case count must match expectedCases");
        for (JsonNode item : cases) {
            verify(item, root.path("threshold").asDouble());
        }
    }

    private void verify(final JsonNode item, final double threshold) {
        AiSemanticCacheProperties properties = new AiSemanticCacheProperties();
        properties.setEnabled(true);
        properties.setSimilarityThreshold(threshold);
        AiSemanticIndex index = new AiSemanticIndex(properties);
        String id = item.path("id").asText();
        String expected = item.path("expected").asText();
        if (!OUTCOME_HIT.equals(expected) && !OUTCOME_MISS.equals(expected)) {
            fail("Unknown expected outcome for case " + id + ": " + expected);
        }
        String key = "key-" + id;
        assertTrue(index.record(scope(item, "indexed", "indexedTenant", "indexedKnowledgeRevision"),
                vector(item.path("indexedVector")), key), id);
        Optional<String> found = index.lookup(
                scope(item, "query", "queryTenant", "queryKnowledgeRevision"),
                vector(item.path("queryVector")));
        if (OUTCOME_HIT.equals(expected)) {
            assertEquals(Optional.of(key), found, id);
        } else {
            assertTrue(found.isEmpty(), id);
        }
    }

    private JsonNode load() throws IOException {
        try (InputStream stream = AiSemanticCacheEvaluationTest.class
                .getResourceAsStream("/semantic-evaluation/cases.json")) {
            assertNotNull(stream, "evaluation cases are required");
            return MAPPER.readTree(stream);
        }
    }

    private static AiSemanticScope scope(final JsonNode item, final String prefix,
                                         final String tenantField, final String revisionField) {
        return new AiSemanticScope(
                new AiResponseCacheScope(item.path(tenantField).asText(), "subject", "access", "policy",
                        "prompt", "selector", "rule"),
                new AiSemanticRoute("selector", "rule",
                        item.path(prefix + "Provider").asText(DEFAULT_PROVIDER),
                        item.path(prefix + "Model").asText(DEFAULT_MODEL)),
                new AiSemanticVectorSpace("text-embedding-3-small", "2024-01",
                        item.path(revisionField).asText()),
                item.path(prefix + "Digest").asText(DEFAULT_DIGEST));
    }

    private static float[] vector(final JsonNode node) {
        float[] values = new float[node.size()];
        for (int index = 0; index < node.size(); index++) {
            values[index] = (float) node.get(index).asDouble();
        }
        return values;
    }
}
