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

import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Test for {@link AiEmbeddingProperties}.
 */
class AiEmbeddingPropertiesTest {

    @Test
    void shouldBeDisabledByDefault() {
        AiEmbeddingProperties properties = new AiEmbeddingProperties();
        assertFalse(properties.isEnabled());
        assertEquals("text-embedding-3-small", properties.getModel());
        assertEquals("2024-01", properties.getModelVersion());
    }

    @Test
    void shouldRejectNonHttpEndpoint() {
        AiEmbeddingProperties properties = new AiEmbeddingProperties();
        assertThrows(IllegalArgumentException.class, () -> properties.setEndpoint("file:///tmp/embedding"));
        assertThrows(IllegalArgumentException.class, () -> properties.setEndpoint("not a uri"));
        assertThrows(IllegalArgumentException.class, () -> properties.setEndpoint("/v1/embeddings"));
    }

    @Test
    void shouldAcceptHttpsEndpoint() {
        AiEmbeddingProperties properties = new AiEmbeddingProperties();
        properties.setEndpoint("https://embedding.example.com/v1/embeddings");
        assertEquals("https://embedding.example.com/v1/embeddings", properties.getEndpoint());
    }

    @Test
    void shouldRejectUnboundedLimits() {
        AiEmbeddingProperties properties = new AiEmbeddingProperties();
        assertThrows(IllegalArgumentException.class, () -> properties.setTimeoutMillis(0));
        assertThrows(IllegalArgumentException.class, () -> properties.setTimeoutMillis(60_001));
        assertThrows(IllegalArgumentException.class, () -> properties.setMaxInputChars(0));
        assertThrows(IllegalArgumentException.class, () -> properties.setMaxDimensions(0));
        assertThrows(IllegalArgumentException.class, () -> properties.setMaxDimensions(16_385));
    }

    @Test
    void shouldRejectBlankModelIdentity() {
        AiEmbeddingProperties properties = new AiEmbeddingProperties();
        assertThrows(IllegalArgumentException.class, () -> properties.setModel(" "));
        assertThrows(IllegalArgumentException.class, () -> properties.setModelVersion(""));
    }

    @Test
    void shouldRejectInvalidExpectedDimensions() {
        AiEmbeddingProperties properties = new AiEmbeddingProperties();
        assertEquals(0, properties.getExpectedDimensions());
        properties.setExpectedDimensions(3);
        assertEquals(3, properties.getExpectedDimensions());
        assertThrows(IllegalArgumentException.class, () -> properties.setExpectedDimensions(-1));
        assertThrows(IllegalArgumentException.class, () -> properties.setExpectedDimensions(16_385));
    }
}
