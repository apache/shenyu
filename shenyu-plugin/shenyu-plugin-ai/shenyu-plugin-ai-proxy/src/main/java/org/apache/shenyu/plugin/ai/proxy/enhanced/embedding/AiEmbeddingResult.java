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

import java.util.Arrays;
import java.util.Objects;

/**
 * One validated embedding vector and the vector-space identity that produced it.
 *
 * <p>The vector is copied on construction and on access so that callers cannot
 * change a published result or a stored index entry.</p>
 *
 * @param vector finite embedding values
 * @param model embedding model name
 * @param version embedding model version
 * @param dimensions number of values in the vector
 */
public record AiEmbeddingResult(float[] vector, String model, String version, int dimensions) {

    public AiEmbeddingResult {
        Objects.requireNonNull(vector, "vector must not be null");
        Objects.requireNonNull(model, "model must not be null");
        Objects.requireNonNull(version, "version must not be null");
        if (vector.length == 0) {
            throw new IllegalArgumentException("Embedding vector must not be empty");
        }
        if (dimensions != vector.length) {
            throw new IllegalArgumentException("Embedding dimensions must match the vector length");
        }
        for (float value : vector) {
            if (!Float.isFinite(value)) {
                throw new IllegalArgumentException("Embedding vector must contain finite values");
            }
        }
        vector = vector.clone();
    }

    @Override
    public float[] vector() {
        return vector.clone();
    }

    @Override
    public boolean equals(final Object other) {
        if (this == other) {
            return true;
        }
        if (!(other instanceof AiEmbeddingResult result)) {
            return false;
        }
        return dimensions == result.dimensions
                && Arrays.equals(vector, result.vector)
                && model.equals(result.model)
                && version.equals(result.version);
    }

    @Override
    public int hashCode() {
        return Objects.hash(model, version, dimensions, Arrays.hashCode(vector));
    }
}
