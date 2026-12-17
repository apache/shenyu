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

import java.net.URI;
import java.util.Locale;
import java.util.Objects;
import java.util.Set;

/**
 * Startup-only configuration for the opt-in embedding provider.
 *
 * <p>The model name and version identify the vector space used by an index
 * partition. Changing either value MUST start a new partition rather than
 * comparing vectors produced by different models.</p>
 */
public final class AiEmbeddingProperties {

    private static final long MAX_TIMEOUT_MILLIS = 60_000L;

    private static final int MAX_INPUT_CHARS = 65_536;

    private static final int MAX_DIMENSIONS = 16_384;

    private static final Set<String> SUPPORTED_SCHEMES = Set.of("http", "https");

    private boolean enabled;

    private String endpoint = "https://api.openai.com/v1/embeddings";

    private String apiKey = "";

    private String model = "text-embedding-3-small";

    private String modelVersion = "2024-01";

    private long timeoutMillis = 2_000L;

    private int maxInputChars = 8_192;

    private int maxDimensions = 3_072;

    private int expectedDimensions;

    /**
     * Whether embedding calls are enabled.
     *
     * @return enabled, false by default
     */
    public boolean isEnabled() {
        return enabled;
    }

    /**
     * Enable embedding calls only for an explicitly configured provider.
     *
     * @param enabled whether embedding calls are enabled
     */
    public void setEnabled(final boolean enabled) {
        this.enabled = enabled;
    }

    /**
     * Get the embedding endpoint.
     *
     * @return absolute HTTP endpoint
     */
    public String getEndpoint() {
        return endpoint;
    }

    /**
     * Set the embedding endpoint.
     *
     * @param endpoint absolute HTTP or HTTPS endpoint
     */
    public void setEndpoint(final String endpoint) {
        Objects.requireNonNull(endpoint, "endpoint must not be null");
        URI uri;
        try {
            uri = URI.create(endpoint);
        } catch (IllegalArgumentException error) {
            throw new IllegalArgumentException("Embedding endpoint must be a valid URI", error);
        }
        String scheme = Objects.isNull(uri.getScheme()) ? "" : uri.getScheme().toLowerCase(Locale.ROOT);
        if (!SUPPORTED_SCHEMES.contains(scheme) || Objects.isNull(uri.getHost())) {
            throw new IllegalArgumentException("Embedding endpoint must be an absolute HTTP or HTTPS URI");
        }
        this.endpoint = endpoint;
    }

    /**
     * Get the credential sent to the embedding endpoint.
     *
     * @return bearer credential, empty to omit the header
     */
    public String getApiKey() {
        return apiKey;
    }

    /**
     * Set the credential sent to the embedding endpoint.
     *
     * @param apiKey bearer credential, empty to omit the header
     */
    public void setApiKey(final String apiKey) {
        this.apiKey = Objects.isNull(apiKey) ? "" : apiKey;
    }

    /**
     * Get the embedding model name.
     *
     * @return provider model identifier
     */
    public String getModel() {
        return model;
    }

    /**
     * Set the embedding model name.
     *
     * @param model non-blank provider model identifier
     */
    public void setModel(final String model) {
        if (Objects.isNull(model) || model.isBlank()) {
            throw new IllegalArgumentException("Embedding model must not be blank");
        }
        this.model = model;
    }

    /**
     * Get the embedding model version.
     *
     * @return operator-visible vector-space version
     */
    public String getModelVersion() {
        return modelVersion;
    }

    /**
     * Set the embedding model version.
     *
     * @param modelVersion non-blank vector-space version
     */
    public void setModelVersion(final String modelVersion) {
        if (Objects.isNull(modelVersion) || modelVersion.isBlank()) {
            throw new IllegalArgumentException("Embedding model version must not be blank");
        }
        this.modelVersion = modelVersion;
    }

    /**
     * Get the per-call timeout.
     *
     * @return timeout in milliseconds
     */
    public long getTimeoutMillis() {
        return timeoutMillis;
    }

    /**
     * Set the per-call timeout.
     *
     * @param timeoutMillis positive milliseconds, at most one minute
     */
    public void setTimeoutMillis(final long timeoutMillis) {
        if (timeoutMillis <= 0 || timeoutMillis > MAX_TIMEOUT_MILLIS) {
            throw new IllegalArgumentException("Embedding timeout must be between 1 and 60000 milliseconds");
        }
        this.timeoutMillis = timeoutMillis;
    }

    /**
     * Get the maximum accepted input length.
     *
     * @return input characters
     */
    public int getMaxInputChars() {
        return maxInputChars;
    }

    /**
     * Set the maximum accepted input length.
     *
     * @param maxInputChars positive characters, at most 65536
     */
    public void setMaxInputChars(final int maxInputChars) {
        if (maxInputChars <= 0 || maxInputChars > MAX_INPUT_CHARS) {
            throw new IllegalArgumentException("Embedding input limit must be between 1 and 65536 characters");
        }
        this.maxInputChars = maxInputChars;
    }

    /**
     * Get the maximum accepted vector dimension.
     *
     * @return dimensions
     */
    public int getMaxDimensions() {
        return maxDimensions;
    }

    /**
     * Set the maximum accepted vector dimension.
     *
     * @param maxDimensions positive dimensions, at most 16384
     */
    public void setMaxDimensions(final int maxDimensions) {
        if (maxDimensions <= 0 || maxDimensions > MAX_DIMENSIONS) {
            throw new IllegalArgumentException("Embedding dimension limit must be between 1 and 16384");
        }
        this.maxDimensions = maxDimensions;
    }

    /**
     * Get the expected vector dimension.
     *
     * @return expected dimensions, zero to accept any dimension up to the limit
     */
    public int getExpectedDimensions() {
        return expectedDimensions;
    }

    /**
     * Set the expected vector dimension.
     *
     * @param expectedDimensions zero to accept any dimension up to the limit, otherwise 1 to 16384
     */
    public void setExpectedDimensions(final int expectedDimensions) {
        if (expectedDimensions < 0 || expectedDimensions > MAX_DIMENSIONS) {
            throw new IllegalArgumentException("Embedding expected dimensions must be between 0 and 16384");
        }
        this.expectedDimensions = expectedDimensions;
    }
}
