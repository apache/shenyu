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

/**
 * Classified failure while requesting or validating an embedding.
 *
 * <p>Messages must not contain submitted text, credentials or raw responses.
 * The kind and HTTP status let a caller distinguish a timeout, an upstream
 * status and a malformed response before deciding on a fallback.</p>
 */
public final class AiEmbeddingException extends RuntimeException {

    private static final long serialVersionUID = 1L;

    private static final int NO_STATUS = 0;

    private final Kind kind;

    private final int statusCode;

    /**
     * Create an embedding failure without an HTTP status.
     *
     * @param kind failure kind
     * @param message non-sensitive description
     */
    public AiEmbeddingException(final Kind kind, final String message) {
        this(kind, NO_STATUS, message, null);
    }

    /**
     * Create an embedding failure without an HTTP status and with its cause.
     *
     * @param kind failure kind
     * @param message non-sensitive description
     * @param cause original failure
     */
    public AiEmbeddingException(final Kind kind, final String message, final Throwable cause) {
        this(kind, NO_STATUS, message, cause);
    }

    /**
     * Create a status failure.
     *
     * @param kind failure kind
     * @param statusCode upstream HTTP status
     * @param message non-sensitive description
     */
    public AiEmbeddingException(final Kind kind, final int statusCode, final String message) {
        this(kind, statusCode, message, null);
    }

    private AiEmbeddingException(final Kind kind, final int statusCode, final String message, final Throwable cause) {
        super(message, cause);
        this.kind = kind;
        this.statusCode = statusCode;
    }

    /**
     * Get the failure kind.
     *
     * @return failure kind
     */
    public Kind getKind() {
        return kind;
    }

    /**
     * Get the upstream HTTP status, or zero when the failure has no status.
     *
     * @return HTTP status code
     */
    public int getStatusCode() {
        return statusCode;
    }

    /**
     * Embedding failure classification.
     */
    public enum Kind {
        DISABLED,
        INVALID_INPUT,
        STATUS,
        TIMEOUT,
        TRANSPORT,
        INVALID_RESPONSE
    }
}
