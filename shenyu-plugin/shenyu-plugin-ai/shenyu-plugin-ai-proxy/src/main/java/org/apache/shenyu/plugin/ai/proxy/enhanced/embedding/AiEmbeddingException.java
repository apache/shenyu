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
 * Failure while requesting or validating an embedding.
 *
 * <p>Messages must not contain submitted text, credentials or raw responses.</p>
 */
public class AiEmbeddingException extends RuntimeException {

    /**
     * Create an embedding failure.
     *
     * @param message non-sensitive description
     */
    public AiEmbeddingException(final String message) {
        super(message);
    }

    /**
     * Create an embedding failure with its cause.
     *
     * @param message non-sensitive description
     * @param cause original failure
     */
    public AiEmbeddingException(final String message, final Throwable cause) {
        super(message, cause);
    }
}
