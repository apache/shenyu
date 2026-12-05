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

import reactor.core.publisher.Mono;

/**
 * Provider of text embeddings for one explicitly configured vector space.
 *
 * <p>Implementations must not log or retain the submitted text. A caller must
 * treat {@link #model()} and {@link #version()} as part of any index partition
 * identity, because vectors from different identities are not comparable.</p>
 */
public interface AiEmbeddingProvider {

    /**
     * Embedding model name.
     *
     * @return provider model identifier
     */
    String model();

    /**
     * Embedding model version.
     *
     * @return operator-visible vector-space version
     */
    String version();

    /**
     * Embed one text input.
     *
     * @param request text input
     * @return one validated vector, or an error that contains no input text
     */
    Mono<AiEmbeddingResult> embed(AiEmbeddingRequest request);
}
