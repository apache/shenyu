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

import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiResponseCacheScope;
import reactor.core.publisher.Mono;

import java.util.Optional;

/**
 * Adapter between the exact response cache and a semantic index.
 *
 * <p>Implementations may only compare requests that the exact cache already
 * found eligible and that carry a verified {@link AiResponseCacheScope}. The
 * returned key is an exact cache key, so a semantic hit replays the same stored
 * response and never bypasses exact-key isolation.</p>
 */
public interface AiSemanticResponseCache {

    /**
     * Behavior when a lookup fails.
     *
     * @return configured failure mode
     */
    AiSemanticFailureMode failureMode();

    /**
     * Look up an exact cache key for a semantically similar authorized request.
     *
     * @param scope verified exact-cache scope
     * @param request original and prepared request representations
     * @return exact cache key, empty for no match, or a lookup error
     */
    Mono<Optional<String>> lookup(AiResponseCacheScope scope, AiSemanticRequest request);

    /**
     * Index a published exact cache entry for future semantic lookups.
     *
     * @param scope verified exact-cache scope
     * @param request original and prepared request representations
     * @param exactKey digest key of the published entry
     */
    void record(AiResponseCacheScope scope, AiSemanticRequest request, String exactKey);
}
