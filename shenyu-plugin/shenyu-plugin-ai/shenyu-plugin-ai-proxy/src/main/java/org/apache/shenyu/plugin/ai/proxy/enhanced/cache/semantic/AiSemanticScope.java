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

import java.util.Objects;

/**
 * Complete partition identity for a semantic response index.
 *
 * <p>The verified exact-cache scope, route, vector-space values and request
 * digest together decide which indexed vectors may be compared. A lookup never
 * crosses partitions, and the redacted exact-cache scope keeps identity values
 * out of the generated {@code toString}.</p>
 *
 * @param isolation verified exact-cache scope
 * @param route matched selector, rule, provider and effective model
 * @param vectorSpace embedding model, version and knowledge revision
 * @param requestDigest digest of every answer-changing request dimension except
 *                      the embedded user message
 */
public record AiSemanticScope(AiResponseCacheScope isolation, AiSemanticRoute route,
                              AiSemanticVectorSpace vectorSpace, String requestDigest) {

    public AiSemanticScope {
        Objects.requireNonNull(isolation, "isolation must not be null");
        Objects.requireNonNull(route, "route must not be null");
        Objects.requireNonNull(vectorSpace, "vectorSpace must not be null");
        Objects.requireNonNull(requestDigest, "requestDigest must not be null");
    }

    @Override
    public String toString() {
        return "AiSemanticScope[redacted]";
    }
}
