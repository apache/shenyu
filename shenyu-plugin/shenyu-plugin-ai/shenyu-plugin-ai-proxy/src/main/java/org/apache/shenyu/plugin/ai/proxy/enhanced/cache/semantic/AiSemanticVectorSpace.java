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

import java.util.Objects;

/**
 * Vector-space identity for one semantic index partition.
 *
 * <p>Vectors produced by different embedding models, versions or knowledge-base
 * revisions must never be compared, so all three values are part of the
 * partition identity.</p>
 *
 * @param embeddingModel embedding model name
 * @param embeddingVersion embedding model version
 * @param knowledgeRevision deployed knowledge-base revision, empty when not bound
 */
public record AiSemanticVectorSpace(String embeddingModel, String embeddingVersion, String knowledgeRevision) {

    public AiSemanticVectorSpace {
        Objects.requireNonNull(embeddingModel, "embeddingModel must not be null");
        Objects.requireNonNull(embeddingVersion, "embeddingVersion must not be null");
        knowledgeRevision = Objects.isNull(knowledgeRevision) ? "" : knowledgeRevision;
    }
}
