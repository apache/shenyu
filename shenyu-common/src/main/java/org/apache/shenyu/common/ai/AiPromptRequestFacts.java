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

package org.apache.shenyu.common.ai;

import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * Immutable facts from the registry release that rendered this request.
 * @param namespaceId gateway namespace
 * @param tenant authenticated release scope
 * @param revision published prompt and dependency identity
 * @param compatibleModels exact provider model names accepted by this release
 * @param generation release generation at admission
 */
public record AiPromptRequestFacts(String namespaceId, String tenant, Revision revision, Set<String> compatibleModels, long generation) {

    public static final String EXCHANGE_ATTRIBUTE = AiPromptRequestFacts.class.getName();

    public AiPromptRequestFacts {
        Objects.requireNonNull(namespaceId);
        Objects.requireNonNull(tenant);
        Objects.requireNonNull(revision);
        compatibleModels = Set.copyOf(compatibleModels);
    }

    /**
     * Immutable manifest identity. Runtime values and rendered prompts are never stored here.
     * @param promptId registry identifier
     * @param promptVersion immutable published version
     * @param digest manifest digest, including versioned dependency references
     * @param modelFamily required model family
     * @param dependencies pinned dependency versions
     */
    public record Revision(String promptId, String promptVersion, String digest, String modelFamily, Map<String, String> dependencies) {

        public Revision {
            Objects.requireNonNull(promptId);
            Objects.requireNonNull(promptVersion);
            Objects.requireNonNull(digest);
            Objects.requireNonNull(modelFamily);
            dependencies = Map.copyOf(dependencies);
        }
    }
}
