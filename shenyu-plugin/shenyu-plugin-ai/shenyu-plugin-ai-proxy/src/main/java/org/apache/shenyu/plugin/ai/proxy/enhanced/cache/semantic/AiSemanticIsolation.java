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
 * Verified identity and data-access partition approved for one request.
 *
 * <p>Values must come from server-side authorization, never from client headers
 * or diagnostic context. They only select an index partition and are never
 * persisted as index keys.</p>
 *
 * @param tenant authenticated tenant
 * @param subject authenticated subject
 * @param accessScope approved data-access partition
 * @param policyRevision authorization and routing policy revision
 * @param promptVersion deployed prompt revision
 */
public record AiSemanticIsolation(String tenant, String subject, String accessScope,
                                  String policyRevision, String promptVersion) {

    public AiSemanticIsolation {
        Objects.requireNonNull(tenant, "tenant must not be null");
        Objects.requireNonNull(subject, "subject must not be null");
        Objects.requireNonNull(accessScope, "accessScope must not be null");
        Objects.requireNonNull(policyRevision, "policyRevision must not be null");
        Objects.requireNonNull(promptVersion, "promptVersion must not be null");
    }
}
