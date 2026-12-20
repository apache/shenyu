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

import org.apache.shenyu.common.ai.AiPromptRequestFacts;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;

import java.util.Objects;

/**
 * One exact-cache request offered to semantic matching.
 *
 * @param originalBody original client body used to derive the exact key
 * @param prepared prepared upstream request
 * @param provider selected provider identifier
 * @param clientProtocol client-facing protocol identifier
 * @param targetProtocol provider-facing protocol identifier
 * @param prompt admitted registry revision, or null for an unbound request
 */
public record AiSemanticRequest(String originalBody, AiUpstreamRequest prepared, String provider,
                                String clientProtocol, String targetProtocol, AiPromptRequestFacts prompt) {

    public AiSemanticRequest(final String originalBody, final AiUpstreamRequest prepared, final String provider,
                             final String clientProtocol, final String targetProtocol) {
        this(originalBody, prepared, provider, clientProtocol, targetProtocol, null);
    }

    public AiSemanticRequest {
        Objects.requireNonNull(prepared, "prepared must not be null");
        Objects.requireNonNull(provider, "provider must not be null");
        Objects.requireNonNull(clientProtocol, "clientProtocol must not be null");
        Objects.requireNonNull(targetProtocol, "targetProtocol must not be null");
    }
}
