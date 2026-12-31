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

package org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning;

import org.apache.shenyu.common.ai.AiPromptRequestFacts;
import org.apache.shenyu.plugin.ai.proxy.enhanced.conversion.AiResponseAdapter;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.ShenyuAiRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProtocolResponseInspector;

import java.util.Objects;

/**
 * Prepared request-scoped AI exchange passed from request planning to execution.
 *
 * @param request provider-ready upstream request
 * @param clientResponseAdapter request-scoped client response adaptation chain
 * @param upstreamResponseInspector target-protocol upstream response inspector
 * @param clientProtocol client-facing protocol
 * @param targetProtocol provider-facing protocol
 * @param stream effective streaming mode
 * @param conservativeReplaySafe whether the prepared request has no known tool-bearing fields
 * @param operation prepared AI operation
 * @param providerDeclaredReplaySafe whether the Provider declares the operation replay-safe
 * @param providerName selected Provider identifier
 * @param requestedModel client model before provider overrides
 * @param selectedModel final upstream model selected during request preparation
 * @param cacheCompatible whether the prepared exchange is compatible with exact response caching
 * @param authorizedModel configured model used for admission, independent of the client payload
 */
public record AiPreparedExchange(
        AiUpstreamRequest request,
        AiResponseAdapter clientResponseAdapter,
        AiProtocolResponseInspector upstreamResponseInspector,
        String clientProtocol,
        String targetProtocol,
        boolean stream,
        boolean conservativeReplaySafe,
        ShenyuAiRequest.Operation operation,
        boolean providerDeclaredReplaySafe,
        String providerName,
        String requestedModel,
        String selectedModel,
        boolean cacheCompatible,
        String authorizedModel) {

    /**
     * Check the model in the provider-ready body before using a cached result or sending an attempt.
     * @param prompt release snapshot for a registry-bound request, or null for an ordinary route
     */
    public void checkPromptModel(final AiPromptRequestFacts prompt) {
        if (Objects.nonNull(prompt) && (Objects.isNull(selectedModel) || !prompt.compatibleModels().contains(selectedModel))) {
            throw new AiProxyException(AiProxyException.Kind.REQUEST, "Model is incompatible with the selected prompt version", null);
        }
    }
}
