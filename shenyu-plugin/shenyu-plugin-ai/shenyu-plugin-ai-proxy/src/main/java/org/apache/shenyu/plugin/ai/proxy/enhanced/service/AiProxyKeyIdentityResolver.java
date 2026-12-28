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

package org.apache.shenyu.plugin.ai.proxy.enhanced.service;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.dto.ProxyApiKeyData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.AiModelRoutingPolicy;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;

import java.util.Objects;

/** Matches an authenticated proxy key's internal ID to an operator-owned identity. */
public final class AiProxyKeyIdentityResolver {

    private AiProxyKeyIdentityResolver() {
    }

    /**
     * Resolve the selector-local identity for an authenticated proxy-key mapping.
     *
     * @param current trusted request context
     * @param mapping synchronized proxy-key mapping
     * @param policy selector-local routing policy
     * @param selector matched namespace and selector
     * @return current context, or a copy carrying the configured identity
     */
    public static AgentRequestContext resolve(final AgentRequestContext current, final ProxyApiKeyData mapping,
                                              final AiModelRoutingPolicy policy, final SelectorData selector) {
        if (!sameScope(selector, mapping)) {
            throw denied();
        }
        AiModelRoutingPolicy.ProxyKeyIdentity configured = policy.proxyKeyIdentities().get(mapping.getId());
        if (Objects.isNull(configured)) {
            if (StringUtils.isAnyBlank(current.getTenant(), current.getSubject())) {
                throw denied();
            }
            return current;
        }
        if (Objects.isNull(current.getTenant()) && Objects.isNull(current.getSubject())) {
            return current.withIdentity(configured.tenant(), configured.subject());
        }
        if (!configured.tenant().equals(current.getTenant()) || !configured.subject().equals(current.getSubject())) {
            throw denied();
        }
        return current;
    }

    private static boolean sameScope(final SelectorData selector, final ProxyApiKeyData mapping) {
        return !StringUtils.isAnyBlank(selector.getNamespaceId(), selector.getId(), mapping.getId())
                && selector.getNamespaceId().equals(mapping.getNamespaceId()) && selector.getId().equals(mapping.getSelectorId());
    }

    private static AiProxyException denied() {
        return new AiProxyException(AiProxyException.Kind.ACCESS_DENIED, "AI model access denied", null);
    }
}
