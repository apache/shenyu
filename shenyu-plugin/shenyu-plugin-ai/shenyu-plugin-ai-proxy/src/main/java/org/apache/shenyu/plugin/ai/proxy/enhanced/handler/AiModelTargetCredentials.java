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

package org.apache.shenyu.plugin.ai.proxy.enhanced.handler;

import org.apache.shenyu.common.dto.convert.rule.AiModelRoutingPolicy;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.routing.AiModelRequirements;
import org.apache.shenyu.plugin.ai.proxy.enhanced.routing.AiVirtualModelPool;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyConfigValidator;
import org.apache.shenyu.plugin.api.credential.OutboundCredentialProvider;
import org.apache.shenyu.plugin.api.credential.OutboundCredentialTarget;
import org.apache.shenyu.plugin.api.credential.PreparedOutboundCredential;

import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

/** Published pool and independently verified outbound bindings for a single selector revision. */
public final class AiModelTargetCredentials implements AutoCloseable {

    private final AiModelRoutingPolicy policy;

    private final AiVirtualModelPool pool;

    private final AiModelGrants.Revision grants;

    private int admissions;

    private boolean retired;

    private final Map<String, Binding> bindings = new HashMap<>();

    AiModelTargetCredentials(final AiModelRoutingPolicy policy, final AiModelGrants.Revision grants, final AiVirtualModelPool previousPool) {
        this.grants = grants;
        this.policy = policy;
        this.pool = new AiVirtualModelPool(policy, previousPool);
    }

    void prepare(final String namespace, final String owner, final OutboundCredentialProvider source) {
        try {
            policy.targets().forEach((id, target) -> {
                if (target.enabled()) {
                    OutboundCredentialTarget expected = binding(namespace, owner, target);
                    PreparedOutboundCredential prepared = source.prepare(expected);
                    bindings.put(id, new Binding(expected, prepared));
                    // Validate the source-owned binding before publishing the whole snapshot.
                    prepared.acquire(expected).close();
                }
            });
        } catch (RuntimeException error) {
            close();
            throw error;
        }
    }

    private static OutboundCredentialTarget binding(final String namespace, final String owner, final AiModelRoutingPolicy.Target target) {
        OutboundCredentialTarget.Capability capability;
        if ("OpenAI".equalsIgnoreCase(target.provider())) {
            capability = OutboundCredentialTarget.Capability.AI_OPENAI;
        } else if ("DeepSeek".equalsIgnoreCase(target.provider())) {
            capability = OutboundCredentialTarget.Capability.AI_DEEPSEEK;
        } else {
            throw unavailable();
        }
        return new OutboundCredentialTarget(capability, namespace, owner, AiProxyConfigValidator.parseBaseUrl(target.baseUrl()),
                target.credentialRef(), target.credentialVersion());
    }

    /**
     * Captured selector policy.
     * @return immutable policy
     */
    public AiModelRoutingPolicy policy() {
        return policy;
    }

    /**
     * Routing state for this revision.
     * @return selector-local pool
     */
    public AiVirtualModelPool pool() {
        return pool;
    }

    /**
     * Check that this revision still admits attempts on the named target.
     * @param id target identifier
     * @return true if the binding remains available
     */
    public synchronized boolean available(final String id) {
        return bindings.containsKey(id);
    }

    /**
     * Acquire only the named target's independently verified credential.
     * @param id target identifier
     * @return scoped credential lease
     */
    public synchronized PreparedOutboundCredential.Lease acquire(final String id) {
        Binding bound = bindings.get(id);
        if (Objects.isNull(bound)) {
            throw unavailable();
        }
        return bound.credential().acquire(bound.target());
    }

    /**
     * Admit one subscribed invocation before publishing a new revision.
     * @return this revision retained by the invocation
     */
    public synchronized AiModelTargetCredentials retain() {
        if (retired) {
            throw unavailable();
        }
        admissions++;
        return this;
    }

    /**
     * Check that the grant has survived intervening policy updates.
     * @param tenant authenticated tenant
     * @param alias logical model
     * @param id target identifier
     * @return whether a new attempt remains authorized
     */
    public boolean permits(final String tenant, final String alias, final String id) {
        return grants.permits(tenant, alias, id);
    }

    /**
     * Read the caller's eligible aliases without advancing either routing cursor.
     *
     * @param tenant authenticated tenant
     * @param requirements protocol, capabilities and prompt constraints
     * @return sorted logical aliases available to the tenant
     */
    public List<String> modelAliases(final String tenant, final AiModelRequirements requirements) {
        return policy.tenants().getOrDefault(tenant, Map.of()).entrySet().stream().filter(entry -> {
            String alias = entry.getKey();
            AiVirtualModelPool.Route route = pool.route(tenant, alias, requirements);
            return entry.getValue().keySet().stream().anyMatch(id -> permits(tenant, alias, id) && available(id) && route.eligible(id));
        }).map(Map.Entry::getKey).sorted().toList();
    }

    /** Release the final attempt's ownership of this policy. */
    public synchronized void release() {
        admissions--;
        disposeRetired();
    }

    @Override
    public synchronized void close() {
        retired = true;
        disposeRetired();
    }

    private void disposeRetired() {
        if (retired && admissions == 0) {
            bindings.values().forEach(bound -> bound.credential().close());
            bindings.clear();
        }
    }

    static AiProxyException unavailable() {
        return new AiProxyException(AiProxyException.Kind.ROUTE_UNAVAILABLE, "AI model routing is unavailable", null);
    }

    private record Binding(OutboundCredentialTarget target, PreparedOutboundCredential credential) { }
}
