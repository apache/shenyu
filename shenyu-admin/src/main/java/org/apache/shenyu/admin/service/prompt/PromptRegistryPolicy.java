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

package org.apache.shenyu.admin.service.prompt;

import org.apache.shenyu.common.ai.prompt.PromptManifest;
import org.apache.shiro.authz.UnauthorizedException;
import org.springframework.boot.context.properties.ConfigurationProperties;
import org.springframework.stereotype.Component;

import java.util.Map;
import java.util.Objects;
import java.util.Set;

/** Operator-controlled tenant grants, immutable dependency inventory and independent evaluation trust. */
@Component
@ConfigurationProperties(prefix = "shenyu.prompt-registry")
public class PromptRegistryPolicy {

    private Map<String, Map<String, Tenant>> namespaces = Map.of();

    private Set<String> confirmedNonWebsocketNamespaces = Set.of();

    /**
     * Read the operator's explicit confirmation for channels without a capability handshake.
     *
     * @return namespace identifiers for an upgraded fleet
     */
    public Set<String> getConfirmedNonWebsocketNamespaces() {
        return confirmedNonWebsocketNamespaces;
    }

    /**
     * Set fleet capability from deployment configuration, independently of registry callers.
     *
     * @param namespaces namespaces whose non-WebSocket gateways have all been upgraded
     */
    public void setConfirmedNonWebsocketNamespaces(final Set<String> namespaces) {
        this.confirmedNonWebsocketNamespaces = Set.copyOf(namespaces);
    }

    /**
     * Set tenant policies from deployment configuration.
     *
     * @param namespaces tenant policies keyed by namespace
     */
    public void setNamespaces(final Map<String, Map<String, Tenant>> namespaces) {
        this.namespaces = Map.copyOf(namespaces);
    }

    /**
     * Read configured policies for Spring configuration binding.
     *
     * @return configured namespace and tenant policies
     */
    public Map<String, Map<String, Tenant>> getNamespaces() {
        return namespaces;
    }

    /**
     * Resolve exactly the authorized namespace and tenant.
     *
     * @param namespace gateway namespace identifier
     * @param tenant authorized tenant identifier
     * @return the tenant policy
     */
    public Tenant tenant(final String namespace, final String tenant) {
        Tenant policy = namespaces.getOrDefault(namespace, Map.of()).get(tenant);
        if (Objects.isNull(policy)) {
            throw new UnauthorizedException("Prompt tenant is unavailable");
        }
        return policy;
    }

    /** Explicit actor grants and active deployment policy. */
    public record Tenant(Set<String> editors, Set<String> publishers, Set<String> evaluators, Evaluation evaluation, Inventory inventory) {
    }

    /** Resolvable current dependencies, exact model identities and evaluated configuration. */
    public record Inventory(Set<String> compatibleModels, Map<String, Set<String>> dependencies, String modelConfigDigest) {

        /**
         * Require every applicable pin to resolve under the current authorization policy.
         *
         * @param manifest frozen prompt version under evaluation
         */
        public void validate(final PromptManifest manifest) {
            PromptManifest.Target target = manifest.definition().target();
            PromptManifest.require(target.modelConfigDigest().equals(modelConfigDigest));
            PromptManifest.require(compatibleModels.containsAll(target.compatibleModels()));
            target.dependencies().forEach((kind, pin) -> PromptManifest.require("unused".equals(pin)
                    || dependencies.getOrDefault(kind, Set.of()).contains(pin)));
        }
    }

    /** Verifier public key and operator-owned thresholds for both stages. */
    public record Evaluation(String policyVersion, String publicKey, Thresholds thresholds, Window window, int maxCanaryBasisPoints) {
    }

    /** Integer units avoid accepting NaN or units implicit in a floating-point value. */
    public record Thresholds(int minQualityBps, int minSafetyBps, long maxLatencyMillis, long maxCostMicros) {
    }

    /** Minimum evidence requirements and observation time policy in milliseconds. */
    public record Window(long minSamples, long minOfflineWindowMillis, long minCanaryWindowMillis, long maxEvidenceAgeMillis) {
    }
}
