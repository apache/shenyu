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

import java.util.HashMap;
import java.util.Map;
import java.util.Objects;

/** Carries only unchanged authorizations across selector revisions; removed grants cannot revive. */
final class AiModelGrants {

    private Map<Key, Grant> grants = Map.of();

    Revision replace(final AiModelRoutingPolicy policy) {
        Map<Key, Grant> next = new HashMap<>();
        if (Objects.nonNull(policy)) {
            policy.tenants().forEach((tenant, aliases) -> aliases.forEach((alias, members) -> members.keySet().forEach(id -> {
                Key key = new Key(tenant, alias, id);
                AiModelRoutingPolicy.Target target = policy.targets().get(id);
                Grant previous = grants.get(key);
                if (target.enabled()) {
                    next.put(key, Objects.nonNull(previous) && previous.matches(target) ? previous : new Grant(target));
                }
            })));
        }
        grants.forEach((key, grant) -> {
            if (next.get(key) != grant) {
                grant.revoked = true;
            }
        });
        grants = Map.copyOf(next);
        return new Revision(grants);
    }

    record Revision(Map<Key, Grant> grants) {
        boolean permits(final String tenant, final String alias, final String target) {
            Grant grant = grants.get(new Key(tenant, alias, target));
            return Objects.nonNull(grant) && !grant.revoked;
        }
    }

    private record Key(String tenant, String alias, String target) { }

    private static final class Grant {
        private final AiModelRoutingPolicy.Target target;

        private volatile boolean revoked;

        private Grant(final AiModelRoutingPolicy.Target target) {
            this.target = target;
        }

        private boolean matches(final AiModelRoutingPolicy.Target next) {
            boolean sameEndpoint = target.provider().equals(next.provider()) && target.baseUrl().equals(next.baseUrl()) && target.model().equals(next.model());
            boolean sameCredential = target.credentialRef().equals(next.credentialRef()) && target.credentialVersion().equals(next.credentialVersion());
            return sameEndpoint && sameCredential && next.protocols().equals(target.protocols()) && next.capabilities().equals(target.capabilities());
        }
    }
}
