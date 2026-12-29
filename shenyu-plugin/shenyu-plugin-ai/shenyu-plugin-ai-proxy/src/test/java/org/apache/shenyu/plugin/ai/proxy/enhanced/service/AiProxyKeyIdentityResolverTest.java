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

import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.dto.ProxyApiKeyData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.AiModelRoutingPolicy;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;

import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;

class AiProxyKeyIdentityResolverTest {

    private final AgentRequestContext current = new AgentRequestContext("request", "llm", "selector", "rule");

    private final AiModelRoutingPolicy policy = new AiModelRoutingPolicy(1, Map.of(), Map.of("tenant", Map.of()),
            Map.of("key-1", new AiModelRoutingPolicy.ProxyKeyIdentity("tenant", "subject")));

    private final SelectorData selector = SelectorData.builder().id("selector").namespaceId("namespace").build();

    private final ProxyApiKeyData mapping = ProxyApiKeyData.builder().id("key-1").namespaceId("namespace").selectorId("selector").enabled(true).build();

    @Test
    void attachesConfiguredIdentityOnlyForTheBoundSelectorMapping() {
        AgentRequestContext resolved = AiProxyKeyIdentityResolver.resolve(current, mapping, policy, selector);
        assertEquals("tenant", resolved.getTenant());
        assertEquals("subject", resolved.getSubject());
        assertSame(resolved, AiProxyKeyIdentityResolver.resolve(resolved, mapping, policy, selector));
    }

    @ParameterizedTest
    @CsvSource({"other,subject", "tenant,other", ",subject", "tenant,", "' ',subject", "tenant,''", "'',''"})
    void rejectsAConflictingOrPartialTrustedIdentity(final String tenant, final String subject) {
        deny(current.withIdentity(tenant, subject));
    }

    @Test
    void requiresACompleteTrustedIdentityForAnUnboundMapping() {
        mapping.setId("unbound");
        deny(current);
        deny(current.withIdentity("tenant", " "));
        AgentRequestContext trusted = current.withIdentity("tenant", "verified");
        assertSame(trusted, AiProxyKeyIdentityResolver.resolve(trusted, mapping, policy, selector));
    }

    @ParameterizedTest
    @CsvSource({"other,selector,key-1", "namespace,other,key-1", "namespace,selector,", "namespace,selector,''"})
    void rejectsMappingsOutsideTheMatchedScopeOrMissingAnId(final String namespace, final String owner, final String id) {
        mapping.setNamespaceId(namespace);
        mapping.setSelectorId(owner);
        mapping.setId(id);
        deny(current.withIdentity("tenant", "subject"));
    }

    @ParameterizedTest
    @CsvSource({",selector", "namespace,''"})
    void rejectsIncompleteSelectorScopeEvenIfTheMappingMatches(final String namespace, final String owner) {
        selector.setNamespaceId(namespace);
        selector.setId(owner);
        mapping.setNamespaceId(namespace);
        mapping.setSelectorId(owner);
        deny(current);
    }

    private void deny(final AgentRequestContext context) {
        AiProxyException failure = assertThrows(AiProxyException.class, () -> AiProxyKeyIdentityResolver.resolve(context, mapping, policy, selector));
        assertEquals(AiProxyException.Kind.ACCESS_DENIED, failure.getKind());
    }
}
