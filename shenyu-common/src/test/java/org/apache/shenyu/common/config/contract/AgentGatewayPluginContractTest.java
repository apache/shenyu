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

package org.apache.shenyu.common.config.contract;

import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AgentGatewayPluginContract}.
 */
final class AgentGatewayPluginContractTest {

    private final AgentGatewayPluginContract provider = new AgentGatewayPluginContract();

    @Test
    void testContractDescriptorMetadata() {
        ConfigurationContract contract = provider.contract();
        assertEquals("agentGateway", contract.plugin());
        assertEquals(ConfigurationScope.PLUGIN, contract.scope());
        assertEquals("1", contract.version());
        assertFalse(contract.structuralValidation());
        assertEquals(ConfigurationContract.UnknownFields.SEMANTIC_VALIDATOR, contract.unknownFields());
        assertTrue(contract.fields().containsKey("aggregation"));
        assertEquals(ConfigurationContract.Type.OBJECT, contract.fields().get("aggregation").type());
        assertEquals("local-only", contract.operations().get("missing"));
        assertEquals("invalid", contract.operations().get("explicitNull"));
    }

    @Test
    void testValidateSemanticAcceptsLocalOnlyAndRejectsMalformedConfigWithoutLeakingSecrets() {
        assertTrue(provider.validateSemantic(null).isEmpty());
        assertTrue(provider.validateSemantic("").isEmpty());
        assertTrue(provider.validateSemantic("   ").isEmpty());
        assertTrue(provider.validateSemantic("{}").isEmpty());

        List<ConfigurationViolation> violations = provider.validateSemantic("{\"aggregation\":\"SECRET-TOKEN-VALUE\"}");
        assertEquals(1, violations.size());
        assertEquals("$", violations.get(0).path());
        assertEquals(ConfigurationViolation.Code.SEMANTIC_INVALID, violations.get(0).code());
        assertFalse(violations.toString().contains("SECRET-TOKEN-VALUE"));
    }
}
