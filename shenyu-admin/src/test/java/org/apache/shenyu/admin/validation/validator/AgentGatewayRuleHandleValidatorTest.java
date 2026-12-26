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

package org.apache.shenyu.admin.validation.validator;

import org.apache.shenyu.admin.exception.ShenyuAdminException;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Tests for agent gateway rule handle validation at the Admin write boundary.
 */
public final class AgentGatewayRuleHandleValidatorTest {

    @Test
    void shouldOnlyEnableProgressOnExplicitSseTools() {
        String handle = """
                {"trafficType":"mcp","mcp":{"allowedTools":["remote.read"],"progressTools":["%s"],"responseMode":"%s"}}
                """;
        assertDoesNotThrow(() -> AgentGatewayRuleHandleValidator.validate(handle.formatted("remote.read", "sse")));
        assertThrows(ShenyuAdminException.class, () -> AgentGatewayRuleHandleValidator.validate(handle.formatted("remote.read", "json")));
        assertThrows(ShenyuAdminException.class, () -> AgentGatewayRuleHandleValidator.validate(handle.formatted("remote.other", "sse")));
    }

    @Test
    public void testValidHandles() {
        assertDoesNotThrow(() -> AgentGatewayRuleHandleValidator.validate("{\"trafficType\":\"LLM\"}"));
        assertDoesNotThrow(() -> AgentGatewayRuleHandleValidator.validate("{\"trafficType\":\"LLM\",\"responseRequestId\":false}"));
        assertDoesNotThrow(() -> AgentGatewayRuleHandleValidator.validate("{\"trafficType\":\"mcp\",\"mcp\":{}}"));
        assertDoesNotThrow(() -> AgentGatewayRuleHandleValidator.validate("{\"trafficType\":\"mcp\",\"mcp\":{\"allowedTools\":[\"read\"],\"responseMode\":\"sse\"}}"));
    }

    @ParameterizedTest
    @ValueSource(strings = {
        "",
        "not-json",
        "[]",
        "{}",
        "{\"trafficType\":\"MCP\"}",
        "{\"trafficType\":null}",
        "{\"trafficType\":true}",
        "{\"trafficType\":\"LLM\",\"responseRequestId\":\"true\"}",
        "{\"trafficType\":\"LLM\",\"responseRequestId\":null}",
        "{\"trafficType\":\"LLM\",\"extra\":42}",
        "{\"trafficType\":\"mcp\"}",
        "{\"trafficType\":\"mcp\",\"mcp\":null}",
        "{\"trafficType\":\"mcp\",\"mcp\":{\"future\":true}}",
        "{\"trafficType\":\"mcp\",\"mcp\":{\"timeoutMs\":0}}",
        "{\"trafficType\":\"mcp\",\"mcp\":{\"allowedTools\":[\"*\"]}}",
        "{\"trafficType\":\"LLM\",\"mcp\":{}}"
    })
    public void testInvalidHandles(final String handle) {
        assertThrows(ShenyuAdminException.class, () -> AgentGatewayRuleHandleValidator.validate(handle));
    }

    @Test
    public void testNullHandle() {
        assertThrows(ShenyuAdminException.class, () -> AgentGatewayRuleHandleValidator.validate(null));
    }

    @Test
    public void testResourcePermissions() {
        assertDoesNotThrow(() -> AgentGatewayRuleHandleValidator.validate("{\"trafficType\":\"mcp\",\"mcp\":{\"allowedResources\":[\"orders.status\"]}}"));
        for (String value : new String[] {"null", "[\"*\"]", "[\"orders.status\",\"orders.status\"]"}) {
            assertThrows(ShenyuAdminException.class, () -> AgentGatewayRuleHandleValidator.validate("{\"trafficType\":\"mcp\",\"mcp\":{\"allowedResources\":" + value + "}}"));
        }
    }

    @Test
    public void testPromptPermissionsShareStrictGatewayValidation() {
        assertDoesNotThrow(() -> AgentGatewayRuleHandleValidator.validate("{\"trafficType\":\"mcp\",\"mcp\":{\"allowedPrompts\":[\"first.summary\"]}}"));
        for (String value : new String[] {"null", "[\"*\"]", "[\"first.summary\",\"first.summary\"]", "[\"bad/name\"]"}) {
            assertThrows(ShenyuAdminException.class, () -> AgentGatewayRuleHandleValidator.validate("{\"trafficType\":\"mcp\",\"mcp\":{\"allowedPrompts\":" + value + "}}"));
        }
    }

    @Test
    public void testValidConfiguredHttpTool() {
        assertDoesNotThrow(() -> AgentGatewayRuleHandleValidator.validate("""
                {"trafficType":"mcp","mcp":{"allowedTools":["lookup"],"httpTools":{"lookup":{
                "description":"HTTP lookup","inputSchema":{"type":"object","properties":{}},
                "requestConfig":{"requestTemplate":{"method":"GET","url":"/orders/status"},"argsPosition":{}}}}}}
                """));
    }

    @ParameterizedTest
    @ValueSource(strings = {"null", "[]", "{\"foreign\":{}}", "{\"lookup\":{\"future\":true}}"})
    public void testInvalidConfiguredHttpTool(final String plans) {
        String handle = "{\"trafficType\":\"mcp\",\"mcp\":{\"allowedTools\":[\"lookup\"],\"httpTools\":" + plans + "}}";
        assertThrows(ShenyuAdminException.class, () -> AgentGatewayRuleHandleValidator.validate(handle));
    }

    @Test
    public void testValidStructuredContentDeletion() {
        assertDoesNotThrow(() -> AgentGatewayRuleHandleValidator.validate("{\"trafficType\":\"mcp\",\"mcp\":{\"allowedTools\":[\"crm.profile\"],"
                + "\"structuredContentRemovals\":{\"crm.profile\":[\"/secret\"]}}}"));
    }

    @ParameterizedTest
    @ValueSource(strings = {"null", "[]", "{\"crm.profile\":[]}", "{\"other.profile\":[\"/secret\"]}",
            "{\"crm.profile\":[\"secret\"]}", "{\"crm.profile\":[\"/a~2\"]}", "{\"crm.profile\":[\"/secret\",\"/secret\"]}"})
    public void testInvalidStructuredContentDeletion(final String deletion) {
        String handle = "{\"trafficType\":\"mcp\",\"mcp\":{\"allowedTools\":[\"crm.profile\"],\"structuredContentRemovals\":" + deletion + "}}";
        assertThrows(ShenyuAdminException.class, () -> AgentGatewayRuleHandleValidator.validate(handle));
    }
}
