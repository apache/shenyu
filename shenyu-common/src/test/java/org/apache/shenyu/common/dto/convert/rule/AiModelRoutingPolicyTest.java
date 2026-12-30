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

package org.apache.shenyu.common.dto.convert.rule;

import org.apache.shenyu.common.utils.GsonUtils;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class AiModelRoutingPolicyTest {

    private static final String POLICY = """
            {"revision":3,"targets":{"west":{"provider":"OpenAI","baseUrl":"https://west.example/v1","model":"gpt-a",
            "credentialRef":"service/key","credentialVersion":"v1","enabled":true,"cooldownMillis":2000,
            "protocols":["openai-chat"],"capabilities":["TEXT_INPUT","TEXT_OUTPUT","JSON_SCHEMA"]}},
            "tenants":{"blue":{"assistant":{"west":2}}}}
            """;

    @Test
    void shouldPublishIdenticalImmutablePoliciesForAdminAndGateway() {
        String handle = "{\"modelRouting\":" + POLICY + "}";
        AiModelRoutingPolicy snapshot = AiModelRoutingPolicy.fromHandle(handle);
        assertEquals(snapshot, GsonUtils.getInstance().fromJson(handle, AiProxyHandle.class).getModelRouting());
        assertTrue(snapshot.proxyKeyIdentities().isEmpty());
        assertEquals(2, snapshot.tenants().get("blue").get("assistant").get("west"));
        assertThrows(UnsupportedOperationException.class, () -> snapshot.tenants().get("blue").get("assistant").clear());
        assertThrows(UnsupportedOperationException.class, () -> snapshot.targets().get("west").capabilities().clear());
        assertFalse(snapshot.toString().contains("service/key"));
        assertFalse(snapshot.targets().get("west").toString().contains("service/key"));
        assertNull(AiModelRoutingPolicy.fromHandle("{\"model\":\"gpt-a\"}"));
    }

    @Test
    void shouldPublishSelectorLocalProxyKeyIdentityBindings() {
        String handle = withBindings("{\"key-1\":{\"tenant\":\"blue\",\"subject\":\"caller@example.org\"}}");
        AiModelRoutingPolicy snapshot = AiModelRoutingPolicy.fromHandle(handle);
        assertEquals(snapshot, AiProxyHandle.fromSelectorHandle(handle).getModelRouting());
        assertEquals(new AiModelRoutingPolicy.ProxyKeyIdentity("blue", "caller@example.org"), snapshot.proxyKeyIdentities().get("key-1"));
        assertThrows(UnsupportedOperationException.class, () -> snapshot.proxyKeyIdentities().clear());
    }

    @ParameterizedTest
    @ValueSource(strings = {"null", "[]", "{\"bad id\":{\"tenant\":\"blue\",\"subject\":\"caller\"}}",
        "{\"id\":{\"tenant\":\"other\",\"subject\":\"caller\"}}", "{\"id\":{\"tenant\":\"blue\"}}",
        "{\"id\":{\"tenant\":\"blue\",\"subject\":\"\"}}", "{\"id\":{\"tenant\":\"blue\",\"subject\":123}}",
        "{\"id\":{\"tenant\":\"blue\",\"subject\":\"one\",\"subject\":\"two\"}}",
        "{\"id\":{\"tenant\":\"blue\",\"subject\":\"caller\",\"extra\":true}}"})
    void shouldRejectMalformedOrUnscopedBindings(final String bindings) {
        IllegalArgumentException failure = assertThrows(IllegalArgumentException.class, () -> AiModelRoutingPolicy.fromHandle(withBindings(bindings)));
        assertEquals("Invalid AI virtual-model policy", failure.getMessage());
    }

    @Test
    void shouldRequireConvertedModeWithProxyKeyAdmission() {
        String handle = withBindings("{\"key-1\":{\"tenant\":\"blue\",\"subject\":\"caller\"}}");
        String disabled = handle.replace("true", "false");
        assertThrows(IllegalArgumentException.class, () -> AiModelRoutingPolicy.fromHandle(disabled));
        assertThrows(IllegalArgumentException.class, () -> AiProxyHandle.fromSelectorHandle(disabled));
        assertThrows(IllegalArgumentException.class, () -> AiProxyHandle.fromSelectorHandle("{\"mode\":\"passthrough\"," + handle.substring(1)));
    }

    private String withBindings(final String bindings) {
        return "{\"proxyEnabled\":\"true\",\"modelRouting\":{\"revision\":1,\"targets\":{},\"tenants\":{\"blue\":{}},\"proxyKeyIdentities\":" + bindings + "}}";
    }

    @ParameterizedTest
    @ValueSource(strings = {"\"west\":2|\"absent\":2", "\"west\":2|\"west\":0", "\"west\":2|\"west\":1.5",
        "\"revision\":3|\"revision\":0", "\"revision\":3|\"revision\":\"3\"", "\"enabled\":true|\"enabled\":\"true\"",
        "https://west.example/v1|https://west.example/v1?secret=key", "OpenAI|UnknownProvider", "OpenAI|DeepSeek",
        "JSON_SCHEMA|UNSUPPORTED", "\"credentialVersion\":\"v1\"|\"credentialVersion\":null",
        "\"credentialVersion\":\"v1\"|\"apiKey\":\"secret\""})
    void shouldRejectInvalidOrAmbiguousPoliciesBeforePublication(final String replacement) {
        String[] parts = replacement.split("\\|");
        String handle = "{\"modelRouting\":" + POLICY.replace(parts[0], parts[1]) + "}";
        IllegalArgumentException failure = assertThrows(IllegalArgumentException.class, () -> AiModelRoutingPolicy.fromHandle(handle));
        assertEquals("Invalid AI virtual-model policy", failure.getMessage());
    }

    @ParameterizedTest
    @ValueSource(strings = {"\"requestBodyOverrides\":{\"model\":{\"set\":\"other\"}}", "\"apiKey\":\"not-a-credential-source\"",
        "\"dynamicFallbackEnabled\":true", "\"fallbackEnabled\":\"true\"", "\"fallbackConfig\":{\"model\":\"other\"}"})
    void shouldRejectConflictingLegacyRoutes(final String option) {
        String handle = "{\"modelRouting\":" + POLICY + "," + option + "}";
        assertThrows(IllegalArgumentException.class, () -> AiModelRoutingPolicy.fromHandle(handle));
    }

    @Test
    void shouldBoundSelectorBytesAndSupportExplicitWithdrawal() {
        String handle = "{\"modelRouting\":{\"revision\":4,\"targets\":{},\"tenants\":{}}";
        assertEquals(4, AiModelRoutingPolicy.fromHandle(handle + "}").revision());
        assertThrows(IllegalArgumentException.class, () -> AiModelRoutingPolicy.fromHandle(handle + ",\"padding\":\"" + "文".repeat(1400) + "\"}"));
    }
}
