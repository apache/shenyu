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

import org.apache.shenyu.common.enums.AiModelProviderEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.junit.jupiter.api.Test;

import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AiProxyHandle}.
 */
final class AiProxyHandleTest {

    @Test
    void testDefaultInstance() {
        AiProxyHandle handle = AiProxyHandle.newDefaultInstance();
        assertEquals(AiModelProviderEnum.OPEN_AI.getName(), handle.getProvider());
        assertEquals("https://api.openai.com", handle.getBaseUrl());
        assertEquals("your-api-key", handle.getApiKey());
        assertEquals("gpt-4o-mini", handle.getModel());
        assertEquals(0.8, handle.getTemperature());
        assertFalse(handle.getStream());
        assertEquals("openai-chat", handle.getProtocol());
        assertFalse(handle.getDynamicFallbackEnabled());
        assertEquals(Collections.emptyMap(), handle.getFallbackTargets());
        assertNotNull(handle.getFallbackConfig());
    }

    @Test
    void bearerKeysRequireConvertedProxyAuthentication() {
        AiProxyHandle legacy = AiProxyHandle.fromSelectorHandle("{\"proxyEnabled\":\"true\"}");
        AiProxyHandle enabled = AiProxyHandle.fromSelectorHandle("{\"proxyEnabled\":\"true\",\"proxyBearerEnabled\":true}");
        assertFalse(legacy.isProxyBearerEnabled());
        assertTrue(enabled.isProxyBearerEnabled());
        assertNotEquals(legacy, enabled);
        assertNotEquals(legacy.hashCode(), enabled.hashCode());
        assertThrows(IllegalArgumentException.class, () -> AiProxyHandle.fromSelectorHandle("{\"proxyBearerEnabled\":true}"));
        assertThrows(IllegalArgumentException.class, () -> AiProxyHandle.fromSelectorHandle(
                "{\"mode\":\"passthrough\",\"baseUrl\":\"https://vendor.example\",\"proxyEnabled\":\"true\",\"proxyBearerEnabled\":true}"));
    }

    @Test
    void testMaskApiKeyBoundaries() {
        assertNull(AiProxyHandle.maskApiKey(null));
        assertEquals("", AiProxyHandle.maskApiKey(""));
        assertEquals("a***", AiProxyHandle.maskApiKey("a"));
        assertEquals("a***", AiProxyHandle.maskApiKey("abcd"));
        assertEquals("a***e", AiProxyHandle.maskApiKey("abcde"));
        assertEquals("a***g", AiProxyHandle.maskApiKey("abcdefg"));
        assertEquals("123****5678", AiProxyHandle.maskApiKey("12345678"));
        assertEquals("sk-****9999", AiProxyHandle.maskApiKey("sk-secret-key-9999"));
    }

    @Test
    void modelDiscoveryRequiresAnExplicitOptInOnARoutedSelector() {
        String policy = "\"modelRouting\":{\"revision\":1,\"targets\":{},\"tenants\":{}}";
        AiProxyHandle legacy = AiProxyHandle.fromSelectorHandle("{" + policy + "}");
        AiProxyHandle enabled = AiProxyHandle.fromSelectorHandle("{" + policy + ",\"modelDiscoveryEnabled\":true}");
        assertFalse(legacy.isModelDiscoveryEnabled());
        assertTrue(enabled.isModelDiscoveryEnabled());
        assertNotEquals(legacy, enabled);
        assertNotEquals(legacy.hashCode(), enabled.hashCode());
        assertThrows(IllegalArgumentException.class, () -> AiProxyHandle.fromSelectorHandle("{\"modelDiscoveryEnabled\":true}"));
        assertThrows(IllegalArgumentException.class, () -> AiProxyHandle.fromSelectorHandle(
                "{" + policy + ",\"mode\":\"passthrough\",\"baseUrl\":\"https://vendor.example\",\"modelDiscoveryEnabled\":true}"));
    }

    @Test
    void equalityAndHashCodeIncludeTheRoutingPolicy() {
        String source = "{\"modelRouting\":{\"revision\":1,\"targets\":{},\"tenants\":{}}}";
        AiProxyHandle first = AiProxyHandle.fromSelectorHandle(source);
        AiProxyHandle second = AiProxyHandle.fromSelectorHandle(source);
        assertEquals(first, second);
        assertEquals(first.hashCode(), second.hashCode());

        second.setModelRouting(new AiModelRoutingPolicy(2, Map.of(), Map.of()));
        assertNotEquals(first, second);
        assertNotEquals(first.hashCode(), second.hashCode());
    }

    @Test
    void testToStringMasksSecretsInHandleAndFallbackConfig() {
        AiProxyHandle handle = new AiProxyHandle();
        handle.setProvider("OpenAI");
        handle.setBaseUrl("https://api.openai.com");
        handle.setApiKey("sk-primary-secret-1234");
        handle.setModel("gpt-4o");
        AiProxyHandle.FallbackConfig fallback = new AiProxyHandle.FallbackConfig();
        fallback.setProvider("Anthropic");
        fallback.setApiKey("sk-fallback-secret-5678");
        handle.setFallbackConfig(fallback);
        handle.setRequestBodyOverrides(Map.of("openai-chat", Map.of("seed", 42)));

        String text = handle.toString();
        assertFalse(text.contains("sk-primary-secret-1234"));
        assertFalse(text.contains("sk-fallback-secret-5678"));
        assertTrue(text.contains("sk-****1234"));
        assertTrue(text.contains("sk-****5678"));
        assertTrue(text.contains("openai-chat"));
    }

    @Test
    void testNormalizeWhenFallbackDisabledClearsFallbackConfig() {
        String json = "{\"provider\":\"OpenAI\",\"fallbackEnabled\":\"false\","
                + "\"fallbackConfig\":{\"provider\":\"Backup\",\"model\":\"gpt-3.5\"}}";
        AiProxyHandle handle = GsonUtils.getInstance().fromJson(json, AiProxyHandle.class);
        assertNotNull(handle.getFallbackConfig());
        assertSame(handle, handle.normalize());
        assertNull(handle.getFallbackConfig());

        AiProxyHandle unsetHandle = new AiProxyHandle();
        unsetHandle.setFallbackConfig(new AiProxyHandle.FallbackConfig());
        unsetHandle.normalize();
        assertNull(unsetHandle.getFallbackConfig());
    }

    @Test
    void testNormalizeAssemblesFallbackConfigFromFlatFields() {
        String json = "{\"fallbackEnabled\":\"TRUE\",\"fallbackProvider\":\"DeepSeek\","
                + "\"fallbackBaseUrl\":\"https://api.deepseek.com\",\"fallbackApiKey\":\"ds-secret-key\","
                + "\"fallbackModel\":\"deepseek-chat\",\"fallbackTemperature\":0.3,\"fallbackMaxTokens\":2048}";
        AiProxyHandle handle = GsonUtils.getInstance().fromJson(json, AiProxyHandle.class).normalize();
        AiProxyHandle.FallbackConfig fallback = handle.getFallbackConfig();
        assertNotNull(fallback);
        assertEquals("DeepSeek", fallback.getProvider());
        assertEquals("https://api.deepseek.com", fallback.getBaseUrl());
        assertEquals("ds-secret-key", fallback.getApiKey());
        assertEquals("deepseek-chat", fallback.getModel());
        assertEquals(0.3, fallback.getTemperature());
        assertEquals(2048, fallback.getMaxTokens());
    }

    @Test
    void testNormalizePreservesNestedFallbackFieldsWhenFlatFieldsAreBlank() {
        String json = "{\"fallbackEnabled\":\"true\",\"fallbackProvider\":\"\",\"fallbackBaseUrl\":\"\","
                + "\"fallbackApiKey\":\"\",\"fallbackModel\":\"\","
                + "\"fallbackConfig\":{\"provider\":\"ExistingProvider\",\"baseUrl\":\"https://existing\","
                + "\"apiKey\":\"existing-key\",\"model\":\"existing-model\",\"temperature\":0.5,\"maxTokens\":512}}";
        AiProxyHandle handle = GsonUtils.getInstance().fromJson(json, AiProxyHandle.class).normalize();
        AiProxyHandle.FallbackConfig fallback = handle.getFallbackConfig();
        assertNotNull(fallback);
        assertEquals("ExistingProvider", fallback.getProvider());
        assertEquals("https://existing", fallback.getBaseUrl());
        assertEquals("existing-key", fallback.getApiKey());
        assertEquals("existing-model", fallback.getModel());
        assertEquals(0.5, fallback.getTemperature());
        assertEquals(512, fallback.getMaxTokens());
    }

    @Test
    void testFallbackTargetsDefensiveCopyAndNullSafety() {
        AiProxyHandle handle = new AiProxyHandle();
        Map<String, AiProxyHandle.FallbackConfig> source = new LinkedHashMap<>();
        AiProxyHandle.FallbackConfig target = new AiProxyHandle.FallbackConfig();
        target.setModel("claude-3-5-sonnet");
        source.put("secondary", target);

        handle.setFallbackTargets(source);
        source.put("mutated", new AiProxyHandle.FallbackConfig());
        assertEquals(1, handle.getFallbackTargets().size());
        assertEquals("claude-3-5-sonnet", handle.getFallbackTargets().get("secondary").getModel());

        handle.setFallbackTargets(null);
        assertEquals(Collections.emptyMap(), handle.getFallbackTargets());
    }

    @Test
    void testAccessorsEqualsAndHashCode() {
        AiProxyHandle first = buildPopulatedHandle();
        AiProxyHandle second = buildPopulatedHandle();

        assertEquals(first, first);
        assertEquals(first, second);
        assertEquals(first.hashCode(), second.hashCode());
        assertNotEquals(first, null);
        assertNotEquals(first, "other");

        assertEquals("cred-ref-1", first.getCredentialRef());
        assertEquals("v2", first.getCredentialVersion());
        assertEquals(4096, first.getMaxTokens());
        assertTrue(first.getStream());
        assertTrue(first.getDynamicFallbackEnabled());
        assertTrue(first.getRequestBodyForceOverride());
        assertEquals("anthropic-messages", first.getProtocol());
        assertEquals("true", first.getProxyEnabled());
        assertNotNull(first.getStructuredOutput());

        second.setCredentialVersion("v3");
        assertNotEquals(first, second);

        AiProxyHandle.FallbackConfig fc1 = first.getFallbackConfig();
        AiProxyHandle.FallbackConfig fc2 = new AiProxyHandle.FallbackConfig();
        fc2.setProvider(fc1.getProvider());
        fc2.setBaseUrl(fc1.getBaseUrl());
        fc2.setApiKey(fc1.getApiKey());
        fc2.setModel(fc1.getModel());
        fc2.setTemperature(fc1.getTemperature());
        fc2.setMaxTokens(fc1.getMaxTokens());
        assertEquals(fc1, fc1);
        assertEquals(fc1, fc2);
        assertEquals(fc1.hashCode(), fc2.hashCode());
        assertNotEquals(fc1, null);
        assertNotEquals(fc1, "other");
        fc2.setModel("different");
        assertNotEquals(fc1, fc2);
    }

    private AiProxyHandle buildPopulatedHandle() {
        AiProxyHandle handle = new AiProxyHandle();
        handle.setProvider("OpenAI");
        handle.setBaseUrl("https://api.openai.com");
        handle.setApiKey("sk-test-12345678");
        handle.setCredentialRef("cred-ref-1");
        handle.setCredentialVersion("v2");
        handle.setModel("gpt-4o");
        handle.setTemperature(0.2);
        handle.setMaxTokens(4096);
        handle.setStream(true);
        handle.setProtocol("anthropic-messages");
        handle.setDynamicFallbackEnabled(true);
        handle.setRequestBodyForceOverride(true);
        handle.setRequestBodyOverrides(Map.of("openai-chat", Map.of("top_p", 0.9)));
        handle.setProxyEnabled("true");

        AiStructuredOutputConfig structuredOutput = new AiStructuredOutputConfig();
        structuredOutput.setSchema("{\"type\":\"object\"}");
        handle.setStructuredOutput(structuredOutput);

        AiProxyHandle.FallbackConfig fallback = new AiProxyHandle.FallbackConfig();
        fallback.setProvider("Backup");
        fallback.setBaseUrl("https://backup.example.com");
        fallback.setApiKey("bk-key-12345678");
        fallback.setModel("backup-model");
        fallback.setTemperature(0.4);
        fallback.setMaxTokens(1024);
        handle.setFallbackConfig(fallback);
        handle.setFallbackTargets(Map.of("backup", fallback));
        return handle;
    }
}
