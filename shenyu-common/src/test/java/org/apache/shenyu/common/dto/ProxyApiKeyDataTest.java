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

package org.apache.shenyu.common.dto;

import org.junit.jupiter.api.Test;

import java.util.Properties;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link ProxyApiKeyData} and {@link ProxySelectorData}.
 */
final class ProxyApiKeyDataTest {

    @Test
    void testProxyApiKeyDataBuilderMutatorsAndEquality() {
        final ProxyApiKeyData built = ProxyApiKeyData.builder()
                .id("key-1")
                .realApiKey("sk-real-secret")
                .proxyApiKey("pk-gateway-1")
                .description("team alpha")
                .enabled(true)
                .namespaceId("ns-ai")
                .selectorId("sel-ai-1")
                .build();

        ProxyApiKeyData manual = new ProxyApiKeyData();
        manual.setId("key-1");
        manual.setRealApiKey("sk-real-secret");
        manual.setProxyApiKey("pk-gateway-1");
        manual.setDescription("team alpha");
        manual.setEnabled(true);
        manual.setNamespaceId("ns-ai");
        manual.setSelectorId("sel-ai-1");

        assertEquals("key-1", built.getId());
        assertEquals("sk-real-secret", built.getRealApiKey());
        assertEquals("pk-gateway-1", built.getProxyApiKey());
        assertEquals("team alpha", built.getDescription());
        assertTrue(built.getEnabled());
        assertEquals("ns-ai", built.getNamespaceId());
        assertEquals("sel-ai-1", built.getSelectorId());

        assertEquals(built, built);
        assertEquals(built, manual);
        assertEquals(built.hashCode(), manual.hashCode());
        assertNotEquals(built, null);
        assertNotEquals(built, "other");

        manual.setEnabled(false);
        assertNotEquals(built, manual);
    }

    @Test
    void testProxySelectorDataDefaultPropsAndMutators() {
        ProxySelectorData selectorData = new ProxySelectorData();
        assertNotNull(selectorData.getProps());
        assertTrue(selectorData.getProps().isEmpty());

        Properties customProps = new Properties();
        customProps.setProperty("bossGroupThreadCount", "2");
        selectorData.setId("ps-1");
        selectorData.setName("tcp-proxy");
        selectorData.setPluginName("tcp");
        selectorData.setType("tcp");
        selectorData.setForwardPort(9527);
        selectorData.setNamespaceId("ns-tcp");
        selectorData.setProps(customProps);

        assertEquals("ps-1", selectorData.getId());
        assertEquals("tcp-proxy", selectorData.getName());
        assertEquals("tcp", selectorData.getPluginName());
        assertEquals("tcp", selectorData.getType());
        assertEquals(9527, selectorData.getForwardPort());
        assertEquals("ns-tcp", selectorData.getNamespaceId());
        assertEquals("2", selectorData.getProps().getProperty("bossGroupThreadCount"));
    }
}
