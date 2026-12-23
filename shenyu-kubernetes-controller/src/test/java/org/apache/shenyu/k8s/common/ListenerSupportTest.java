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

package org.apache.shenyu.k8s.common;

import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.Map;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link ListenerSupport}.
 */
public final class ListenerSupportTest {

    @Test
    public void testSelectListenersFiltersBySectionNameAndPort() {
        JsonObject gateway = parse("{\"spec\":{\"listeners\":["
                + "\"non-object\","
                + "{\"name\":\"http-80\",\"port\":80,\"protocol\":\"HTTP\"},"
                + "{\"name\":\"http-9195\",\"port\":9195,\"protocol\":\"HTTP\"},"
                + "{\"name\":\"https-443\",\"port\":443,\"protocol\":\"HTTPS\"}"
                + "]}}");

        assertEquals(3, ListenerSupport.selectListeners(gateway, null).size());
        assertEquals(1, ListenerSupport.selectListeners(gateway, "http-9195").size());
        assertEquals("http-9195", ListenerSupport.nameOf(ListenerSupport.selectListeners(gateway, "http-9195").get(0)));
        assertEquals(1, ListenerSupport.selectListeners(gateway, null, 80L).size());
        assertEquals(1, ListenerSupport.selectListeners(gateway, "http-9195", 9195L).size());
        assertTrue(ListenerSupport.selectListeners(gateway, "http-9195", 80L).isEmpty());
        assertTrue(ListenerSupport.selectListeners(gateway, "missing").isEmpty());
        assertTrue(ListenerSupport.selectListeners(parse("{}"), null).isEmpty());
        assertTrue(ListenerSupport.selectListeners(null, null).isEmpty());
    }

    @Test
    public void testListenerAccessorsPortAndProtocolSupport() {
        JsonObject defaultListener = parse("{\"name\":\"default-http\",\"hostname\":\"api.example.com\"}");
        assertEquals("default-http", ListenerSupport.nameOf(defaultListener));
        assertEquals(GatewayApiConstants.PROTOCOL_HTTP, ListenerSupport.protocolOf(defaultListener));
        assertEquals("api.example.com", ListenerSupport.hostnameOf(defaultListener));
        assertNull(ListenerSupport.portOf(defaultListener));
        assertFalse(ListenerSupport.servesPort(defaultListener, 9195L));
        assertTrue(ListenerSupport.isSupportedProtocol(defaultListener));

        JsonObject httpsListener = parse("{\"name\":\"tls\",\"port\":9195,\"protocol\":\"HTTPS\"}");
        assertEquals(Long.valueOf(9195L), ListenerSupport.portOf(httpsListener));
        assertTrue(ListenerSupport.servesPort(httpsListener, 9195L));
        assertFalse(ListenerSupport.servesPort(httpsListener, 8080L));
        assertFalse(ListenerSupport.isSupportedProtocol(httpsListener));
    }

    @Test
    public void testServesPortWithMappedListenerPorts() {
        JsonObject listener80 = parse("{\"name\":\"http\",\"port\":80,\"protocol\":\"HTTP\"}");
        JsonObject listener443 = parse("{\"name\":\"https\",\"port\":443,\"protocol\":\"HTTP\"}");
        Set<Integer> mapped = Set.of(80);

        assertTrue(ListenerSupport.servesPort(listener80, 9195L, mapped));
        assertFalse(ListenerSupport.servesPort(listener443, 9195L, mapped));
        assertFalse(ListenerSupport.servesPort(listener443, 9195L, Set.of()));
        assertFalse(ListenerSupport.servesPort(parse("{\"name\":\"portless\",\"protocol\":\"HTTP\"}"), 9195L, mapped));
        assertTrue(ListenerSupport.servesPort(parse("{\"port\":9195}"), 9195L, mapped));
    }

    @Test
    public void testAllowsNamespacePolicies() {
        JsonObject defaultSame = parse("{\"name\":\"l1\"}");
        assertTrue(ListenerSupport.allowsNamespace(defaultSame, "gw-ns", "gw-ns"));
        assertFalse(ListenerSupport.allowsNamespace(defaultSame, "app-ns", "gw-ns"));

        JsonObject explicitSame = parse("{\"allowedRoutes\":{\"namespaces\":{\"from\":\"Same\"}}}");
        assertTrue(ListenerSupport.allowsNamespace(explicitSame, "gw-ns", "gw-ns"));
        assertFalse(ListenerSupport.allowsNamespace(explicitSame, "app-ns", "gw-ns"));

        JsonObject allowAll = parse("{\"allowedRoutes\":{\"namespaces\":{\"from\":\"All\"}}}");
        assertTrue(ListenerSupport.allowsNamespace(allowAll, "other-ns", "gw-ns"));

        JsonObject selectorListener = parse("{\"allowedRoutes\":{\"namespaces\":{\"from\":\"Selector\","
                + "\"selector\":{\"matchLabels\":{\"env\":\"prod\"}}}}}");
        assertFalse(ListenerSupport.allowsNamespace(selectorListener, "app-ns", "gw-ns"));
        assertFalse(ListenerSupport.allowsNamespace(selectorListener, "app-ns", "gw-ns", Map.of("env", "dev")));
        assertTrue(ListenerSupport.allowsNamespace(selectorListener, "app-ns", "gw-ns", Map.of("env", "prod")));

        JsonObject unknownFrom = parse("{\"allowedRoutes\":{\"namespaces\":{\"from\":\"Custom\"}}}");
        assertFalse(ListenerSupport.allowsNamespace(unknownFrom, "gw-ns", "gw-ns", Map.of("env", "prod")));
    }

    @Test
    public void testAllowsKindEvaluatesDefaultAndExplicitKinds() {
        assertTrue(ListenerSupport.allowsKind(parse("{}")));
        assertTrue(ListenerSupport.allowsKind(parse("{\"allowedRoutes\":{\"kinds\":[]}}")));
        assertTrue(ListenerSupport.allowsKind(parse("{\"allowedRoutes\":{\"kinds\":[{\"kind\":\"HTTPRoute\"}]}}")));
        assertTrue(ListenerSupport.allowsKind(parse("{\"allowedRoutes\":{\"kinds\":["
                + "\"ignored\","
                + "{\"group\":\"gateway.networking.k8s.io\",\"kind\":\"HTTPRoute\"}"
                + "]}}")));
        assertFalse(ListenerSupport.allowsKind(parse("{\"allowedRoutes\":{\"kinds\":["
                + "{\"group\":\"gateway.networking.k8s.io\",\"kind\":\"TCPRoute\"},"
                + "{\"group\":\"other.group\",\"kind\":\"HTTPRoute\"}"
                + "]}}")));
    }

    @Test
    public void testIntersectHostnamesCoversExactWildcardAndDisjointCases() {
        assertEquals(List.of("a.example.com"), ListenerSupport.intersectHostnames(null, List.of("a.example.com")));
        assertEquals(List.of("*.example.com"), ListenerSupport.intersectHostnames("*.example.com", List.of()));
        assertEquals(List.of("api.example.com"), ListenerSupport.intersectHostnames("api.example.com", List.of("api.example.com")));
        assertNull(ListenerSupport.intersectHostnames("api.example.com", List.of("other.example.com")));

        assertEquals(List.of("api.example.com"),
                ListenerSupport.intersectHostnames("*.example.com", List.of("api.example.com", "example.com")));
        assertEquals(List.of("api.example.com"),
                ListenerSupport.intersectHostnames("api.example.com", List.of("*.example.com")));
        assertNull(ListenerSupport.intersectHostnames("example.com", List.of("*.example.com")));

        assertEquals(List.of("*.api.example.com"),
                ListenerSupport.intersectHostnames("*.example.com", List.of("*.api.example.com")));
        assertEquals(List.of("*.api.example.com"),
                ListenerSupport.intersectHostnames("*.api.example.com", List.of("*.example.com")));
        assertNull(ListenerSupport.intersectHostnames("*.foo.com", List.of("*.bar.com")));

        assertEquals(List.of("a.example.com", "b.example.com"),
                ListenerSupport.intersectHostnames("*.example.com", List.of("a.example.com", "a.example.com", "b.example.com")));
    }

    private static JsonObject parse(final String json) {
        return JsonParser.parseString(json).getAsJsonObject();
    }
}
