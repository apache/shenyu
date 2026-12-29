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

package org.apache.shenyu.k8s.cache;

import io.kubernetes.client.openapi.models.V1ServiceBackendPort;
import org.apache.shenyu.k8s.common.BackendTarget;
import org.apache.shenyu.k8s.common.IngressBackendPort;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link IngressSelectorCache}.
 */
public final class IngressSelectorCacheTest {

    private static final String TEST_NS = "selector-cache-test-ns";

    private static final String TEST_INGRESS = "selector-cache-ingress";

    private final IngressSelectorCache cache = IngressSelectorCache.getInstance();

    @AfterEach
    public void tearDown() {
        cache.remove(TEST_NS, TEST_INGRESS, "divide");
        cache.remove(TEST_NS, TEST_INGRESS, "contextPath");
        cache.remove("other", TEST_INGRESS, "divide");
        cache.remove("ns-a", "b", "divide");
        cache.remove("ns", "a-b", "divide");
    }

    @Test
    public void testPutGetAppendAndRemoveSelectorsByPlugin() {
        assertSame(cache, IngressSelectorCache.getInstance());
        assertNull(cache.get(TEST_NS, TEST_INGRESS, "divide"));

        cache.put(TEST_NS, TEST_INGRESS, "divide", "sel-1");
        cache.put(TEST_NS, TEST_INGRESS, "divide", "sel-2");
        assertEquals(List.of("sel-1", "sel-2"), cache.get(TEST_NS, TEST_INGRESS, "divide"));
        assertNull(cache.get(TEST_NS, TEST_INGRESS, "contextPath"));

        List<String> previous = cache.put(TEST_NS, TEST_INGRESS, "divide", List.of("sel-3"));
        assertEquals(List.of("sel-1", "sel-2"), previous);
        assertEquals(List.of("sel-3"), cache.get(TEST_NS, TEST_INGRESS, "divide"));

        assertEquals(List.of("sel-3"), cache.remove(TEST_NS, TEST_INGRESS, "divide"));
        assertNull(cache.get(TEST_NS, TEST_INGRESS, "divide"));
    }

    @Test
    public void testSelectorOwnershipIsScopedToIngressAndReplacedWithIds() {
        cache.put(TEST_NS, TEST_INGRESS, "divide", "route");
        cache.put(TEST_NS, TEST_INGRESS, "divide", "path", "contextPath");
        cache.put("other", TEST_INGRESS, "divide", "other-path", "contextPath");

        assertEquals(List.of("route", "path"), cache.get(TEST_NS, TEST_INGRESS, "divide"));
        assertEquals(Map.of("route", "divide", "path", "contextPath"), cache.getSelectorPlugins(TEST_NS, TEST_INGRESS, "divide"));
        cache.put(TEST_NS, TEST_INGRESS, "divide", List.of("replacement"));
        assertEquals(Map.of("replacement", "divide"), cache.getSelectorPlugins(TEST_NS, TEST_INGRESS, "divide"));

        cache.remove(TEST_NS, TEST_INGRESS, "divide");
        assertTrue(cache.getSelectorPlugins(TEST_NS, TEST_INGRESS, "divide").isEmpty());
        assertEquals(Map.of("other-path", "contextPath"), cache.getSelectorPlugins("other", TEST_INGRESS, "divide"));
    }

    @Test
    public void testCleanupMatchesBothIdAndOwner() {
        cache.put(TEST_NS, TEST_INGRESS, "divide", "route", null);
        cache.put(TEST_NS, TEST_INGRESS, "divide", "path", "contextPath");
        Map<String, String> snapshot = cache.getSelectorPlugins(TEST_NS, TEST_INGRESS, "divide");
        assertEquals("divide", snapshot.get("route"));

        cache.put(TEST_NS, TEST_INGRESS, "divide", "path", "divide");
        cache.removeCleanedSelectors(TEST_NS, TEST_INGRESS, "divide", snapshot);

        assertEquals(Map.of("path", "divide"), cache.getSelectorPlugins(TEST_NS, TEST_INGRESS, "divide"));
    }

    @Test
    public void testGetBindingsExcludesUnboundEntriesAndRetainsPrimaryAndFallback() {
        BackendTarget primary = new BackendTarget("svc-a", IngressBackendPort.from(new V1ServiceBackendPort().number(80)));
        BackendTarget fallback = new BackendTarget("svc-a", IngressBackendPort.from(new V1ServiceBackendPort().number(9090)));
        IngressSelectorCache.SelectorBinding binding = new IngressSelectorCache.SelectorBinding("divide", primary, fallback);

        cache.put(TEST_NS, TEST_INGRESS, "divide", "unbound-sel");
        cache.put(TEST_NS, TEST_INGRESS, "divide", "ctx-sel", "contextPath");
        cache.putBinding(TEST_NS, TEST_INGRESS, "divide", "bound-sel", binding);
        cache.putBinding(TEST_NS, TEST_INGRESS, "divide", "null-primary-sel", new IngressSelectorCache.SelectorBinding("contextPath", null, fallback));

        assertEquals(List.of("unbound-sel", "ctx-sel", "bound-sel", "null-primary-sel"), cache.get(TEST_NS, TEST_INGRESS, "divide"));
        Map<String, IngressSelectorCache.SelectorBinding> bindings = cache.getBindings(TEST_NS, TEST_INGRESS, "divide");
        assertEquals(Map.of("bound-sel", binding), bindings);
        assertEquals(Map.of("unbound-sel", "divide", "ctx-sel", "contextPath", "bound-sel", "divide", "null-primary-sel", "contextPath"),
                cache.getSelectorPlugins(TEST_NS, TEST_INGRESS, "divide"));
        assertTrue(binding.references("svc-a"));
        assertFalse(binding.references("svc-b"));
        assertFalse(binding.references(null));
    }

    @Test
    public void testPutListPreservesExistingBindingsForRetainedIds() {
        BackendTarget target = new BackendTarget("svc-a", IngressBackendPort.from(new V1ServiceBackendPort().number(8080)));
        IngressSelectorCache.SelectorBinding binding = new IngressSelectorCache.SelectorBinding("divide", target, null);
        cache.putBinding(TEST_NS, TEST_INGRESS, "divide", "keep-sel", binding);
        cache.putBinding(TEST_NS, TEST_INGRESS, "divide", "drop-sel", binding);

        cache.put(TEST_NS, TEST_INGRESS, "divide", List.of("keep-sel", "new-sel"));

        assertEquals(List.of("keep-sel", "new-sel"), cache.get(TEST_NS, TEST_INGRESS, "divide"));
        assertEquals(Map.of("keep-sel", binding), cache.getBindings(TEST_NS, TEST_INGRESS, "divide"));
        assertEquals(Map.of("keep-sel", "divide", "new-sel", "divide"), cache.getSelectorPlugins(TEST_NS, TEST_INGRESS, "divide"));
    }

    @Test
    public void testKeysWithHyphensDoNotCollideAcrossNamespaces() {
        BackendTarget firstTarget = new BackendTarget("svc-1", null);
        BackendTarget secondTarget = new BackendTarget("svc-2", null);
        cache.putBinding("ns-a", "b", "divide", "sel-1", new IngressSelectorCache.SelectorBinding(firstTarget));
        cache.putBinding("ns", "a-b", "divide", "sel-2", new IngressSelectorCache.SelectorBinding(secondTarget));

        assertEquals(List.of("sel-1"), cache.get("ns-a", "b", "divide"));
        assertEquals(List.of("sel-2"), cache.get("ns", "a-b", "divide"));
        cache.remove("ns-a", "b", "divide");
        assertNull(cache.get("ns-a", "b", "divide"));
        assertEquals(List.of("sel-2"), cache.get("ns", "a-b", "divide"));
    }

    @Test
    public void testPutNullListThrowsAndPreservesExistingEntry() {
        cache.put(TEST_NS, TEST_INGRESS, "divide", "keep-sel");

        assertThrows(NullPointerException.class,
                () -> cache.put(TEST_NS, TEST_INGRESS, "divide", (List<String>) null));
        assertEquals(List.of("keep-sel"), cache.get(TEST_NS, TEST_INGRESS, "divide"));
    }

    @Test
    public void testGeneratedIdsAreStrictlyIncreasing() {
        long selectorId = Long.parseLong(cache.generateSelectorId());
        long ruleId = Long.parseLong(cache.generateRuleId());
        long metaDataId = Long.parseLong(cache.generateMetaDataId());

        assertTrue(selectorId >= 10L);
        assertEquals(selectorId + 1L, ruleId);
        assertEquals(ruleId + 1L, metaDataId);
    }
}
