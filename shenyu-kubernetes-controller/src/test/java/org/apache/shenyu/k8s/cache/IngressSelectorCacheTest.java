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
import org.apache.shenyu.k8s.common.IngressBackendPort;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link IngressSelectorCache}.
 */
public final class IngressSelectorCacheTest {

    private static final String TEST_NS = "selector-cache-test-ns";

    private static final String TEST_INGRESS = "selector-cache-ingress";

    private static final int PORT_HTTP = 8080;

    private static final int PORT_ADMIN = 9090;

    private final IngressSelectorCache cache = IngressSelectorCache.getInstance();

    @AfterEach
    public void tearDown() {
        cache.remove(TEST_NS, TEST_INGRESS, "divide");
        cache.remove(TEST_NS, "other-ingress", "divide");
        cache.remove(TEST_NS, TEST_INGRESS, "contextPath");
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
    public void testGeneratedIdsAreStrictlyIncreasing() {
        long selectorId = Long.parseLong(cache.generateSelectorId());
        long ruleId = Long.parseLong(cache.generateRuleId());
        long metaDataId = Long.parseLong(cache.generateMetaDataId());

        assertTrue(selectorId >= 10L);
        assertEquals(selectorId + 1L, ruleId);
        assertEquals(ruleId + 1L, metaDataId);
    }

    @Test
    public void testGetByServiceFiltersOwnedSelectorsAndExcludesUnboundEntries() {
        IngressBackendPort httpPort = IngressBackendPort.from(new V1ServiceBackendPort().number(PORT_HTTP));
        IngressBackendPort adminPort = IngressBackendPort.from(new V1ServiceBackendPort().number(PORT_ADMIN));

        cache.put(TEST_NS, TEST_INGRESS, "divide", "sel-a", new IngressSelectorCache.SelectorBackend("svc-a", httpPort));
        cache.put(TEST_NS, TEST_INGRESS, "divide", "sel-b", new IngressSelectorCache.SelectorBackend("svc-b", adminPort));
        cache.put(TEST_NS, TEST_INGRESS, "divide", "sel-unbound");

        assertEquals(List.of("sel-a"), cache.getByService(TEST_NS, TEST_INGRESS, "divide", "svc-a"));
        assertEquals(List.of("sel-b"), cache.getByService(TEST_NS, TEST_INGRESS, "divide", "svc-b"));
        assertTrue(cache.getByService(TEST_NS, TEST_INGRESS, "divide", "svc-missing").isEmpty());
        assertEquals(new IngressSelectorCache.SelectorBackend("svc-a", httpPort),
                cache.getBackend(TEST_NS, TEST_INGRESS, "divide", "sel-a"));
        assertNull(cache.getBackend(TEST_NS, TEST_INGRESS, "divide", "sel-unbound"));
        assertTrue(cache.getByService(TEST_NS, "unknown-ingress", "divide", "svc-a").isEmpty());
    }

    @Test
    public void testGetByServiceMatchesPrimaryAndFallbackAndGetReturnsDefensiveCopies() {
        IngressBackendPort httpPort = IngressBackendPort.from(new V1ServiceBackendPort().number(PORT_HTTP));
        IngressBackendPort adminPort = IngressBackendPort.from(new V1ServiceBackendPort().number(PORT_ADMIN));
        IngressSelectorCache.SelectorBackend withFallback =
                new IngressSelectorCache.SelectorBackend("svc-primary", httpPort, "svc-default", adminPort);

        List<String> afterPut = cache.put(TEST_NS, TEST_INGRESS, "divide", "sel-fb", withFallback);
        afterPut.add("mutated");
        List<String> snapshot = cache.get(TEST_NS, TEST_INGRESS, "divide");
        assertEquals(List.of("sel-fb"), snapshot);
        snapshot.clear();
        assertEquals(List.of("sel-fb"), cache.get(TEST_NS, TEST_INGRESS, "divide"));

        assertEquals(List.of("sel-fb"), cache.getByService(TEST_NS, TEST_INGRESS, "divide", "svc-primary"));
        assertEquals(List.of("sel-fb"), cache.getByService(TEST_NS, TEST_INGRESS, "divide", "svc-default"));
        assertTrue(cache.getByService(TEST_NS, TEST_INGRESS, "divide", "svc-other").isEmpty());
        assertTrue(withFallback.isPrimaryService("svc-primary"));
        assertTrue(withFallback.matchesService("svc-default"));
    }

    @Test
    public void testReplaceAndRemoveCleanUpBackendBindings() {
        IngressBackendPort httpPort = IngressBackendPort.from(new V1ServiceBackendPort().number(PORT_HTTP));
        IngressBackendPort adminPort = IngressBackendPort.from(new V1ServiceBackendPort().number(PORT_ADMIN));

        cache.put(TEST_NS, TEST_INGRESS, "divide", "sel-a", new IngressSelectorCache.SelectorBackend("svc-a", httpPort));
        cache.put(TEST_NS, TEST_INGRESS, "divide", "sel-b", new IngressSelectorCache.SelectorBackend("svc-b", adminPort));

        cache.put(TEST_NS, TEST_INGRESS, "divide", List.of("sel-b"));
        assertNull(cache.getBackend(TEST_NS, TEST_INGRESS, "divide", "sel-a"));
        assertEquals(new IngressSelectorCache.SelectorBackend("svc-b", adminPort),
                cache.getBackend(TEST_NS, TEST_INGRESS, "divide", "sel-b"));

        cache.remove(TEST_NS, TEST_INGRESS, "divide");
        assertNull(cache.getBackend(TEST_NS, TEST_INGRESS, "divide", "sel-b"));
    }

    @Test
    public void testDuplicateSelectorIdsAreIsolatedAndNullBackendClearsBinding() {
        IngressBackendPort httpPort = IngressBackendPort.from(new V1ServiceBackendPort().number(PORT_HTTP));
        IngressBackendPort adminPort = IngressBackendPort.from(new V1ServiceBackendPort().number(PORT_ADMIN));

        cache.put(TEST_NS, TEST_INGRESS, "divide", "same", new IngressSelectorCache.SelectorBackend("svc-a", httpPort));
        cache.put(TEST_NS, "other-ingress", "divide", "same", new IngressSelectorCache.SelectorBackend("svc-b", adminPort));

        assertEquals(new IngressSelectorCache.SelectorBackend("svc-a", httpPort),
                cache.getBackend(TEST_NS, TEST_INGRESS, "divide", "same"));
        assertEquals(new IngressSelectorCache.SelectorBackend("svc-b", adminPort),
                cache.getBackend(TEST_NS, "other-ingress", "divide", "same"));

        cache.remove(TEST_NS, "other-ingress", "divide");
        assertEquals(new IngressSelectorCache.SelectorBackend("svc-a", httpPort),
                cache.getBackend(TEST_NS, TEST_INGRESS, "divide", "same"));

        cache.put(TEST_NS, TEST_INGRESS, "divide", "same", (IngressSelectorCache.SelectorBackend) null);
        assertNull(cache.getBackend(TEST_NS, TEST_INGRESS, "divide", "same"));

        cache.put(TEST_NS, TEST_INGRESS, "divide", "same", new IngressSelectorCache.SelectorBackend("svc-a", httpPort));
        cache.put(TEST_NS, TEST_INGRESS, "divide", "same", new IngressSelectorCache.SelectorBackend(null, httpPort));
        assertNull(cache.getBackend(TEST_NS, TEST_INGRESS, "divide", "same"));
    }
}
