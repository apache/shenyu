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

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.Map;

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

    private final IngressSelectorCache cache = IngressSelectorCache.getInstance();

    @AfterEach
    public void tearDown() {
        cache.remove(TEST_NS, TEST_INGRESS, "divide");
        cache.remove(TEST_NS, TEST_INGRESS, "contextPath");
        cache.remove("other", TEST_INGRESS, "divide");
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
    public void testGeneratedIdsAreStrictlyIncreasing() {
        long selectorId = Long.parseLong(cache.generateSelectorId());
        long ruleId = Long.parseLong(cache.generateRuleId());
        long metaDataId = Long.parseLong(cache.generateMetaDataId());

        assertTrue(selectorId >= 10L);
        assertEquals(selectorId + 1L, ruleId);
        assertEquals(ruleId + 1L, metaDataId);
    }
}
