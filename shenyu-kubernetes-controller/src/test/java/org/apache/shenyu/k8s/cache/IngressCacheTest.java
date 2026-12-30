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

import io.kubernetes.client.openapi.models.V1Ingress;
import io.kubernetes.client.openapi.models.V1ObjectMeta;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;

/**
 * Test cases for {@link IngressCache}.
 */
public final class IngressCacheTest {

    private static final String TEST_NS = "ingress-cache-test-ns";

    private static final String TEST_NAME = "demo-ingress";

    private final IngressCache cache = IngressCache.getInstance();

    @AfterEach
    public void tearDown() {
        cache.remove(TEST_NS, TEST_NAME);
    }

    @Test
    public void testPutGetReplaceAndRemoveIngress() {
        assertSame(cache, IngressCache.getInstance());
        assertNull(cache.get(TEST_NS, TEST_NAME));

        V1Ingress first = new V1Ingress().metadata(new V1ObjectMeta().namespace(TEST_NS).name(TEST_NAME));
        V1Ingress second = new V1Ingress().metadata(new V1ObjectMeta().namespace(TEST_NS).name(TEST_NAME));

        cache.put(TEST_NS, TEST_NAME, first);
        assertSame(first, cache.get(TEST_NS, TEST_NAME));

        cache.put(TEST_NS, TEST_NAME, second);
        assertSame(second, cache.get(TEST_NS, TEST_NAME));

        assertSame(second, cache.remove(TEST_NS, TEST_NAME));
        assertNull(cache.get(TEST_NS, TEST_NAME));
        assertNull(cache.remove(TEST_NS, TEST_NAME));
    }

    @Test
    public void testKeysWithHyphensDoNotCollideAcrossNamespaces() {
        V1Ingress first = new V1Ingress().metadata(new V1ObjectMeta().namespace("ns-a").name("b"));
        V1Ingress second = new V1Ingress().metadata(new V1ObjectMeta().namespace("ns").name("a-b"));
        try {
            cache.put("ns-a", "b", first);
            cache.put("ns", "a-b", second);

            assertSame(first, cache.get("ns-a", "b"));
            assertSame(second, cache.get("ns", "a-b"));

            assertSame(first, cache.remove("ns-a", "b"));
            assertNull(cache.get("ns-a", "b"));
            assertSame(second, cache.get("ns", "a-b"));
        } finally {
            cache.remove("ns-a", "b");
            cache.remove("ns", "a-b");
        }
    }
}
