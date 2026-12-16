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

import org.apache.shenyu.common.exception.ShenyuException;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;

import java.util.HashSet;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link IngressSecretCache}.
 */
public final class IngressSecretCacheTest {

    private static final String TEST_NS = "secret-cache-test-ns";

    private static final String TEST_INGRESS_ONE = "tls-ingress-1";

    private static final String TEST_INGRESS_TWO = "tls-ingress-2";

    private final IngressSecretCache cache = IngressSecretCache.getInstance();

    @AfterEach
    public void tearDown() {
        cache.removeDomainByIngress(TEST_NS, TEST_INGRESS_ONE);
        cache.removeDomainByIngress(TEST_NS, TEST_INGRESS_TWO);
    }

    @Test
    public void testGetInstanceReturnsSingleton() {
        assertSame(cache, IngressSecretCache.getInstance());
    }

    @Test
    public void testPutGetAndRemoveDomainsByIngress() {
        assertNull(cache.getDomainByIngress(TEST_NS, TEST_INGRESS_ONE));

        cache.putDomainByIngress(TEST_NS, TEST_INGRESS_ONE, "a.secret-test.local");
        cache.putDomainByIngress(TEST_NS, TEST_INGRESS_ONE, "b.secret-test.local");
        assertEquals(Set.of("a.secret-test.local", "b.secret-test.local"),
                cache.getDomainByIngress(TEST_NS, TEST_INGRESS_ONE));

        Set<String> replacement = new HashSet<>(Set.of("c.secret-test.local"));
        cache.putDomainByIngress(TEST_NS, TEST_INGRESS_TWO, replacement);
        assertSame(replacement, cache.getDomainByIngress(TEST_NS, TEST_INGRESS_TWO));

        Set<String> removed = cache.removeDomainByIngress(TEST_NS, TEST_INGRESS_ONE);
        assertEquals(Set.of("a.secret-test.local", "b.secret-test.local"), removed);
        assertNull(cache.getDomainByIngress(TEST_NS, TEST_INGRESS_ONE));
    }

    @Test
    public void testDomainReferenceCountIncrementDecrementAndUnderflowGuard() {
        String domain = "counter.secret-cache-test.local";
        assertEquals(Integer.valueOf(0), cache.getAndIncrementDomainNums(domain));
        assertEquals(Integer.valueOf(1), cache.getAndIncrementDomainNums(domain));
        assertEquals(Integer.valueOf(2), cache.getAndDecrementDomainNums(domain));
        assertEquals(Integer.valueOf(1), cache.getAndDecrementDomainNums(domain));

        ShenyuException error = assertThrows(ShenyuException.class,
                () -> cache.getAndDecrementDomainNums(domain));
        assertTrue(error.getMessage().contains("domain ssl counts <= 0"));

        assertThrows(ShenyuException.class,
                () -> cache.getAndDecrementDomainNums("never-incremented.secret-cache-test.local"));
    }
}
