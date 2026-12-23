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
import static org.junit.jupiter.api.Assertions.assertFalse;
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
        cache.consumeTlsDirty("mark-ns", "mark-ingress");
        cache.releaseDomain("own.example.com", "own-ns", "first");
        cache.releaseDomain("own.example.com", "own-ns", "second");
        cache.releaseDomain("probe.example.com", "probe-ns", "probe-ingress");
        cache.removeTlsRevision("rev-ns", "rev-ingress", "rev.example.com");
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

    @Test
    public void shouldConsumeTheTlsMarkerOnce() {
        cache.markTlsDirty("mark-ns", "mark-ingress");

        assertTrue(cache.consumeTlsDirty("mark-ns", "mark-ingress"));
        assertFalse(cache.consumeTlsDirty("mark-ns", "mark-ingress"));
    }

    @Test
    public void shouldKeepTheFirstDomainOwner() {
        assertTrue(cache.claimDomain("own.example.com", "own-ns", "first"));
        assertFalse(cache.claimDomain("own.example.com", "own-ns", "second"));

        cache.releaseDomain("own.example.com", "own-ns", "first");

        assertTrue(cache.claimDomain("own.example.com", "own-ns", "second"));
    }

    @Test
    public void shouldReportWhetherADomainHasAnOwner() {
        assertFalse(cache.hasDomainOwner("probe.example.com"));

        cache.claimDomain("probe.example.com", "probe-ns", "probe-ingress");
        assertTrue(cache.hasDomainOwner("probe.example.com"));

        cache.releaseDomain("probe.example.com", "probe-ns", "probe-ingress");
        assertFalse(cache.hasDomainOwner("probe.example.com"));
    }

    @Test
    public void shouldReportTheExactDomainOwner() {
        assertTrue(cache.claimDomain("exact.example.com", "exact-ns", "exact-ingress"));
        assertTrue(cache.isDomainOwner("exact.example.com", "exact-ns", "exact-ingress"));
        assertFalse(cache.isDomainOwner("exact.example.com", "other-ns", "exact-ingress"));

        cache.releaseDomain("exact.example.com", "exact-ns", "exact-ingress");
        assertFalse(cache.hasDomainOwner("exact.example.com"));
    }

    @Test
    public void shouldTrackAndRemoveTlsRevisions() {
        cache.putTlsRevision("rev-ns", "rev-ingress", "rev.example.com", "revision-1");
        assertEquals("revision-1", cache.getTlsRevision("rev-ns", "rev-ingress", "rev.example.com"));

        cache.removeTlsRevision("rev-ns", "rev-ingress", "rev.example.com");
        assertNull(cache.getTlsRevision("rev-ns", "rev-ingress", "rev.example.com"));
    }

    @Test
    public void shouldKeepCompositeKeysUnambiguous() {
        cache.markTlsDirty("team-a", "tls-b");
        assertFalse(cache.isTlsDirty("team-a-tls", "b"));
        assertTrue(cache.consumeTlsDirty("team-a", "tls-b"));

        cache.putTlsRevision("split-ns", "ing-a-b", "x", "revision-1");
        cache.putTlsRevision("split-ns", "ing-a", "b-x", "revision-2");
        assertEquals("revision-1", cache.getTlsRevision("split-ns", "ing-a-b", "x"));
        assertEquals("revision-2", cache.getTlsRevision("split-ns", "ing-a", "b-x"));

        cache.removeTlsRevision("split-ns", "ing-a-b", "x");
        assertNull(cache.getTlsRevision("split-ns", "ing-a-b", "x"));
        assertEquals("revision-2", cache.getTlsRevision("split-ns", "ing-a", "b-x"));
        cache.removeTlsRevision("split-ns", "ing-a", "b-x");
    }

    @Test
    public void shouldTrackObservedRevisionWithTheActivatedRevision() {
        cache.putObservedTlsRevision("obs-ns", "obs-ingress", "obs.example.com", "revision-1");
        assertEquals("revision-1", cache.getObservedTlsRevision("obs-ns", "obs-ingress", "obs.example.com"));

        cache.removeTlsRevision("obs-ns", "obs-ingress", "obs.example.com");
        assertNull(cache.getObservedTlsRevision("obs-ns", "obs-ingress", "obs.example.com"));
    }

    @Test
    public void shouldKeepDefaultSecretHostsImmutable() {
        Set<String> hosts = new HashSet<>(Set.of("default.example.com"));
        cache.putDefaultSecretHosts("kubernetes-secret:default/default-cert", hosts);

        hosts.add("leaked.example.com");

        assertEquals(Set.of("default.example.com"),
                cache.getDefaultSecretHosts("kubernetes-secret:default/default-cert"));
    }
}
