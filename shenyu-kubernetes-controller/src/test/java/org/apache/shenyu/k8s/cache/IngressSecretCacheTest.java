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

import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test case for the TLS bookkeeping of {@link IngressSecretCache}.
 */
class IngressSecretCacheTest {

    @Test
    void shouldConsumeTheTlsMarkerOnce() {
        IngressSecretCache cache = IngressSecretCache.getInstance();
        cache.markTlsDirty("mark-ns", "mark-ingress");

        assertTrue(cache.consumeTlsDirty("mark-ns", "mark-ingress"));
        assertFalse(cache.consumeTlsDirty("mark-ns", "mark-ingress"));
    }

    @Test
    void shouldKeepTheFirstDomainOwner() {
        IngressSecretCache cache = IngressSecretCache.getInstance();
        assertTrue(cache.claimDomain("own.example.com", "own-ns", "first"));
        assertFalse(cache.claimDomain("own.example.com", "own-ns", "second"));

        cache.releaseDomain("own.example.com", "own-ns", "first");

        assertTrue(cache.claimDomain("own.example.com", "own-ns", "second"));
    }

    @Test
    void shouldReportWhetherADomainHasAnOwner() {
        IngressSecretCache cache = IngressSecretCache.getInstance();
        assertFalse(cache.hasDomainOwner("probe.example.com"));

        cache.claimDomain("probe.example.com", "probe-ns", "probe-ingress");
        assertTrue(cache.hasDomainOwner("probe.example.com"));

        cache.releaseDomain("probe.example.com", "probe-ns", "probe-ingress");
        assertFalse(cache.hasDomainOwner("probe.example.com"));
    }

    @Test
    void shouldTrackAndRemoveTlsRevisions() {
        IngressSecretCache cache = IngressSecretCache.getInstance();
        cache.putTlsRevision("rev-ns", "rev-ingress", "rev.example.com", "revision-1");
        assertEquals("revision-1", cache.getTlsRevision("rev-ns", "rev-ingress", "rev.example.com"));

        cache.removeTlsRevision("rev-ns", "rev-ingress", "rev.example.com");
        assertNull(cache.getTlsRevision("rev-ns", "rev-ingress", "rev.example.com"));
    }
}
