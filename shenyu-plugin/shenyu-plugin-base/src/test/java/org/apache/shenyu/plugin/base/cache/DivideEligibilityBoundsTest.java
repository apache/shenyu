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

package org.apache.shenyu.plugin.base.cache;

import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.junit.jupiter.api.Test;

import java.util.AbstractList;
import java.util.ArrayList;
import java.util.List;
import java.util.stream.IntStream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class DivideEligibilityBoundsTest {

    private static final String NAMESPACE = "inventory-test";

    @Test
    void aMemberBeyondTheHealthyScanLimitIsUnknownRatherThanExcluded() {
        String selector = "partial-pool";
        List<Upstream> pool = IntStream.rangeClosed(0, 64)
                .mapToObj(i -> Upstream.builder().url("instance-" + i + ":80").status(true).build()).toList();
        DivideEligibilityEvidence evidence = new DivideEligibilityEvidence(NAMESPACE);
        UpstreamCacheManager manager = UpstreamCacheManager.getInstance();
        try {
            evidence.apply(NAMESPACE, selector, List.of(pool.get(0), pool.get(64)), () -> manager.submit(selector, pool));
            List<DivideEligibilityEvidence.Row> rows = new ArrayList<>();
            assertFalse(evidence.observe(() -> false, rows::add));
            assertEquals(List.of("IN_POOL", "UNKNOWN"), rows.stream().map(DivideEligibilityEvidence.Row::poolMembership).toList());
        } finally {
            manager.removeByKey(selector);
        }
    }

    @Test
    void skipsAddressesAndProtocolsThatCouldCarryCredentials() {
        DivideEligibilityEvidence evidence = new DivideEligibilityEvidence(NAMESPACE);
        List<Upstream> malformed = List.of(
                Upstream.builder().protocol("http://name:secret@domain/path?token").url("safe-host:80").build(),
                Upstream.builder().protocol("http").url("name:secret@another-private:80").build());
        evidence.apply(NAMESPACE, "bad-components", malformed, () -> { });
        List<DivideEligibilityEvidence.Row> rows = new ArrayList<>();
        assertFalse(evidence.observe(() -> false, rows::add));
        assertTrue(rows.isEmpty());
    }

    @Test
    void failedApplicationCannotPublishTheCandidateOrReportThePreviousSampleAsCurrent() {
        DivideEligibilityEvidence evidence = new DivideEligibilityEvidence(NAMESPACE);
        Upstream member = Upstream.builder().url("member:80").status(true).build();
        evidence.apply(NAMESPACE, "failed-selector", List.of(member), () -> { });
        assertThrows(IllegalStateException.class, () -> evidence.apply(NAMESPACE, "failed-selector", List.of(member), () -> {
            throw new IllegalStateException("application failed");
        }));
        List<DivideEligibilityEvidence.Row> rows = new ArrayList<>();
        assertFalse(evidence.observe(() -> false, rows::add));
        assertTrue(rows.isEmpty());
    }

    @Test
    void captureReadsOnlyTheBoundedPrefixOfLargeDiscoveryLists() {
        DivideEligibilityEvidence evidence = new DivideEligibilityEvidence(NAMESPACE);
        List<Upstream> large = new AbstractList<>() {
            @Override
            public Upstream get(final int index) {
                assertTrue(index < 16, "sample acquisition traversed an unsampled endpoint");
                return Upstream.builder().url("upstream-" + index + ":8080").status(true).build();
            }

            @Override
            public int size() {
                return 1_000_000;
            }
        };
        evidence.apply(NAMESPACE, "sample-limit", large, () -> { });
        List<DivideEligibilityEvidence.Row> rows = new ArrayList<>();
        assertFalse(evidence.observe(() -> false, rows::add));
        assertEquals(16, rows.size());
        assertEquals(16, rows.stream().map(DivideEligibilityEvidence.Row::endpointRef).distinct().count());
    }

    @Test
    void stopBeforeASelectorDoesNotExportAnyOfItsEndpoints() {
        DivideEligibilityEvidence evidence = new DivideEligibilityEvidence(NAMESPACE);
        Upstream endpoint = Upstream.builder().url("origin:8080").status(true).build();
        evidence.apply(NAMESPACE, "cancelled-sample", List.of(endpoint), () -> { });
        List<DivideEligibilityEvidence.Row> rows = new ArrayList<>();
        assertFalse(evidence.observe(() -> true, rows::add));
        assertTrue(rows.isEmpty());
    }

    @Test
    void equivalentRefreshKeepsReferencesWhileDifferentGatewayInstancesDoNotShareThem() {
        Upstream endpoint = Upstream.builder().url("private-origin:8080").status(true).build();
        List<DivideEligibilityEvidence.Row> rows = new ArrayList<>();
        for (int instance = 0; instance < 2; instance++) {
            DivideEligibilityEvidence evidence = new DivideEligibilityEvidence(NAMESPACE);
            for (int refresh = 0; refresh < 2; refresh++) {
                evidence.apply(NAMESPACE, "same-selector", List.of(endpoint), () -> { });
                evidence.observe(() -> false, rows::add);
            }
        }
        assertEquals(4, rows.size());
        assertEquals(rows.get(0).endpointRef(), rows.get(1).endpointRef());
        assertEquals(rows.get(2).endpointRef(), rows.get(3).endpointRef());
        assertNotEquals(rows.get(0).endpointRef(), rows.get(2).endpointRef());
        assertNotEquals(rows.get(0).selectorRef(), rows.get(2).selectorRef());
    }
}
