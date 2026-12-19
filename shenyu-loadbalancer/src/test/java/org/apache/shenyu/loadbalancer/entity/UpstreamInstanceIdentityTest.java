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

package org.apache.shenyu.loadbalancer.entity;

import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.Objects;

/**
 * Verifies optional {@code instanceId} scoping on {@link UpstreamIdentity}, {@link Upstream},
 * and {@link UpstreamCacheManager} for Kubernetes Pod UID reuse isolation.
 */
public final class UpstreamInstanceIdentityTest {

    private static final String SELECTOR_ID = "k8s-instance-identity-test";

    @AfterEach
    public void tearDown() {
        UpstreamCacheManager.getInstance().removeByKey(SELECTOR_ID);
    }

    @Test
    public void testNullInstanceIdPreservesLegacyIdentityAndSelectorKey() {
        Upstream legacy = Upstream.builder()
                .protocol("http://")
                .url("10.0.0.1:8080")
                .weight(100)
                .status(true)
                .healthCheckEnabled(false)
                .build();
        Upstream blankInstance = Upstream.builder()
                .protocol("http://")
                .url("10.0.0.1:8080")
                .instanceId("   ")
                .weight(100)
                .status(true)
                .healthCheckEnabled(false)
                .build();

        Assertions.assertNull(legacy.getInstanceId());
        Assertions.assertNull(blankInstance.getInstanceId());
        Assertions.assertEquals(legacy.identity(), blankInstance.identity());
        Assertions.assertEquals(Objects.hash("http://", "10.0.0.1:8080", null, null), legacy.identity().hashCode());
        Assertions.assertEquals(legacy.identity().hashCode(), blankInstance.identity().hashCode());
        Assertions.assertEquals(SELECTOR_ID + ":http://10.0.0.1:8080", legacy.buildSelectorKey(SELECTOR_ID));
        Assertions.assertEquals(legacy.buildSelectorKey(SELECTOR_ID), blankInstance.buildSelectorKey(SELECTOR_ID));
    }

    @Test
    public void testDifferentInstanceIdsIsolateSameAddressAndSelectorKey() {
        Upstream oldPod = Upstream.builder()
                .protocol("http://")
                .url("10.0.0.1:8080")
                .instanceId("pod-uid-old")
                .weight(100)
                .status(true)
                .healthCheckEnabled(false)
                .build();
        Upstream newPod = Upstream.builder()
                .protocol("http://")
                .url("10.0.0.1:8080")
                .instanceId("pod-uid-new")
                .weight(100)
                .status(true)
                .healthCheckEnabled(false)
                .build();

        Assertions.assertNotEquals(oldPod.identity(), newPod.identity());
        Assertions.assertNotEquals(oldPod.buildSelectorKey(SELECTOR_ID), newPod.buildSelectorKey(SELECTOR_ID));
        Assertions.assertTrue(newPod.buildSelectorKey(SELECTOR_ID).endsWith("#pod-uid-new"));
    }

    @Test
    public void testCacheReplacesReusedIpByInstanceIdWithoutResettingSibling() {
        UpstreamCacheManager cache = UpstreamCacheManager.getInstance();
        Upstream oldPod = Upstream.builder()
                .protocol("http://")
                .url("10.0.0.1:8080")
                .instanceId("pod-uid-1")
                .weight(100)
                .status(true)
                .healthCheckEnabled(false)
                .build();
        Upstream sibling = Upstream.builder()
                .protocol("http://")
                .url("10.0.0.2:8080")
                .instanceId("pod-uid-2")
                .weight(100)
                .status(true)
                .healthCheckEnabled(false)
                .build();
        cache.submit(SELECTOR_ID, List.of(oldPod, sibling));

        Upstream replacementPod = Upstream.builder()
                .protocol("http://")
                .url("10.0.0.1:8080")
                .instanceId("pod-uid-3")
                .weight(100)
                .status(true)
                .healthCheckEnabled(false)
                .build();
        // Authoritative snapshot submission removes the disappeared pod-uid-1 identity via removeStaleUpstreams.
        cache.submit(SELECTOR_ID, List.of(replacementPod, sibling));

        List<Upstream> current = cache.findUpstreamListBySelectorId(SELECTOR_ID);
        Assertions.assertEquals(2, current.size());
        Assertions.assertTrue(current.stream().anyMatch(u -> "pod-uid-3".equals(u.getInstanceId())));
        Assertions.assertTrue(current.stream().anyMatch(u -> "pod-uid-2".equals(u.getInstanceId())));
        Assertions.assertFalse(current.stream().anyMatch(u -> "pod-uid-1".equals(u.getInstanceId())));
    }
}
