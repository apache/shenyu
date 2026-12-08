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

package org.apache.shenyu.plugin.base.utils;

import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests reuse of one routing decision across refreshed upstream pools.
 */
class UpstreamRoutingContextTest {

    private static final String SELECTOR = "selector-1";

    private static final Map<String, String> CANARY = Map.of("track", "canary", "region", "east");

    @Test
    void testCopiesLabelsBeforeRuleConfigurationCanChange() {
        Map<String, String> labels = new HashMap<>(CANARY);
        UpstreamRoutingContext context = new UpstreamRoutingContext(SELECTOR, labels);
        labels.put("track", "stable");

        assertTrue(context.matches(SELECTOR, CANARY));
        assertFalse(context.matches(SELECTOR, labels));
        Upstream canary = upstream("canary.test:8080", CANARY);
        Upstream stable = upstream("stable.test:8080", labels);
        assertEquals(List.of(canary), context.filter(SELECTOR, List.of(canary, stable)));
    }

    @Test
    void testFiltersRefreshedPoolUsingAllLabelsAndKeepsMatchingOrder() {
        UpstreamRoutingContext context = new UpstreamRoutingContext(SELECTOR, CANARY);
        Upstream previous = upstream("previous.test:8080", CANARY);
        assertEquals(List.of(previous), context.filter(SELECTOR, List.of(previous)));

        Upstream wrongRegion = upstream("west.test:8080", Map.of("track", "canary", "region", "west"));
        Upstream canaryWithExtraLabel = upstream("canary-2.test:8080", Map.of("track", "canary", "region", "east", "zone", "a"));
        Upstream missingRegion = upstream("partial.test:8080", Map.of("track", "canary"));
        Upstream unlabelled = upstream("unlabelled.test:8080", Map.of());
        Upstream currentCanary = upstream("canary-1.test:8080", CANARY);
        List<Upstream> refreshed = List.of(wrongRegion, canaryWithExtraLabel, missingRegion, unlabelled, currentCanary);
        List<Upstream> candidates = new ArrayList<>(refreshed);

        assertEquals(List.of(canaryWithExtraLabel, currentCanary), context.filter(SELECTOR, candidates));
        assertEquals(refreshed, candidates);
        assertEquals("a", canaryWithExtraLabel.getLabels().get("zone"));
    }

    @Test
    void testDoesNotReuseDecisionForAnotherSelector() {
        UpstreamRoutingContext context = new UpstreamRoutingContext(SELECTOR, CANARY);
        Upstream matching = upstream("canary.test:8080", CANARY);

        assertFalse(context.matches("selector-2", CANARY));
        assertTrue(context.filter("selector-2", List.of(matching)).isEmpty());
    }

    @Test
    void testAbsentLabelsDoNotSelectTheEntirePool() {
        UpstreamRoutingContext context = new UpstreamRoutingContext(SELECTOR, null);
        Upstream matching = upstream("canary.test:8080", CANARY);

        assertTrue(context.matches(SELECTOR, Map.of()));
        assertTrue(context.filter(SELECTOR, List.of(matching)).isEmpty());
    }

    @Test
    void testMissingOrEmptyHealthyPoolReturnsNoCandidates() {
        UpstreamRoutingContext context = new UpstreamRoutingContext(SELECTOR, CANARY);

        assertTrue(context.filter(SELECTOR, null).isEmpty());
        assertTrue(context.filter(SELECTOR, List.of()).isEmpty());
    }

    private static Upstream upstream(final String url, final Map<String, String> labels) {
        Upstream upstream = Upstream.builder().url(url).build();
        upstream.setLabels(labels);
        return upstream;
    }
}
