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

import java.util.Collections;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Unit tests for {@link UpstreamLabelUtils}.
 */
public final class UpstreamLabelUtilsTest {

    @Test
    public void testFilterReturnsEmptyForMissingUpstreamsOrLabels() {
        Upstream node = upstream("10.0.0.1:8080", Map.of("env", "prod"));
        assertTrue(UpstreamLabelUtils.filter(null, Map.of("env", "prod")).isEmpty());
        assertTrue(UpstreamLabelUtils.filter(Collections.emptyList(), Map.of("env", "prod")).isEmpty());
        assertTrue(UpstreamLabelUtils.filter(List.of(node), null).isEmpty());
        assertTrue(UpstreamLabelUtils.filter(List.of(node), Collections.emptyMap()).isEmpty());
    }

    @Test
    public void testFilterMatchesAllLabelsWithoutMutatingInput() {
        Upstream unlabeled = Upstream.builder().url("10.0.0.1:8080").build();
        Upstream partial = upstream("10.0.0.2:8080", Map.of("env", "prod"));
        Upstream mismatchValue = upstream("10.0.0.3:8080", Map.of("env", "staging", "zone", "east"));
        Upstream exact = upstream("10.0.0.4:8080", Map.of("env", "prod", "zone", "east"));
        Upstream superset = upstream("10.0.0.5:8080", Map.of("env", "prod", "zone", "east", "rack", "r1"));
        List<Upstream> input = List.of(unlabeled, partial, mismatchValue, exact, superset);

        List<Upstream> filtered = UpstreamLabelUtils.filter(input, Map.of("env", "prod", "zone", "east"));

        assertEquals(List.of(exact, superset), filtered);
        assertEquals(5, input.size());
    }

    private static Upstream upstream(final String url, final Map<String, String> labels) {
        Upstream upstream = Upstream.builder().url(url).build();
        upstream.setLabels(labels);
        return upstream;
    }
}
