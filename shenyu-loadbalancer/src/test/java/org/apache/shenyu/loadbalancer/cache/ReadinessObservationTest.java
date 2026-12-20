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

package org.apache.shenyu.loadbalancer.cache;

import org.apache.shenyu.common.dto.convert.rule.impl.ReadinessProbePolicy;
import org.junit.jupiter.api.Test;

import java.net.InetSocketAddress;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

class ReadinessObservationTest {

    private static final InetSocketAddress ENDPOINT = ReadinessProbePolicy.address("127.0.0.1:8080");

    private static final ReadinessProbePolicy POLICY = new ReadinessProbePolicy(Set.of(ENDPOINT), "TCP", 1000, 100, 2, 2, 1, 4000, 3000);

    private final ReadinessObservation state = new ReadinessObservation(ENDPOINT, "http://127.0.0.1:8080", POLICY, null);

    @Test
    void recoverAtMinimumFreshnessAndDiscardExpiredEvidence() {
        ReadinessProbePolicy policy = ReadinessProbePolicy.parse("""
                {"readinessProbes":[{"selectorId":"one","targets":["127.0.0.1:8080"],"probe":{"type":"TCP"},
                "intervalMillis":1000,"timeoutMillis":200,"freshnessMillis":1301}]}
                """).get("one");
        ReadinessObservation member = new ReadinessObservation(ENDPOINT, "http://127.0.0.1:8080", policy, null);
        record(member, true, 0);
        assertFalse(member.admits(0));
        record(member, true, 1300);
        assertTrue(member.admits(1300));
        assertFalse(member.admits(2601));
        record(member, true, 2601);
        assertFalse(member.admits(2601));
        record(member, true, 3901);
        assertTrue(member.admits(3901));
    }

    @Test
    void admitRecoverAndExpireIndependentOfPoolUpdates() {
        assertFalse(state.admits(0));
        record(true, 0);
        assertFalse(state.admits(0));
        record(true, 1000);
        assertTrue(state.admits(1000));
        record(false, 2000);
        assertTrue(state.admits(2000));
        record(true, 3000);
        assertTrue(state.admits(5999));
        assertFalse(state.admits(6000));
        record(true, 6000);
        assertFalse(state.admits(6000));
        record(true, 7000);
        assertTrue(state.admits(7000));
    }

    @Test
    void retryWithBoundedBackoffAndDropObsoleteCompletion() {
        record(true, 0);
        record(true, 1000);
        record(false, 2000);
        record(false, 3000);
        assertFalse(state.admits(3000));
        assertFalse(state.available(4999));
        record(false, 5000);
        assertFalse(state.available(8999));
        assertTrue(state.available(9000));
        record(false, 9000);
        assertTrue(state.available(13000));
        ReadinessCheck retired = new ReadinessCheck();
        state.begin(retired);
        state.cancel();
        state.record(retired, true, 14000);
        record(true, 15000);
        assertFalse(state.admits(15000));
        record(true, 16000);
        assertTrue(state.admits(16000));
    }

    private void record(final boolean success, final long time) {
        record(state, success, time);
    }

    private static void record(final ReadinessObservation member, final boolean success, final long time) {
        try (ReadinessCheck check = new ReadinessCheck()) {
            member.begin(check);
            member.record(check, success, time);
        }
    }
}
