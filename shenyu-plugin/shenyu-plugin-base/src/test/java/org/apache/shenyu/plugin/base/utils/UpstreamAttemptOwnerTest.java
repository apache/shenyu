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
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests inflight reservation ownership across initial and retry attempts.
 */
class UpstreamAttemptOwnerTest {

    private final List<Upstream> released = new ArrayList<>();

    private final UpstreamAttemptOwner owner = new UpstreamAttemptOwner(released::add);

    @Test
    void testAnAbsentAttemptHasNoReservationToRelease() {
        owner.move(null);
        owner.releaseCurrent();

        assertNull(owner.current());
        assertFalse(owner.release(null));
        assertTrue(released.isEmpty());
    }

    @Test
    void testSameAttemptRetainsItsReservationUntilFinalCleanup() {
        Upstream attempt = upstream("backend.test:8080");
        owner.move(attempt);
        owner.move(attempt);
        owner.move(null);

        assertSame(attempt, owner.current());
        assertTrue(released.isEmpty());

        owner.releaseCurrent();
        owner.releaseCurrent();

        assertNull(owner.current());
        assertEquals(List.of(attempt), released);
    }

    @Test
    void testOnlyTheServingAttemptCanReleaseItsReservation() {
        Upstream attempt = upstream("backend.test:8080");
        owner.move(attempt);

        assertFalse(owner.release(upstream("other.test:8080")));
        assertSame(attempt, owner.current());
        assertTrue(released.isEmpty());

        assertTrue(owner.release(attempt));
        assertFalse(owner.release(attempt));
        owner.releaseCurrent();

        assertNull(owner.current());
        assertEquals(List.of(attempt), released);
    }

    @Test
    void testLateFailureCannotReleaseARetryToTheSameUpstream() {
        Upstream initial = upstream("backend.test:8080");
        Upstream retry = upstream("backend.test:8080");
        assertEquals(initial, retry);
        assertNotSame(initial, retry);
        owner.move(initial);

        owner.move(retry);

        assertSame(retry, owner.current());
        assertEquals(1, released.size());
        assertSame(initial, released.get(0));
        assertFalse(owner.release(initial));
        assertSame(retry, owner.current());

        owner.releaseCurrent();

        assertEquals(2, released.size());
        assertSame(retry, released.get(1));
        assertNull(owner.current());
    }

    @Test
    void testFailedAttemptAndSuccessfulRetryEachReleaseExactlyOnce() {
        Upstream initial = upstream("backend.test:8080");
        Upstream retry = upstream("other.test:8080");
        owner.move(initial);
        assertTrue(owner.release(initial));

        owner.move(retry);
        assertSame(retry, owner.current());
        owner.releaseCurrent();
        assertFalse(owner.release(retry));

        assertEquals(List.of(initial, retry), released);
    }

    private static Upstream upstream(final String url) {
        return Upstream.builder().url(url).build();
    }
}
