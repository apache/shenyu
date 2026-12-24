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

package org.apache.shenyu.k8s.reconciler;

import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

/** Tests for the bounded status-patch retry state. */
public final class StatusPatchFailureTrackerTest {

    @Test
    public void testCountsConsecutiveFailuresAndResets() {
        StatusPatchFailureTracker tracker = new StatusPatchFailureTracker();
        long now = 1_000_000L;
        Assertions.assertEquals(1, tracker.record("ns/route", now));
        Assertions.assertEquals(2, tracker.record("ns/route", now + 1000L));
        Assertions.assertEquals(1, tracker.size());

        tracker.clear("ns/route");
        Assertions.assertEquals(0, tracker.size());
        Assertions.assertEquals(1, tracker.record("ns/route", now + 2000L));
    }

    @Test
    public void testExpiredEntriesAreDropped() {
        StatusPatchFailureTracker tracker = new StatusPatchFailureTracker();
        long now = 1_000_000L;
        tracker.record("ns/route", now);
        Assertions.assertEquals(1, tracker.size());

        tracker.pruneExpired(now + StatusPatchFailureTracker.RETENTION_MILLIS - 1L);
        Assertions.assertEquals(1, tracker.size());

        tracker.pruneExpired(now + StatusPatchFailureTracker.RETENTION_MILLIS);
        Assertions.assertEquals(0, tracker.size());
        Assertions.assertEquals(1, tracker.record("ns/route", now + StatusPatchFailureTracker.RETENTION_MILLIS));
    }

    @Test
    public void testStaleEntriesArePrunedOnRecord() {
        StatusPatchFailureTracker tracker = new StatusPatchFailureTracker();
        long now = 1_000_000L;
        tracker.record("ns/old", now);
        Assertions.assertEquals(1, tracker.record("ns/new", now + StatusPatchFailureTracker.RETENTION_MILLIS));
        Assertions.assertEquals(1, tracker.size());
        Assertions.assertEquals(2, tracker.record("ns/new", now + StatusPatchFailureTracker.RETENTION_MILLIS));
    }

    @Test
    public void testEntriesAreCappedAndOldestAreEvicted() {
        StatusPatchFailureTracker tracker = new StatusPatchFailureTracker();
        long now = 1_000_000L;
        for (int i = 0; i <= StatusPatchFailureTracker.MAX_ENTRIES; i++) {
            tracker.record("ns/route-" + i, now + i);
        }
        Assertions.assertEquals(StatusPatchFailureTracker.MAX_ENTRIES, tracker.size());

        // the newest failure is retained and the current backoff equals its first failure
        Assertions.assertEquals(1, tracker.record("ns/route-new", now + StatusPatchFailureTracker.MAX_ENTRIES + 1L));
        Assertions.assertEquals(StatusPatchFailureTracker.MAX_ENTRIES, tracker.size());

        // a key that was evicted starts from one again
        Assertions.assertEquals(1, tracker.record("ns/route-0", now + StatusPatchFailureTracker.MAX_ENTRIES + 2L));
        Assertions.assertEquals(StatusPatchFailureTracker.MAX_ENTRIES, tracker.size());
    }
}
