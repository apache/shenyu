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

import java.util.Map;
import java.util.Objects;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.TimeUnit;

/**
 * Bounded retry state for failed HTTPRoute status patches.
 *
 * <p>The reconciler only needs the consecutive failure count per route to grow the requeue
 * backoff. Entries are therefore dropped after a retention period and the map is capped, so a
 * status write that is permanently rejected (RBAC, schema, or an API-server policy) cannot
 * accumulate state for the lifetime of the process.</p>
 */
final class StatusPatchFailureTracker {

    static final int MAX_ENTRIES = 1024;

    static final long RETENTION_MILLIS = TimeUnit.MINUTES.toMillis(10);

    private final Map<String, Failure> failures = new ConcurrentHashMap<>();

    /**
     * Record one more failed status patch for the route and return the consecutive failure count.
     *
     * @param key route key
     * @param now current time in milliseconds
     * @return the consecutive failure count after this failure
     */
    int record(final String key, final long now) {
        pruneExpired(now);
        Failure failure = failures.compute(key, (ignored, existing) -> {
            Failure current = Objects.isNull(existing) ? new Failure() : existing;
            current.count++;
            current.updatedAt = now;
            return current;
        });
        evictOldestBeyondCapacity(key);
        return failure.count;
    }

    /**
     * Forget the route after a successful patch or after the route no longer exists.
     *
     * @param key route key
     */
    void clear(final String key) {
        failures.remove(key);
    }

    /**
     * Drop entries that have not failed again within the retention period.
     *
     * @param now current time in milliseconds
     */
    void pruneExpired(final long now) {
        failures.entrySet().removeIf(entry -> now - entry.getValue().updatedAt >= RETENTION_MILLIS);
    }

    /**
     * Bounded diagnostic of how many routes currently carry retry state.
     *
     * @return the number of tracked routes
     */
    int size() {
        return failures.size();
    }

    private void evictOldestBeyondCapacity(final String keepKey) {
        while (failures.size() > MAX_ENTRIES) {
            Map.Entry<String, Failure> oldest = null;
            for (Map.Entry<String, Failure> entry : failures.entrySet()) {
                if (entry.getKey().equals(keepKey)) {
                    continue;
                }
                if (Objects.isNull(oldest) || entry.getValue().updatedAt < oldest.getValue().updatedAt) {
                    oldest = entry;
                }
            }
            if (Objects.isNull(oldest)) {
                return;
            }
            failures.remove(oldest.getKey(), oldest.getValue());
        }
    }

    private static final class Failure {

        private int count;

        private long updatedAt;
    }
}
