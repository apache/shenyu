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

package org.apache.shenyu.common.metrics;

import java.util.List;
import java.util.Objects;
import java.util.function.Supplier;

/** Live, numeric AI Proxy stream retirement measurements, scoped to the owning gateway. */
public final class AiStreamRetirementMetrics implements AutoCloseable {

    private final Runnable unregister;

    private AiStreamRetirementMetrics(final Supplier<Snapshot> source) {
        unregister = StreamRetirementMetrics.AI_PROXY.register(() -> {
            Snapshot snapshot = source.get();
            return new StreamRetirementMetrics.Snapshot(snapshot.retiring(), snapshot.remainingMillis());
        });
    }

    /**
     * Register a bounded source for the lifetime of a retirement policy.
     * At capacity, additional policies continue to run without exporting their measurements.
     * @param source current session count and nearest deadline
     * @return registration to close with the policy
     */
    public static AiStreamRetirementMetrics register(final Supplier<Snapshot> source) {
        return new AiStreamRetirementMetrics(Objects.requireNonNull(source, "source"));
    }

    /**
     * Read each policy once per scrape, outside the registry lock.
     * @return numeric snapshots of live policies
     */
    public static List<Snapshot> snapshots() {
        return StreamRetirementMetrics.AI_PROXY.snapshots().stream()
                .map(snapshot -> new Snapshot(snapshot.retiring(), snapshot.remainingMillis())).toList();
    }

    @Override
    public void close() {
        unregister.run();
    }

    /** Retiring subscriptions and milliseconds until the first expiry, zero when idle. */
    public record Snapshot(int retiring, long remainingMillis) {
    }
}
