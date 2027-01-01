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

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.function.Supplier;

/** Bounded retirement measurements with independent capacity for each protocol. */
public enum StreamRetirementMetrics {

    AI_PROXY,

    WEB_SOCKET;

    private static final Logger LOG = LoggerFactory.getLogger(StreamRetirementMetrics.class);

    private static final int MAX_SOURCES = 16;

    private final Set<Supplier<Snapshot>> sources = ConcurrentHashMap.newKeySet();

    private boolean warnedAtCapacity;

    /**
     * Register a bounded source for the lifetime of a retirement policy.
     * At capacity, additional policies continue to run without exporting their measurements.
     * @param source current session count and nearest deadline
     * @return action to unregister the source on policy close
     */
    public Runnable register(final Supplier<Snapshot> source) {
        Objects.requireNonNull(source, "source");
        Supplier<Snapshot> registration = source::get;
        synchronized (sources) {
            if (sources.size() < MAX_SOURCES) {
                sources.add(registration);
                warnedAtCapacity = false;
            } else if (!warnedAtCapacity) {
                warnedAtCapacity = true;
                LOG.warn("{} stream retirement metrics reached the limit of {} sources. Additional policies will be omitted from metrics.", this, MAX_SOURCES);
            }
        }
        return () -> sources.remove(registration);
    }

    /**
     * Read each policy once per scrape, outside the registry lock.
     * @return numeric snapshots of live policies
     */
    public List<Snapshot> snapshots() {
        List<Snapshot> result = new ArrayList<>();
        for (Supplier<Snapshot> source : sources) {
            try {
                result.add(Objects.requireNonNull(source.get()));
            } catch (RuntimeException ignored) {
                // A failing source must not interrupt the gateway scrape.
            }
        }
        return List.copyOf(result);
    }

    /** Retiring subscriptions and milliseconds until the first expiry, zero when idle. */
    public record Snapshot(int retiring, long remainingMillis) {
    }
}
