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

package org.apache.shenyu.common.config.ssl;

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.time.Instant;
import java.util.Comparator;
import java.util.List;
import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentMap;
import java.util.concurrent.CopyOnWriteArrayList;

/**
 * Gateway-local catalog of active certificates, keyed by host pattern.
 *
 * <p>The catalog stores metadata only. It is the shared source for diagnostics and metrics, and it
 * notifies registered listeners after a change so those surfaces can refresh without polling.</p>
 */
public final class TlsCertificateCatalog {

    private static final Logger LOG = LoggerFactory.getLogger(TlsCertificateCatalog.class);

    private final ConcurrentMap<String, CertificateSnapshot> snapshots = new ConcurrentHashMap<>();

    private final CopyOnWriteArrayList<Runnable> listeners = new CopyOnWriteArrayList<>();

    /**
     * Register or replace the snapshot for its host pattern.
     *
     * @param snapshot the active certificate metadata
     */
    public void register(final CertificateSnapshot snapshot) {
        snapshots.put(Objects.requireNonNull(snapshot).domain(), snapshot);
        notifyListeners();
    }

    /**
     * Remove the snapshot for a host pattern.
     *
     * @param domain the host pattern
     */
    public void remove(final String domain) {
        if (Objects.nonNull(snapshots.remove(domain))) {
            notifyListeners();
        }
    }

    /**
     * Get the active snapshots ordered by host pattern.
     *
     * @return an immutable list of snapshots
     */
    public List<CertificateSnapshot> snapshots() {
        return snapshots.values().stream().sorted(Comparator.comparing(CertificateSnapshot::domain)).toList();
    }

    /**
     * Record a rejected replacement on the active entry without changing the serving certificate.
     *
     * @param domain the host pattern
     * @param reason a bounded description without key material
     */
    public void recordFailure(final String domain, final String reason) {
        CertificateSnapshot updated = snapshots.computeIfPresent(domain, (key, previous) ->
                new CertificateSnapshot(previous.domain(), previous.subject(), previous.issuer(),
                        previous.notBefore(), previous.notAfter(), previous.sourceId(), previous.revision(),
                        previous.loadedAt(), reason));
        if (Objects.nonNull(updated)) {
            notifyListeners();
        }
    }

    /**
     * Get the active snapshot for a host pattern.
     *
     * @param domain the host pattern
     * @return the snapshot when the pattern is active
     */
    public Optional<CertificateSnapshot> snapshot(final String domain) {
        return Optional.ofNullable(snapshots.get(domain));
    }

    /**
     * Get the remaining validity of an active certificate.
     *
     * @param domain the host pattern
     * @return seconds until expiry, negative when expired, or NaN when the pattern is not active
     */
    public double secondsToExpiry(final String domain) {
        CertificateSnapshot snapshot = snapshots.get(domain);
        return Objects.isNull(snapshot) ? Double.NaN : snapshot.secondsToExpiry(Instant.now());
    }

    /**
     * Subscribe to catalog changes. A failing listener does not affect certificate activation.
     *
     * @param listener the listener invoked after a change
     */
    public void addListener(final Runnable listener) {
        listeners.add(Objects.requireNonNull(listener));
    }

    /**
     * Remove a previously registered listener.
     *
     * @param listener the listener to remove
     */
    public void removeListener(final Runnable listener) {
        listeners.remove(listener);
    }

    private void notifyListeners() {
        for (Runnable listener : listeners) {
            try {
                listener.run();
            } catch (RuntimeException e) {
                LOG.warn("TLS certificate catalog listener failed: {}", e.getMessage());
            }
        }
    }
}
