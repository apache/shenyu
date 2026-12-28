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

package org.apache.shenyu.plugin.base.revision;

import org.apache.shenyu.common.dto.NamespaceConfigRevision;

import java.util.Objects;
import java.util.function.Function;

/**
 * Bounded per-instance atomic activation and reader ownership for immutable configuration views.
 * Candidate preparation never holds the request-admission lock.
 *
 * @param <T> prepared configuration view
 */
public final class RevisionGenerations<T> {

    private final Object publicationLock = new Object();

    private final int limit;

    private Generation<T> active;

    private int retained;

    /**
     * Create the revision store.
     * @param limit maximum concurrently active or retained generations
     */
    public RevisionGenerations(final int limit) {
        if (limit < 1) {
            throw new IllegalArgumentException("A revision store needs at least one generation");
        }
        this.limit = limit;
    }

    /**
     * Validate a full assignment, prepare it against the last active view and publish it atomically.
     * @param namespace owning namespace
     * @param revision versioned full-snapshot envelope
     * @param prepare factory that validates dependencies and returns detached immutable content
     */
    public void apply(final String namespace, final NamespaceConfigRevision revision, final Function<T, T> prepare) {
        revision.validate(namespace);
        synchronized (publicationLock) {
            Generation<T> previous = active;
            if (Objects.nonNull(previous) && revision.getRevision() <= previous.number) {
                if (revision.getRevision() == previous.number && !revision.getDigest().equals(previous.digest)) {
                    throw new IllegalArgumentException("Conflicting content for the active revision");
                }
                return;
            }
            T candidate = Objects.requireNonNull(prepare.apply(Objects.isNull(previous) ? null : previous.view));
            activate(new Generation<>(revision, candidate));
        }
    }

    private synchronized void activate(final Generation<T> next) {
        if (retained >= limit && active.readers > 0) {
            throw new IllegalStateException("Retained namespace revision limit reached");
        }
        if (Objects.isNull(active) || active.readers > 0) {
            retained++;
        }
        active = next;
    }

    /**
     * Acquire the active view for one subscription.
     * @return a closeable lease whose view is null before the first activation
     */
    public synchronized Lease<T> acquire() {
        Generation<T> current = active;
        if (Objects.isNull(current)) {
            return new Lease<>(null, null);
        }
        current.readers++;
        return new Lease<>(current.view, () -> release(current));
    }

    private synchronized void release(final Generation<T> generation) {
        if (--generation.readers == 0 && generation != active) {
            retained--;
        }
    }

    /**
     * Check whether one full snapshot reached activation.
     * @return whether an active view exists
     */
    public synchronized boolean hasActiveView() {
        return Objects.nonNull(active);
    }

    private static final class Generation<T> {

        private final long number;

        private final String digest;

        private final T view;

        private int readers;

        Generation(final NamespaceConfigRevision revision, final T view) {
            this.number = revision.getRevision();
            this.digest = revision.getDigest();
            this.view = view;
        }
    }

    /**
     * An admitted reference to a prepared view.
     * @param <T> prepared view
     */
    public static final class Lease<T> implements AutoCloseable {

        private final T view;

        private Runnable release;

        private Lease(final T view, final Runnable release) {
            this.view = view;
            this.release = release;
        }

        /**
         * Get the admitted view.
         * @return the view, or null if no revision has activated
         */
        public T getView() {
            return view;
        }

        @Override
        public synchronized void close() {
            if (Objects.nonNull(release)) {
                release.run();
                release = null;
            }
        }
    }
}
