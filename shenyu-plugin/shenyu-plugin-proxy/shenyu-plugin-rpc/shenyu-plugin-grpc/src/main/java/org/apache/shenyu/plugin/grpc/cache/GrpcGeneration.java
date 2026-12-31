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

package org.apache.shenyu.plugin.grpc.cache;

import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.plugin.base.lifecycle.ResourceRetirementSource.SelectorLink;
import org.apache.shenyu.plugin.grpc.client.ShenyuGrpcClient;

import java.lang.ref.WeakReference;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;

/** One published resource. Terminal rows retain neither the client nor a namespace. */
final class GrpcGeneration {

    private final String reference = UUID.randomUUID().toString();

    private final WeakReference<GrpcRetirement> owner;

    private final String pluginRef;

    private final String selectorRef;

    private final String digest;

    private final GrpcRetirement.Origin origin;

    private final WeakReference<SelectorData> selector;

    private volatile String namespace;

    private ShenyuGrpcClient client;

    private final AtomicBoolean conflict = new AtomicBoolean();

    private volatile Observation observation;

    private long started;

    private long grace;

    private long ended;

    private int finalCalls;

    private boolean gracefulFailed;

    private boolean exhausted;

    private int attempts;

    private int failures;

    private int pending;

    private State state = State.ACTIVE;

    GrpcGeneration(final GrpcRetirement.Binding binding, final ShenyuGrpcClient client, final String pluginRef) {
        owner = binding.owner();
        selector = binding.selector();
        namespace = binding.namespace();
        selectorRef = binding.selectorRef();
        digest = binding.digest();
        origin = binding.origin();
        this.pluginRef = pluginRef;
        this.client = client;
    }

    void published() {
        refresh();
    }

    // Publish a coherent view. Bundle readers must never delay a registry transition.
    private void refresh() {
        observation = new Observation(state, client, ended, finalCalls, gracefulFailed, attempts, failures, exhausted, pending > 0);
    }

    GrpcRetirement.Binding restore() {
        // Re-enabling carries ownership only. No selector handle was observed during restoration.
        return conflict.get() ? null : new GrpcRetirement.Binding(owner, namespace, selectorRef, "", new WeakReference<>(null), GrpcRetirement.Origin.RESTORE);
    }

    void checkScope(final GrpcRetirement source, final String scope) {
        GrpcRetirement context = owner.get();
        if (Objects.isNull(source) || source != context || !Objects.equals(scope, namespace)) {
            if (!conflict.compareAndSet(false, true)) {
                return;
            }
            if (Objects.nonNull(context)) {
                context.conflict();
            }
            if (Objects.nonNull(source) && context != source) {
                source.conflict();
            }
        }
    }

    boolean matches(final SelectorData candidate) {
        Observation current = observation;
        return Objects.nonNull(current) && !conflict.get() && current.state() == State.ACTIVE && selector.get() == candidate;
    }

    SelectorLink verify(final String ref) {
        return selectorRef.equals(ref) && !conflict.get() ? new SelectorLink(ref, reference) : null;
    }

    boolean conflicted() {
        return conflict.get();
    }

    synchronized void retire(final long now, final long graceNanos) {
        started = now;
        grace = graceNanos;
        pending++;
        state = State.RETIRING;
        refresh();
    }

    synchronized void forcing() {
        pending++;
        refresh();
    }

    synchronized void completed(final boolean forced, final boolean failed, final boolean exhausted) {
        pending--;
        if (forced) {
            attempts++;
            this.exhausted = exhausted;
            if (failed) {
                failures++;
            }
        } else {
            gracefulFailed = failed;
        }
        refresh();
    }

    synchronized void terminate(final long now, final Set<GrpcRetirement> histories) {
        ended = now;
        try {
            finalCalls = client.activeCalls();
        } catch (RuntimeException ignored) {
            finalCalls = -1;
        }
        client = null;
        selector.clear();
        namespace = null;
        state = State.TERMINATED;
        refresh();
        GrpcRetirement context = owner.get();
        if (Objects.nonNull(context)) {
            context.terminated(this, histories, now);
        }
    }

    boolean expired(final long now, final long ttl) {
        Observation current = observation;
        return Objects.nonNull(current) && current.state() == State.TERMINATED && now - current.ended() >= ttl;
    }

    Sample sample(final long now) {
        Observation current = observation;
        if (Objects.isNull(current)) {
            return null;
        }
        Map<String, Object> row = new LinkedHashMap<>();
        row.put("generationRef", reference);
        row.put("pluginInstanceRef", pluginRef);
        row.put("selectorRef", selectorRef);
        row.put("creationSource", origin.name());
        if (!digest.isEmpty()) {
            row.put("observedHandleDigest", digest);
        } else {
            row.put("handleEvidence", "UNKNOWN");
        }
        row.put("state", current.state().name());
        int calls = Objects.isNull(current.client()) ? current.finalCalls() : current.client().activeCalls();
        if (calls >= 0) {
            row.put("activeCalls", calls);
        } else {
            row.put("callEvidence", "UNKNOWN");
        }
        if (current.state() != State.ACTIVE) {
            addRetirement(row, current, now);
        }
        return !conflict.get() && current == observation ? new Sample(current.priority(calls), row) : null;
    }

    private void addRetirement(final Map<String, Object> row, final Observation current, final long now) {
        long age = Math.max(0, (current.state() == State.TERMINATED ? current.ended() : now) - started);
        row.put("retirementAgeMs", TimeUnit.NANOSECONDS.toMillis(age));
        row.put("graceMs", TimeUnit.NANOSECONDS.toMillis(grace));
        row.put("remainingGraceMs", TimeUnit.NANOSECONDS.toMillis(Math.max(0, grace - age)));
        row.put("gracefulFailures", current.gracefulFailed() ? 1 : 0);
        row.put("forceAttempts", current.attempts());
        row.put("forceExhausted", current.exhausted());
        row.put("forceFailures", current.failures());
        row.put("shutdownPending", current.pending());
    }

    private record Observation(State state, ShenyuGrpcClient client, long ended, int finalCalls,
                               boolean gracefulFailed, int attempts, int failures, boolean exhausted, boolean pending) {

        Priority priority(final int calls) {
            boolean failed = gracefulFailed || failures > 0;
            if (state == State.TERMINATED) {
                return failed ? Priority.TERMINATED_FAILED : Priority.TERMINATED;
            }
            if (state == State.ACTIVE) {
                return Priority.ACTIVE;
            }
            if (exhausted) {
                return Priority.EXHAUSTED;
            }
            if (failed) {
                return Priority.RETIRING_FAILED;
            }
            return calls > 0 ? Priority.DRAINING : Priority.RETIRING;
        }
    }

    record Sample(Priority priority, Map<String, Object> row) {
    }

    enum Priority {
        EXHAUSTED, RETIRING_FAILED, DRAINING, RETIRING, TERMINATED_FAILED, ACTIVE, TERMINATED
    }

    private enum State {
        ACTIVE, RETIRING, TERMINATED
    }
}
