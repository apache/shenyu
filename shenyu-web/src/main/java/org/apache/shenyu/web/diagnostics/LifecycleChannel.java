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

package org.apache.shenyu.web.diagnostics;

import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Channel;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Delivery;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Mutation;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Outcome;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Signal;

import java.lang.ref.WeakReference;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.Semaphore;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/** Local receipt history. A reconnect replaces the entire current generation. */
final class LifecycleChannel implements Channel {

    private static final String STALE = "STALE";

    private static final String UNSUPPORTED = "UNSUPPORTED";

    private static final String UNKNOWN = "UNKNOWN";

    private static final String PENDING = "PENDING";

    private static final String FAILED = "FAILED";

    private static final String STATE_KEY = "state";

    private static final String REASON_KEY = "reason";

    private static final String EVENT_ID_KEY = "eventId";

    private static final String OBSERVED_AT_EPOCH_MS_KEY = "observedAtEpochMs";

    private static final String DECISION_KEY = "decision";

    private static final String DISCONNECTED = "DISCONNECTED";

    private static final String CURSOR = "cursorAdvanced";

    private static final String COMPLETE = "COMPLETE";

    private static final String REJECTED = "REJECTED";

    private static final long TIMEOUT = TimeUnit.SECONDS.toNanos(60);

    private static final String OBSERVER_LIMIT = "OBSERVER_LIMIT";

    private static final String PARTIAL = "partial";

    private static final String RETRIED_ROWS = "retriedRows";

    private static final String RETRY_REJECTED_ROWS = "retryRejectedRows";

    private static final String SUBSCRIBER = "subscriber";

    // Shared refreshers can invoke another context's subscriber on this thread.
    private static final ThreadLocal<Event> CURRENT = new ThreadLocal<>();

    private final ConfigLifecycleEvidence store;

    private final boolean socket;

    private final String reference;

    private volatile Generations generations = new Generations(new Generation(0), null);

    private final AtomicReference<Presence> presence = new AtomicReference<>(Presence.LIVE);

    LifecycleChannel(final ConfigLifecycleEvidence store, final boolean socket, final long id) {
        this.store = store;
        this.socket = socket;
        reference = "source-" + id;
    }

    @Override
    public void signal(final Signal signal, final long value) {
        if (store.closed()) {
            return;
        }
        if (signal == Signal.OPEN || signal == Signal.DISCONNECTED) {
            boolean live = signal == Signal.OPEN;
            Presence previous = presence.getAndUpdate(state -> state.withConnection(live));
            if (previous.evicted && previous.live != live) {
                store.omitted().addAndGet(live ? 1 : -1);
            }
        }
        if (presence.get().evicted) {
            return;
        }
        Generation generation = generations.active;
        if (signal == Signal.OPEN) {
            generation.disconnect();
            Generation next = new Generation(generation.number + 1);
            next.consecutive = value;
            generations = new Generations(next, generation.number == 0 ? null : generation);
        } else {
            generation.signal(signal, value);
        }
    }

    @Override
    public Delivery begin(final ConfigGroupEnum group, final DataEventTypeEnum event, final boolean snapshot) {
        if (presence.get().evicted || store.closed() || Objects.isNull(group)) {
            return Delivery.NONE;
        }
        Event delivery = new Event(generations.active, group, event, snapshot);
        CURRENT.set(delivery);
        return delivery;
    }

    static Event current() {
        return CURRENT.get();
    }

    void evict() {
        Presence previous = presence.getAndUpdate(state -> state.live ? Presence.OMITTED : Presence.EVICTED);
        if (previous == Presence.LIVE) {
            store.omitted().incrementAndGet();
        }
    }

    boolean append(final List<Map<String, Object>> rows) {
        Generations pair = generations;
        Map<String, Object> row = pair.active.snapshot(false);
        rows.add(row);
        if (Objects.nonNull(pair.previous)) {
            rows.add(pair.previous.snapshot(true));
        }
        return row.get("groups") instanceof List<?> groups && !groups.isEmpty();
    }

    // Eviction and disconnect can race. Count each transition into or out of OMITTED once.
    private enum Presence {
        LIVE(false, true), DISCONNECTED(false, false), OMITTED(true, true), EVICTED(true, false);

        private final boolean evicted;

        private final boolean live;

        Presence(final boolean evicted, final boolean live) {
            this.evicted = evicted;
            this.live = live;
        }

        Presence withConnection(final boolean connected) {
            if (evicted) {
                return connected ? OMITTED : EVICTED;
            }
            return connected ? LIVE : DISCONNECTED;
        }
    }

    private record SourceError(String reason, long observedAt, long id) {
    }

    private record Generations(Generation active, Generation previous) {
    }

    private final class Generation {

        private final long number;

        private final Map<ConfigGroupEnum, Group> groups = new ConcurrentHashMap<>();

        private final AtomicLong ignored = new AtomicLong();

        private volatile boolean invalidated;

        private volatile boolean disconnected;

        private volatile String protocol = UNKNOWN;

        private volatile String state = UNKNOWN;

        private volatile String reason;

        private volatile SourceError lastError;

        private volatile long attemptId;

        private volatile long observedAt;

        private volatile long attempt;

        private volatile long sequence = -1;

        private volatile long consecutive;

        Generation(final long number) {
            this.number = number;
        }

        void signal(final Signal signal, final long value) {
            if (disconnected) {
                return;
            }
            switch (signal) {
                case DISCONNECTED -> disconnect();
                case LEGACY -> {
                    protocol = signal.name();
                    observedAt = System.currentTimeMillis();
                    state = UNSUPPORTED;
                    reason = "LEGACY_PROTOCOL";
                }
                case INVALIDATED -> invalidate();
                case PENDING -> {
                    invalidated = false;
                    attemptId = store.events().incrementAndGet();
                    attempt = System.nanoTime();
                    observedAt = System.currentTimeMillis();
                    reason = null;
                    protocol = UNKNOWN;
                    sequence = -1;
                    state = signal.name();
                }
                case FRAMED, STRUCTURED -> {
                    protocol = signal.name();
                    sequence = value;
                }
                case COMPLETE -> {
                    observedAt = System.currentTimeMillis();
                    state = COMPLETE;
                }
                case CONSECUTIVE_FAILURES -> consecutive = value;
                case OUT_OF_SEQUENCE, APPLICATION_FAILED, INITIAL_SYNC_TIMEOUT -> fail(signal);
                default -> {
                    lastError = new SourceError(signal.name(), System.currentTimeMillis(), store.events().incrementAndGet());
                    ignored.incrementAndGet();
                }
            }
        }

        private void invalidate() {
            invalidated = true;
            // Preserve a completed attempt or its original failure across invalidation.
            if (PENDING.equals(state)) {
                fail(Signal.INVALIDATED);
            }
        }

        private void fail(final Signal signal) {
            if (!FAILED.equals(state)) {
                observedAt = System.currentTimeMillis();
                attemptId = store.events().incrementAndGet();
                reason = signal.name();
                state = FAILED;
            }
        }

        private void disconnect() {
            if (disconnected) {
                return;
            }
            if (PENDING.equals(state)) {
                boolean expired = System.nanoTime() - attempt >= TIMEOUT;
                reason = expired ? "INITIAL_SYNC_TIMEOUT" : DISCONNECTED;
                observedAt = System.currentTimeMillis();
                state = expired ? FAILED : UNKNOWN;
            }
            disconnected = true;
        }

        Map<String, Object> snapshot(final boolean superseded) {
            Map<String, Object> row = new LinkedHashMap<>();
            row.put("source", socket ? "WEBSOCKET" : "HTTP");
            row.put("sourceRef", reference);
            if (socket) {
                connection(row, superseded);
            }
            List<Map<String, Object>> summaries = groups.values().stream().map(group -> group.snapshot(disconnected)).toList();
            row.put("groups", summaries);
            if (!disconnected && summaries.stream().anyMatch(group -> group.containsKey(PARTIAL))) {
                row.put(PARTIAL, true);
            }
            SourceError error = lastError;
            if (Objects.nonNull(error)) {
                row.put("lastError", error.reason);
                row.put("lastErrorAtEpochMs", error.observedAt);
                row.put("lastErrorId", error.id);
                row.put("errors", ignored.get());
            }
            return row;
        }

        private void connection(final Map<String, Object> row, final boolean superseded) {
            row.put("generation", number);
            row.put("connection", disconnected ? DISCONNECTED : number == 0 ? UNKNOWN : "OPEN");
            row.put("protocol", protocol);
            row.put("initialSync", initial());
            row.put("currentConfirmation", confirmation());
            row.put("freshness", disconnected ? STALE : UNKNOWN);
            if (disconnected) {
                row.put("freshnessReason", superseded ? "SUPERSEDED" : DISCONNECTED);
            }
            row.put("consecutiveFailures", consecutive);
            if (sequence >= 0) {
                row.put("sequence", sequence);
            }
        }

        private Map<String, Object> initial() {
            if (PENDING.equals(state) && System.nanoTime() - attempt >= TIMEOUT) {
                return Map.of(STATE_KEY, FAILED, REASON_KEY, "INITIAL_SYNC_TIMEOUT", EVENT_ID_KEY, attemptId,
                        OBSERVED_AT_EPOCH_MS_KEY, observedAt + TimeUnit.NANOSECONDS.toMillis(TIMEOUT));
            }
            Map<String, Object> result = new LinkedHashMap<>();
            result.put(STATE_KEY, state);
            if (FAILED.equals(state)) {
                result.put(EVENT_ID_KEY, attemptId);
            }
            if (Objects.nonNull(reason)) {
                result.put(REASON_KEY, reason);
            }
            if (observedAt > 0) {
                result.put(OBSERVED_AT_EPOCH_MS_KEY, observedAt);
            }
            return result;
        }

        private Map<String, String> confirmation() {
            if (disconnected) {
                return Map.of(STATE_KEY, UNKNOWN, REASON_KEY, DISCONNECTED);
            }
            if (UNSUPPORTED.equals(state)) {
                return Map.of(STATE_KEY, state, REASON_KEY, "LEGACY_PROTOCOL");
            }
            if (invalidated) {
                return Map.of(STATE_KEY, UNKNOWN, REASON_KEY, Signal.INVALIDATED.name());
            }
            return Map.of(STATE_KEY, COMPLETE.equals(state) ? "OBSERVED" : UNKNOWN);
        }
    }

    final class Event implements Delivery {

        private final Generation generation;

        private final ConfigGroupEnum group;

        private final long id = store.events().incrementAndGet();

        private final long nanos = System.nanoTime();

        private final Map<String, Object> fields = new LinkedHashMap<>();

        private Map<String, Long> subscriber;

        private Event outer = CURRENT.get();

        private CompletableFuture<Boolean> result;

        private long retried;

        private long rejectedRetries;

        private Signal phase;

        private boolean duplicate;

        Event(final Generation generation, final ConfigGroupEnum group, final DataEventTypeEnum event, final boolean snapshot) {
            this.generation = generation;
            this.group = group;
            fields.put("group", group.name());
            fields.put(EVENT_ID_KEY, id);
            fields.put(OBSERVED_AT_EPOCH_MS_KEY, System.currentTimeMillis());
            fields.put(STATE_KEY, "OBSERVED");
            if (Objects.nonNull(event)) {
                fields.put("eventType", event.name());
                fields.put("fullSnapshot", snapshot);
                fields.put("ordering", UNSUPPORTED);
            }
        }

        boolean accepts(final ConfigLifecycleEvidence owner) {
            if (store == owner) {
                return true;
            }
            fields.put(SUBSCRIBER, Map.of(STATE_KEY, UNKNOWN, REASON_KEY, "CONTEXT_MISMATCH"));
            return false;
        }

        boolean matches(final String kind) {
            return group.name().equals(kind);
        }

        void record(final String kind, final Mutation mutation, final Outcome outcome) {
            if (matches(kind)) {
                String outcomeKey = switch (outcome) {
                    case RETURNED -> "returned";
                    case FAILED, CACHE_ERROR -> "failed";
                    case INVALID -> "invalid";
                    case NO_HANDLER -> "noHandler";
                };
                increment(outcomeKey);
                if (outcome == Outcome.CACHE_ERROR) {
                    increment("cacheErrors");
                }
                String mutationKey = switch (mutation) {
                    case WRITTEN -> "written";
                    case REMOVED -> "removed";
                    case UNCHANGED -> "unchanged";
                    case UNKNOWN -> "unknown";
                    case CLEARED -> "clears";
                };
                increment(mutationKey);
            }
        }

        void batch(final ConfigGroupEnum kind, final boolean failed) {
            if (group == kind) {
                increment(failed ? "batchCacheErrors" : "clears");
            }
        }

        void removed(final ConfigGroupEnum kind, final int count) {
            if (group == kind && Objects.nonNull(subscriber)) {
                // Snapshot callbacks ran before their batch write. Resolve the mutation without counting the callback twice.
                subscriber.computeIfPresent("unknown", (key, value) -> value > count ? value - count : null);
                subscriber.merge("removed", (long) count, Long::sum);
            }
        }

        private void increment(final String field) {
            if (Objects.isNull(subscriber)) {
                subscriber = new LinkedHashMap<>();
            }
            subscriber.merge(field, 1L, Long::sum);
        }

        void identify(final Map<String, Object> row) {
            row.put("sourceRef", reference);
            row.put(EVENT_ID_KEY, id);
            row.put("generation", generation.number);
        }

        @Override
        public void signal(final Signal signal, final long value) {
            switch (signal) {
                case DECODE, REFRESH -> phase = signal;
                case RETRY -> {
                    fields.put(CURSOR, false);
                    fields.put(RETRIED_ROWS, 0L);
                    fields.put(RETRY_REJECTED_ROWS, 0L);
                }
                case RETRIED_ROW -> fields.put(RETRIED_ROWS, ++retried);
                case RETRY_REJECTED -> fields.put(RETRY_REJECTED_ROWS, ++rejectedRetries);
                case ADVANCED -> fields.put(CURSOR, true);
                case SOURCE_TIME -> fields.put("lastModifyTime", value);
                case FILTERED -> fields.put("filtered", value);
                case UPDATED, UNCHANGED -> fields.put(DECISION_KEY, signal.name());
                case PENDING, IN_FLIGHT -> {
                    fields.put(DECISION_KEY, signal.name());
                    fields.put(CURSOR, false);
                }
                case APPLICATION_FAILED -> {
                    failed();
                    fields.put(CURSOR, false);
                }
                case FAILED -> failed();
                case STALE -> {
                    fields.put(DECISION_KEY, STALE);
                    fields.put(REASON_KEY, "SOURCE_TIME_NOT_NEWER");
                }
                default -> {
                    fields.put(DECISION_KEY, REJECTED);
                    fields.put(REASON_KEY, signal.name());
                }
            }
        }

        private void failed() {
            fields.put(DECISION_KEY, FAILED);
            if (Objects.nonNull(phase)) {
                fields.put("phase", phase.name());
            }
            if (phase == Signal.DECODE) {
                fields.put(CURSOR, false);
                fields.put(REASON_KEY, "PARSE_ERROR");
            } else {
                fields.put(REASON_KEY, "APPLICATION_FAILED");
            }
        }

        @Override
        public void application(final CompletableFuture<Boolean> future, final boolean shared) {
            result = future;
            duplicate = shared;
        }

        @Override
        public void close() {
            if (Objects.isNull(outer)) {
                CURRENT.remove();
            } else {
                CURRENT.set(outer);
                outer = null;
            }
            if (!presence.get().evicted && !store.closed() && generations.active == generation && !generation.disconnected) {
                if (Objects.nonNull(subscriber)) {
                    fields.putIfAbsent(SUBSCRIBER, Map.copyOf(subscriber));
                }
                Group history = generation.groups.computeIfAbsent(group, ignored -> new Group(generation));
                history.publish(this);
            }
        }
    }

    /** One immutable publication keeps a delivery and its completion consistent for readers. */
    private record Observation(long id, long started, long application, String completion,
                               Map<String, Object> fields, Map<String, Object> failure, Map<String, Object> success) {

        private static final Observation EMPTY = new Observation(0, 0, 0, UNKNOWN, Map.of(), null, null);

        private String duplicate() {
            return switch (completion) {
                case PENDING -> "PENDING_SHARED";
                case "SUCCEEDED" -> "DUPLICATE_AFTER_SUCCESS";
                default -> "DUPLICATE";
            };
        }

        private Observation ruleCompleted(final long eventId, final Map<String, Object> original, final boolean applied) {
            // A poll while another snapshot is in flight must keep its own decision.
            Map<String, Object> previous = applied ? success : failure;
            if (Objects.nonNull(previous) && (long) previous.get(EVENT_ID_KEY) > eventId) {
                return this;
            }
            Map<String, Object> outcome = new LinkedHashMap<>(original);
            outcome.put(DECISION_KEY, applied ? Signal.UPDATED.name() : FAILED);
            outcome.put(CURSOR, applied);
            outcome.put("completedAtEpochMs", System.currentTimeMillis());
            if (!applied) {
                outcome.put("phase", Signal.REFRESH.name());
                outcome.put(REASON_KEY, Signal.APPLICATION_FAILED.name());
            }
            Map<String, Object> result = Map.copyOf(outcome);
            return new Observation(id, started, application, completion, id == eventId ? result : fields,
                    applied ? failure : result, applied ? result : success);
        }

        private Observation completed(final boolean applied) {
            long now = System.currentTimeMillis();
            Map<String, Object> result = applied ? Map.of(EVENT_ID_KEY, application, OBSERVED_AT_EPOCH_MS_KEY, now)
                    : Map.of(EVENT_ID_KEY, application, OBSERVED_AT_EPOCH_MS_KEY, now, REASON_KEY, "APPLICATION_FAILED");
            return new Observation(id, started, application, applied ? "SUCCEEDED" : FAILED, fields,
                    applied ? failure : result, applied ? result : success);
        }
    }

    private final class Group {

        private final AtomicLong missed = new AtomicLong();

        private final AtomicReference<Observation> current = new AtomicReference<>(Observation.EMPTY);

        private final Generation generation;

        Group(final Generation generation) {
            this.generation = generation;
        }

        void publish(final Event event) {
            boolean observed = !event.duplicate && Objects.nonNull(event.result);
            boolean attach = observed && store.observers().tryAcquire();
            if (observed && !attach) {
                observerUnavailable(event);
            }
            Observation before = current.get();
            // A completion can race a duplicate. Retry once against the completed application.
            for (int attempt = 0; attempt < 2 && before.id < event.id; attempt++) {
                Observation published = next(before, event, attach);
                if (current.compareAndSet(before, published)) {
                    if (attach) {
                        track(event.result, event.id, published.fields);
                    }
                    return;
                }
                before = current.get();
            }
            if (attach) {
                store.observers().release();
            }
            missed.accumulateAndGet(event.id, Math::max);
            store.lost().incrementAndGet();
        }

        private void observerUnavailable(final Event event) {
            event.fields.put(REASON_KEY, OBSERVER_LIMIT);
            if (!socket) {
                event.fields.put(DECISION_KEY, UNKNOWN);
                event.fields.remove(CURSOR);
            }
            missed.accumulateAndGet(event.id, Math::max);
            store.lost().incrementAndGet();
        }

        private Observation next(final Observation before, final Event event, final boolean attach) {
            Map<String, Object> fields = event.fields;
            String decision = (String) fields.get(DECISION_KEY);
            boolean failed = FAILED.equals(decision);
            boolean rejected = REJECTED.equals(decision);
            long application = event.duplicate ? before.application : event.id;
            String completion = completion(before, event, failed, attach);
            if (socket) {
                String delivery = rejected ? REJECTED : "DISPATCHED";
                fields.put("delivery", event.duplicate ? before.duplicate() : delivery);
                fields.put("applicationId", application);
            } else {
                cursor(fields, decision);
            }
            Map<String, Object> snapshot = Map.copyOf(fields);
            return new Observation(event.id, event.nanos, application, completion, snapshot,
                    failed || rejected ? snapshot : before.failure, "UPDATED".equals(decision) ? snapshot : before.success);
        }

        private void cursor(final Map<String, Object> fields, final String decision) {
            if (REJECTED.equals(decision) || "UNCHANGED".equals(decision) || STALE.equals(decision)) {
                fields.putIfAbsent(CURSOR, false);
            } else if (!fields.containsKey(CURSOR)) {
                fields.put("cursorReason", "NO_OBSERVATION");
            }
        }

        private String completion(final Observation before, final Event event, final boolean failed, final boolean attach) {
            if (event.duplicate) {
                return before.completion;
            }
            if (failed) {
                return FAILED;
            }
            return attach ? PENDING : UNKNOWN;
        }

        private void track(final CompletableFuture<Boolean> future, final long id, final Map<String, Object> fields) {
            WeakReference<Group> weak = new WeakReference<>(this);
            Semaphore permits = store.observers();
            future.whenComplete((value, error) -> {
                permits.release();
                Group target = weak.get();
                if (Objects.nonNull(target)) {
                    target.complete(id, fields, Boolean.TRUE.equals(value));
                }
            });
        }

        private void complete(final long id, final Map<String, Object> fields, final boolean applied) {
            for (int attempt = 0; attempt < 2; attempt++) {
                Observation old = current.get();
                if (generation.disconnected || store.closed() || presence.get().evicted) {
                    return;
                }
                if (socket && old.application != id) {
                    return;
                }
                Observation next = socket ? old.completed(applied) : old.ruleCompleted(id, fields, applied);
                if (current.compareAndSet(old, next)) {
                    return;
                }
            }
            missed.accumulateAndGet(id, Math::max);
            store.lost().incrementAndGet();
        }

        Map<String, Object> snapshot(final boolean stale) {
            Observation latest = current.get();
            Map<String, Object> row = new LinkedHashMap<>(latest.fields);
            if (!stale && missed.get() > 0 && missed.get() >= latest.application) {
                row.put(PARTIAL, true);
            }
            row.put("ageMs", TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - latest.started));
            row.put("freshness", stale ? STALE : UNKNOWN);
            if (socket) {
                row.put("completion", latest.completion);
            }
            if (Objects.nonNull(latest.failure)) {
                row.put("lastFailure", latest.failure);
            }
            if (Objects.nonNull(latest.success)) {
                row.put("lastSuccess", latest.success);
            }
            return row;
        }
    }
}
