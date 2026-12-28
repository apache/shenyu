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

import org.apache.shenyu.common.dto.BaseData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.InitialSyncApplication;
import org.apache.shenyu.plugin.base.lifecycle.ResourceRetirementSource;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder;

import javax.crypto.Mac;
import javax.crypto.spec.SecretKeySpec;
import java.nio.charset.StandardCharsets;
import java.security.GeneralSecurityException;
import java.security.SecureRandom;
import java.util.ArrayList;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.UUID;
import java.util.concurrent.ConcurrentSkipListMap;
import java.util.concurrent.Semaphore;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReferenceArray;
import java.util.concurrent.atomic.LongAdder;

/** Per-context bounded evidence. No DTO, exception or application future is retained. */
public final class ConfigLifecycleEvidence implements ConfigLifecycleRecorder, ResourceRetirementSource.References, AutoCloseable {

    private static final String REF_KEY = "ref";

    private static final String REF_REASON = "refReason";

    private static final String REASON_KEY = "reason";

    private static final String STATE_KEY = "state";

    private static final int KEY_BYTES = 32;

    private static final int MAX_SOURCES = 8;

    private static final int MAX_FAILURES = 16;

    private static final int MAX_OBSERVERS = 64;

    private static final int MAX_LABEL = 64;

    private static final int MAX_HANDLE = 65536;

    private static final int MAX_ID = 256;

    private static final String ALGORITHM = "HmacSHA256";

    private final DiagnosticRedactor redactor;

    private final long started = System.currentTimeMillis();

    private final String boot = UUID.randomUUID().toString();

    private final SecretKeySpec key;

    private final Map<String, Counts> counts = new LinkedHashMap<>();

    private final AtomicReferenceArray<Map<String, Object>> failures = new AtomicReferenceArray<>(MAX_FAILURES);

    private final AtomicLong rejected = new AtomicLong();

    private final AtomicLong sequence = new AtomicLong();

    private final AtomicInteger writers = new AtomicInteger();

    private final ConcurrentSkipListMap<Long, LifecycleChannel> sockets = new ConcurrentSkipListMap<>();

    private final ConcurrentSkipListMap<Long, LifecycleChannel> pollers = new ConcurrentSkipListMap<>();

    private final String[] unsupported = {"ZOOKEEPER", "ETCD", "NACOS", "APOLLO", "FILE"};

    private final AtomicInteger omitted = new AtomicInteger();

    private final AtomicLong events = new AtomicLong();

    private final Semaphore observers = new Semaphore(MAX_OBSERVERS);

    private final AtomicLong lost = new AtomicLong();

    private volatile boolean closed;

    public ConfigLifecycleEvidence() {
        this(new DiagnosticRedactor());
    }

    ConfigLifecycleEvidence(final DiagnosticRedactor redactor) {
        this.redactor = redactor;
        counts.put("PLUGIN", new Counts());
        counts.put("SELECTOR", new Counts());
        counts.put("RULE", new Counts());
        byte[] bytes = new byte[KEY_BYTES];
        new SecureRandom().nextBytes(bytes);
        key = new SecretKeySpec(bytes, ALGORITHM);
    }

    String bootId() {
        return boot;
    }

    @Override
    public String selectorRef(final String namespace, final String plugin, final String id) {
        if (closed || Objects.isNull(namespace) || namespace.isBlank()) {
            return null;
        }
        Map<String, Object> entry = new LinkedHashMap<>();
        try {
            reference(new String[]{ConfigGroupEnum.SELECTOR.name(), namespace, plugin, null, id}, id, entry, REF_KEY);
            return (String) entry.get(REF_KEY);
        } catch (GeneralSecurityException ignored) {
            return null;
        }
    }

    @Override
    public String handleDigest(final String handle) {
        return Objects.nonNull(handle) && handle.length() <= MAX_HANDLE ? redactor.digest(handle) : "";
    }

    @Override
    public void writing(final boolean started) {
        if (closed) {
            return;
        }
        if (started) {
            writers.incrementAndGet();
        }
        sequence.incrementAndGet();
        if (!started) {
            writers.decrementAndGet();
        }
    }

    AtomicInteger omitted() {
        return omitted;
    }

    AtomicLong events() {
        return events;
    }

    Semaphore observers() {
        return observers;
    }

    AtomicLong lost() {
        return lost;
    }

    boolean closed() {
        return closed;
    }

    long stamp() {
        long value = sequence.get();
        return writers.get() == 0 ? value : -1;
    }

    @Override
    public void cleared(final ConfigGroupEnum kind) {
        batch(kind, false);
    }

    @Override
    public void batchRemoved(final ConfigGroupEnum kind, final int count) {
        if (closed || count <= 0) {
            return;
        }
        LifecycleChannel.Event event = LifecycleChannel.current();
        if (Objects.nonNull(event)) {
            if (!event.accepts(this)) {
                return;
            }
            event.removed(kind, count);
        }
        Counts counter = counts.get(kind.name());
        counter.batchRemoved.add(count);
        counter.cached = Mutation.REMOVED;
    }

    @Override
    public void batchCacheFailed(final ConfigGroupEnum kind) {
        batch(kind, true);
    }

    private void batch(final ConfigGroupEnum kind, final boolean failed) {
        if (closed) {
            return;
        }
        LifecycleChannel.Event event = LifecycleChannel.current();
        if (Objects.nonNull(event)) {
            if (!event.accepts(this)) {
                return;
            }
            event.batch(kind, failed);
        }
        Counts counter = counts.get(kind.name());
        if (failed) {
            counter.batchCacheErrors.increment();
            counter.lastFailure.accumulateAndGet(System.currentTimeMillis(), Math::max);
        } else {
            counter.clears.increment();
        }
    }

    @Override
    public void row(final BaseData data, final boolean delete, final Mutation mutation, final Outcome outcome) {
        if (data instanceof PluginData) {
            record(ConfigGroupEnum.PLUGIN.name(), data, delete, mutation, outcome);
        } else if (data instanceof SelectorData) {
            record(ConfigGroupEnum.SELECTOR.name(), data, delete, mutation, outcome);
        } else if (data instanceof RuleData) {
            record(ConfigGroupEnum.RULE.name(), data, delete, mutation, outcome);
        }
    }

    @Override
    public void invalid(final ConfigGroupEnum kind) {
        record(kind.name(), null, false, Mutation.UNKNOWN, Outcome.INVALID);
    }

    private void record(final String kind, final BaseData data, final boolean delete, final Mutation mutation, final Outcome outcome) {
        if (closed) {
            return;
        }
        try {
            LifecycleChannel.Event event = LifecycleChannel.current();
            if (Objects.nonNull(event)) {
                if (!event.accepts(this)) {
                    return;
                }
                event.record(kind, mutation, outcome);
            }
            Counts counter = counts.get(kind);
            counter.record(outcome, mutation);
            if (outcome == Outcome.FAILED || outcome == Outcome.INVALID || outcome == Outcome.CACHE_ERROR) {
                Map<String, Object> entry = rejection(kind, data, outcome);
                entry.put("operation", delete ? "DELETE" : "UPSERT");
                entry.put("cached", mutation.name());
                failures.set((int) (rejected.getAndIncrement() % MAX_FAILURES), entry);
            }
        } catch (RuntimeException | GeneralSecurityException ignored) {
            lost.incrementAndGet();
        }
    }

    private Map<String, Object> rejection(final String kind, final BaseData data, final Outcome outcome) throws GeneralSecurityException {
        Map<String, Object> entry = new LinkedHashMap<>();
        LifecycleChannel.Event event = LifecycleChannel.current();
        if (Objects.nonNull(event) && event.matches(kind)) {
            event.identify(entry);
        } else {
            entry.put("eventId", events.incrementAndGet());
        }
        entry.put("kind", kind);
        entry.put("observedAtEpochMs", System.currentTimeMillis());
        entry.put("duringInitialSync", InitialSyncApplication.isActive());
        entry.put(REASON_KEY, switch (outcome) {
            case FAILED -> "HANDLER_ERROR";
            case CACHE_ERROR -> "CACHE_ERROR";
            default -> "INVALID_OBJECT";
        });
        if (Objects.nonNull(data)) {
            identifyObject(kind, data, entry);
        } else {
            entry.put(REF_REASON, "IDENTITY_UNAVAILABLE");
        }
        return entry;
    }

    private void identifyObject(final String kind, final BaseData data, final Map<String, Object> entry) throws GeneralSecurityException {
        String plugin = data instanceof SelectorData selector ? selector.getPluginName()
                : data instanceof RuleData rule ? rule.getPluginName() : data.getName();
        if (Objects.nonNull(plugin) && plugin.length() <= MAX_LABEL && plugin.equals(PluginEnum.getPluginEnumByName(plugin).getName())) {
            entry.put("pluginName", plugin);
        } else {
            reference(new String[]{"PLUGIN_REF", data.getNamespaceId(), plugin}, plugin, entry, "pluginRef");
        }
        String parent = data instanceof RuleData rule ? rule.getSelectorId() : null;
        String[] parts = {kind, data.getNamespaceId(), plugin, parent, data.getId()};
        reference(parts, data.getId(), entry, REF_KEY);
    }

    private void reference(final String[] parts, final String id, final Map<String, Object> entry, final String field) throws GeneralSecurityException {
        String reason = field + "Reason";
        Mac mac = Mac.getInstance(ALGORITHM);
        mac.init(key);
        for (String part : parts) {
            if (Objects.nonNull(part) && part.length() > MAX_ID) {
                entry.put(reason, "OVERSIZED");
                return;
            }
            String value = Objects.isNull(part) ? "-1:" : part.length() + ":" + part;
            mac.update(value.getBytes(StandardCharsets.UTF_8));
        }
        if (Objects.nonNull(id) && !id.isBlank()) {
            entry.put(field, Base64.getUrlEncoder().withoutPadding().encodeToString(mac.doFinal()));
        } else {
            entry.put(reason, "IDENTITY_UNAVAILABLE");
        }
    }

    @Override
    public Channel channel(final boolean websocket) {
        if (closed) {
            return Channel.NONE;
        }
        long id = events.incrementAndGet();
        LifecycleChannel channel = new LifecycleChannel(this, websocket, id);
        ConcurrentSkipListMap<Long, LifecycleChannel> sources = websocket ? sockets : pollers;
        sources.put(id, channel);
        if (sources.size() > MAX_SOURCES) {
            Map.Entry<Long, LifecycleChannel> oldest = sources.pollFirstEntry();
            if (Objects.nonNull(oldest)) {
                oldest.getValue().evict();
                lost.incrementAndGet();
            }
        }
        return channel;
    }

    Map<String, Object> snapshot() {
        Map<String, Object> result = new LinkedHashMap<>();
        result.put("diagnosticsBootId", boot);
        result.put("startedAtEpochMs", started);
        result.put("relatedSections", List.of("plugins", "config-digest"));
        result.put("stages", Map.of("desired", unavailable("DESIRED_STATE_NOT_VISIBLE"),
                "prepared", unavailable("NO_PREPARE_EVIDENCE"), "active", unavailable("NO_ACTIVATION_EVIDENCE"),
                "retired", unavailable("NO_RETIREMENT_EVIDENCE"), "acknowledged", unavailable("ACKNOWLEDGEMENT_NOT_REPORTED")));
        Map<String, Object> coverage = new LinkedHashMap<>();
        for (String source : unsupported) {
            coverage.put(source, unavailable("SOURCE_NOT_INSTRUMENTED"));
        }
        List<Map<String, Object>> receipts = new ArrayList<>();
        snapshotSources("WEBSOCKET", sockets, coverage, receipts);
        snapshotSources("HTTP", pollers, coverage, receipts);
        result.put("sourceCoverage", coverage);
        result.put("receipts", receipts);
        result.put("subscriber", subscriber());
        int missing = omitted.get();
        if (missing > 0) {
            result.put("omittedSources", missing);
        }
        if (missing > 0 || receipts.stream().anyMatch(row -> row.containsKey("partial"))) {
            result.put("partial", true);
        }
        result.put("observationsLost", lost.get());
        return result;
    }

    private void snapshotSources(final String kind, final Map<Long, LifecycleChannel> sources,
                                 final Map<String, Object> coverage, final List<Map<String, Object>> receipts) {
        boolean observed = false;
        for (LifecycleChannel channel : sources.values().stream().limit(MAX_SOURCES).toList()) {
            observed |= channel.append(receipts);
        }
        coverage.put(kind, observed ? Map.of(STATE_KEY, "OBSERVED") : Map.of(STATE_KEY, "UNKNOWN", REASON_KEY, "NO_OBSERVATION"));
    }

    private Map<String, Object> unavailable(final String reason) {
        return Map.of(STATE_KEY, "UNSUPPORTED", REASON_KEY, reason);
    }

    private Map<String, Object> subscriber() {
        long total = rejected.get();
        List<Map<String, Object>> rows = new ArrayList<>();
        for (long i = Math.max(0, total - MAX_FAILURES); i < total; i++) {
            Map<String, Object> row = failures.get((int) (i % MAX_FAILURES));
            if (Objects.nonNull(row)) {
                rows.add(row);
            }
        }
        List<Map<String, Object>> kinds = new ArrayList<>();
        counts.forEach((kind, value) -> kinds.add(value.snapshot(kind)));
        return Map.of("kinds", kinds, "recentRejections", rows, "rejectionsDropped", Math.max(0, total - MAX_FAILURES),
                "otherGroups", Map.of(STATE_KEY, "UNKNOWN", REASON_KEY, "GROUP_NOT_INSTRUMENTED"));
    }

    @Override
    public void close() {
        closed = true;
        sockets.clear();
        pollers.clear();
    }

    private static final class Counts {

        private final LongAdder returned = new LongAdder();

        private final LongAdder failed = new LongAdder();

        private final LongAdder cacheErrors = new LongAdder();

        private final LongAdder batchRemoved = new LongAdder();

        private final LongAdder batchCacheErrors = new LongAdder();

        private final LongAdder invalid = new LongAdder();

        private final LongAdder missing = new LongAdder();

        private final LongAdder clears = new LongAdder();

        private volatile Mutation cached = Mutation.UNKNOWN;

        private final AtomicLong lastReturn = new AtomicLong();

        private final AtomicLong lastFailure = new AtomicLong();

        private void record(final Outcome outcome, final Mutation mutation) {
            cached = mutation;
            switch (outcome) {
                case RETURNED -> {
                    returned.increment();
                    lastReturn.accumulateAndGet(System.currentTimeMillis(), Math::max);
                }
                case FAILED, CACHE_ERROR -> {
                    failed.increment();
                    if (outcome == Outcome.CACHE_ERROR) {
                        cacheErrors.increment();
                    }
                    lastFailure.accumulateAndGet(System.currentTimeMillis(), Math::max);
                }
                case INVALID -> invalid.increment();
                case NO_HANDLER -> missing.increment();
                default -> throw new IllegalStateException();
            }
        }

        private Map<String, Object> snapshot(final String kind) {
            Map<String, Object> row = new LinkedHashMap<>(Map.of("kind", kind, "returned", returned.sum(),
                    "failed", failed.sum(), "invalid", invalid.sum(), "noHandler", missing.sum(),
                    "clears", clears.sum(), "cacheErrors", cacheErrors.sum(), "batchCacheErrors", batchCacheErrors.sum(),
                    "batchRemoved", batchRemoved.sum(), "lastCached", cached.name()));
            if (lastReturn.get() > 0) {
                row.put("lastReturnEpochMs", lastReturn.get());
            }
            if (lastFailure.get() > 0) {
                row.put("lastFailureEpochMs", lastFailure.get());
            }
            return row;
        }
    }
}
