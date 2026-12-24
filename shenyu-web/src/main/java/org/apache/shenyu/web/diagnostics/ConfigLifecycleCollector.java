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

import org.apache.shenyu.common.utils.GsonUtils;

import java.nio.charset.StandardCharsets;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;

/** Renders bounded diagnostic evidence on demand. */
final class ConfigLifecycleCollector implements SectionCollector {

    private static final String PARTIAL = "partial";

    private static final String STAGES_KEY = "stages";

    private static final String RECEIPTS = "receipts";

    private static final String SUBSCRIBER = "subscriber";

    private static final String REJECTIONS = "recentRejections";

    private static final String GROUPS = "groups";

    private static final String FAILURE = "lastFailure";

    private static final String INITIAL_SYNC = "initialSync";

    private static final String LAST_ERROR = "lastError";

    private static final String ERROR_TIME = "lastErrorAtEpochMs";

    private static final String EVENT_ID = "eventId";

    private final ConfigLifecycleEvidence evidence;

    private final DiagnosticRedactor redactor;

    private final AtomicBoolean collecting = new AtomicBoolean();

    ConfigLifecycleCollector(final ConfigLifecycleEvidence evidence, final DiagnosticRedactor redactor) {
        this.evidence = evidence;
        this.redactor = redactor;
    }

    @Override
    public String name() {
        return "config-lifecycle";
    }

    @Override
    public DiagnosticSection collect(final DiagnosticBudget budget) {
        long now = System.currentTimeMillis();
        long start = System.nanoTime();
        if (budget.shouldStop() || budget.maxBytes() <= 0 || !collecting.compareAndSet(false, true)) {
            return DiagnosticSection.of(name(), SectionStatus.SKIPPED, now, 0, "Unavailable collection budget");
        }
        try {
            return renderSection(budget, now, start);
        } finally {
            collecting.set(false);
        }
    }

    private DiagnosticSection renderSection(final DiagnosticBudget budget, final long now, final long start) {
        Map<String, Object> root = evidence.snapshot();
        byte[] minimal = priorityContent(root, budget);
        if (minimal.length > budget.maxBytes() || budget.isCancelled()) {
            return DiagnosticSection.of(name(), SectionStatus.SKIPPED, now, 0, "Insufficient collection budget");
        }
        Map<String, Object> summary = new LifecycleCacheSummary(budget).collect(evidence);
        root.put("cacheSummary", summary);
        boolean partial = Boolean.FALSE.equals(summary.get("complete"));
        byte[] json = fit(root, budget);
        if (json.length > 0 && !budget.shouldStop()) {
            partial |= root.containsKey(PARTIAL);
            long elapsed = TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - start);
            return partial ? DiagnosticSection.truncated(name(), now, elapsed, json, "Incomplete lifecycle evidence")
                    : DiagnosticSection.ok(name(), now, elapsed, json);
        }
        if (!budget.isCancelled()) {
            return DiagnosticSection.truncated(name(), now, TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - start), minimal, "Budget exhausted");
        }
        return DiagnosticSection.of(name(), SectionStatus.SKIPPED, now, 0, "Insufficient collection budget");
    }

    private byte[] fit(final Map<String, Object> root, final DiagnosticBudget budget) {
        var optional = List.of("cacheSummary", "sourceCoverage").iterator();
        while (!budget.shouldStop()) {
            byte[] json = render(root);
            if (json.length <= budget.maxBytes()) {
                return json;
            }
            if (!optional.hasNext()) {
                break;
            }
            root.remove(optional.next());
            root.put(PARTIAL, true);
        }
        return new byte[0];
    }

    // Reserve usable evidence before a large cache scan can consume the remaining time.
    private byte[] priorityContent(final Map<String, Object> root, final DiagnosticBudget budget) {
        Map<String, Object> compact = new LinkedHashMap<>(Map.of("diagnosticsBootId", root.get("diagnosticsBootId"),
                STAGES_KEY, root.get(STAGES_KEY), PARTIAL, true));
        byte[] fallback = render(compact);
        if (fallback.length > budget.maxBytes() || budget.shouldStop()) {
            return fallback;
        }
        if (root.get(RECEIPTS) instanceof List<?> sources) {
            Map<String, Object> failure = latestFailure(sources);
            if (!failure.isEmpty()) {
                compact.put(RECEIPTS, List.of(failure));
                byte[] candidate = render(compact);
                if (candidate.length <= budget.maxBytes()) {
                    fallback = candidate;
                } else {
                    compact.remove(RECEIPTS);
                }
            }
        }
        List<?> rows = rejections(root);
        if (!budget.shouldStop() && !rows.isEmpty()) {
            compact.put(SUBSCRIBER, Map.of(REJECTIONS, List.of(rows.get(rows.size() - 1))));
            byte[] candidate = render(compact);
            if (candidate.length <= budget.maxBytes()) {
                return candidate;
            }
        }
        return fallback;
    }

    private List<?> rejections(final Map<String, Object> root) {
        if (root.get(SUBSCRIBER) instanceof Map<?, ?> subscriber && subscriber.get(REJECTIONS) instanceof List<?> rows) {
            return rows;
        }
        return List.of();
    }

    private Map<String, Object> latestFailure(final List<?> sources) {
        Failure latest = new Failure(false, -1, Map.of());
        for (Object source : sources) {
            if (!(source instanceof Map<?, ?> row)) {
                continue;
            }
            boolean live = !"STALE".equals(row.get("freshness"));
            Map<String, Object> detail = new LinkedHashMap<>();
            long id = sourceFailure(row, detail);
            if (row.get(GROUPS) instanceof List<?> groups) {
                Map<?, ?> group = failedGroup(groups);
                if (group.get(FAILURE) instanceof Map<?, ?> failure && eventId(failure, EVENT_ID) > id) {
                    detail.clear();
                    detail.put(GROUPS, List.of(Map.of("group", group.get("group"), FAILURE, failure)));
                    id = eventId(failure, EVENT_ID);
                }
            }
            if (id >= 0 && latest.precedes(live, id)) {
                copyIdentity(row, detail);
                latest = new Failure(live, id, detail);
            }
        }
        return latest.detail;
    }

    private long sourceFailure(final Map<?, ?> row, final Map<String, Object> detail) {
        long id = -1;
        if (row.get(INITIAL_SYNC) instanceof Map<?, ?> initial && "FAILED".equals(initial.get("state"))) {
            detail.put(INITIAL_SYNC, initial);
            id = eventId(initial, EVENT_ID);
        }
        if (row.containsKey(LAST_ERROR)) {
            detail.put(LAST_ERROR, row.get(LAST_ERROR));
            detail.put(ERROR_TIME, row.get(ERROR_TIME));
            id = Math.max(id, eventId(row, "lastErrorId"));
        }
        return id;
    }

    private Map<?, ?> failedGroup(final List<?> groups) {
        Map<?, ?> selected = Map.of();
        long latest = -1;
        for (Object entry : groups) {
            if (entry instanceof Map<?, ?> group && group.get(FAILURE) instanceof Map<?, ?> failure) {
                long id = eventId(failure, EVENT_ID);
                if (id >= latest) {
                    selected = group;
                    latest = id;
                }
            }
        }
        return selected;
    }

    private long eventId(final Map<?, ?> row, final String key) {
        return row.get(key) instanceof Number number ? number.longValue() : 0;
    }

    private void copyIdentity(final Map<?, ?> row, final Map<String, Object> detail) {
        for (String key : List.of("source", "sourceRef", "generation", "connection", "freshness", "freshnessReason")) {
            if (row.containsKey(key)) {
                detail.put(key, row.get(key));
            }
        }
    }

    private byte[] render(final Map<String, Object> root) {
        return redactor.redactJson(GsonUtils.getInstance().toJson(root)).getBytes(StandardCharsets.UTF_8);
    }

    private record Failure(boolean live, long eventId, Map<String, Object> detail) {

        boolean precedes(final boolean current, final long id) {
            return current == live ? id >= eventId : current;
        }
    }
}
