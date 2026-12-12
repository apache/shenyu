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
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.web.handler.ShenyuWebHandler;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.TimeUnit;
import java.util.stream.Collectors;

/**
 * Collects the installed plugin catalog, enabled legacy ordering, and active execution path state.
 *
 * <p>Installed plugin implementations are reported separately from the enabled legacy chain and
 * any active compiled graph plan so diagnostics never conflate installed plugins, inactive legacy
 * ordering, rejected candidate revisions, and the path actually serving traffic. Configuration
 * payloads remain summarized separately as redacted digests by
 * {@link EffectiveConfigDigestCollector}.</p>
 */
public final class PluginInventoryCollector implements SectionCollector {

    private static final String NAME = "plugins";

    private static final String GRAPH_ID_KEY = "graphId";

    private static final String REVISION_KEY = "revision";

    private static final String SNAPSHOT_CONSISTENCY = "point-in-time-unlocked";

    private static final int MAX_GRAPH_PLUGINS = 128;

    private static final int MAX_IDENTIFIER_LENGTH = 128;

    private static final int MAX_REASON_LENGTH = 256;

    private final ShenyuWebHandler webHandler;

    private final DiagnosticRedactor redactor;

    private final ExecutionPathDiagnosticsProvider executionPathProvider;

    /**
     * Instantiates a new plugin inventory collector for legacy-only diagnostics.
     *
     * @param webHandler the gateway web handler exposing the live plugin chain
     */
    public PluginInventoryCollector(final ShenyuWebHandler webHandler) {
        this(webHandler, new DiagnosticRedactor(), null);
    }

    /**
     * Instantiates a new plugin inventory collector with explicit redaction and optional execution
     * path diagnostics.
     *
     * @param webHandler            the gateway web handler exposing installed and enabled plugins
     * @param redactor              the shared diagnostic redaction policy
     * @param executionPathProvider optional execution path provider; defaults to legacy-only when {@code null}
     */
    public PluginInventoryCollector(final ShenyuWebHandler webHandler,
                                    final DiagnosticRedactor redactor,
                                    final ExecutionPathDiagnosticsProvider executionPathProvider) {
        this.webHandler = Objects.requireNonNull(webHandler, "webHandler must not be null");
        this.redactor = Objects.isNull(redactor) ? new DiagnosticRedactor() : redactor;
        this.executionPathProvider = executionPathProvider;
    }

    @Override
    public String name() {
        return NAME;
    }

    @Override
    public DiagnosticSection collect(final DiagnosticBudget budget) {
        final long observedAt = System.currentTimeMillis();
        final long startNanos = System.nanoTime();
        if (budget.shouldStop()) {
            return DiagnosticSection.of(NAME, SectionStatus.SKIPPED, observedAt, 0L, "budget exhausted before start");
        }
        List<ShenyuPlugin> enabledLegacy = safeList(webHandler.getPlugins());
        List<ShenyuPlugin> installed = resolveInstalled(enabledLegacy);
        Set<String> enabledNames = enabledLegacy.stream()
                .filter(Objects::nonNull)
                .map(this::resolveName)
                .collect(Collectors.toSet());
        List<Map<String, Object>> legacyInventory = new ArrayList<>(enabledLegacy.size());
        boolean complete = collectLegacy(enabledLegacy, legacyInventory, budget);
        List<Map<String, Object>> installedInventory = new ArrayList<>(installed.size());
        if (complete) {
            complete = collectInstalled(installed, enabledNames, installedInventory, budget);
        }
        ExecutionPathSnapshot executionPath = resolveExecutionPath();
        Map<String, Object> root = buildPayload(enabledLegacy, legacyInventory, installed, installedInventory, executionPath);
        String redactedJson = redactor.redactJson(GsonUtils.getInstance().toJson(root));
        byte[] payload = redactedJson.getBytes(StandardCharsets.UTF_8);
        if (!complete) {
            return DiagnosticSection.truncated(NAME, observedAt, elapsedMs(startNanos), payload,
                    "budget exhausted during inventory");
        }
        return DiagnosticSection.ok(NAME, observedAt, elapsedMs(startNanos), redactedJson);
    }

    private List<ShenyuPlugin> resolveInstalled(final List<ShenyuPlugin> enabledLegacy) {
        List<ShenyuPlugin> installed = webHandler.getInstalledPlugins();
        return Objects.isNull(installed) ? enabledLegacy : installed;
    }

    private List<ShenyuPlugin> safeList(final List<ShenyuPlugin> plugins) {
        return Objects.isNull(plugins) ? List.of() : plugins;
    }

    private boolean collectLegacy(final List<ShenyuPlugin> enabledLegacy,
                                  final List<Map<String, Object>> target,
                                  final DiagnosticBudget budget) {
        for (ShenyuPlugin plugin : enabledLegacy) {
            if (budget.shouldStop()) {
                return false;
            }
            if (Objects.nonNull(plugin)) {
                target.add(describe(plugin));
            }
        }
        return true;
    }

    private boolean collectInstalled(final List<ShenyuPlugin> installed,
                                     final Set<String> enabledNames,
                                     final List<Map<String, Object>> target,
                                     final DiagnosticBudget budget) {
        for (ShenyuPlugin plugin : installed) {
            if (budget.shouldStop()) {
                return false;
            }
            if (Objects.nonNull(plugin)) {
                Map<String, Object> entry = describe(plugin);
                entry.put("enabledInLegacy", enabledNames.contains(resolveName(plugin)));
                target.add(entry);
            }
        }
        return true;
    }

    private Map<String, Object> buildPayload(final List<ShenyuPlugin> enabledLegacy,
                                             final List<Map<String, Object>> legacyInventory,
                                             final List<ShenyuPlugin> installed,
                                             final List<Map<String, Object>> installedInventory,
                                             final ExecutionPathSnapshot executionPath) {
        Map<String, Object> root = new LinkedHashMap<>();
        root.put("count", enabledLegacy.size());
        root.put("collected", legacyInventory.size());
        root.put("plugins", legacyInventory);
        root.put("installedCount", installed.size());
        root.put("installedCollected", installedInventory.size());
        root.put("installedPlugins", installedInventory);
        root.put("legacyPathActive", executionPath.getActiveMode() == ExecutionPathSnapshot.Mode.LEGACY);
        root.put("executionPath", describeExecutionPath(executionPath));
        root.put("snapshotConsistency", SNAPSHOT_CONSISTENCY);
        return root;
    }

    private ExecutionPathSnapshot resolveExecutionPath() {
        if (Objects.isNull(executionPathProvider)) {
            return ExecutionPathSnapshot.legacyOnly();
        }
        ExecutionPathSnapshot snapshot = executionPathProvider.currentExecutionPath();
        return Objects.isNull(snapshot) ? ExecutionPathSnapshot.legacyOnly() : snapshot;
    }

    private Map<String, Object> describeExecutionPath(final ExecutionPathSnapshot snapshot) {
        Map<String, Object> path = new LinkedHashMap<>();
        path.put("configuredMode", snapshot.getConfiguredMode().name());
        path.put("activeMode", snapshot.getActiveMode().name());
        path.put("readiness", snapshot.getReadiness().name());
        if (Objects.nonNull(snapshot.getActiveGraph())) {
            path.put("activeGraph", describeActiveGraph(snapshot.getActiveGraph()));
        }
        if (Objects.nonNull(snapshot.getRejectedCandidate())) {
            path.put("rejectedCandidate", describeRejectedCandidate(snapshot.getRejectedCandidate()));
        }
        return path;
    }

    private Map<String, Object> describeActiveGraph(final ExecutionPathSnapshot.GraphSummary graph) {
        Map<String, Object> summary = new LinkedHashMap<>();
        summary.put(GRAPH_ID_KEY, sanitizeBounded(graph.getGraphId(), MAX_IDENTIFIER_LENGTH));
        summary.put(REVISION_KEY, graph.getRevision());
        summary.put("contentHash", sanitizeBounded(graph.getContentHash(), MAX_IDENTIFIER_LENGTH));
        List<String> activePlugins = graph.getActivePlugins();
        int limit = Math.min(activePlugins.size(), MAX_GRAPH_PLUGINS);
        List<String> sanitizedPlugins = new ArrayList<>(limit);
        for (int i = 0; i < limit; i++) {
            sanitizedPlugins.add(sanitizeBounded(activePlugins.get(i), MAX_IDENTIFIER_LENGTH));
        }
        summary.put("activePluginCount", activePlugins.size());
        summary.put("activePlugins", sanitizedPlugins);
        if (activePlugins.size() > limit) {
            summary.put("activePluginsTruncated", true);
        }
        return summary;
    }

    private Map<String, Object> describeRejectedCandidate(final ExecutionPathSnapshot.RejectedCandidate candidate) {
        Map<String, Object> rejected = new LinkedHashMap<>();
        rejected.put(GRAPH_ID_KEY, sanitizeBounded(candidate.getGraphId(), MAX_IDENTIFIER_LENGTH));
        rejected.put(REVISION_KEY, candidate.getRevision());
        rejected.put("reason", sanitizeBounded(candidate.getReason(), MAX_REASON_LENGTH));
        return rejected;
    }

    private String sanitizeBounded(final String value, final int maxLength) {
        if (Objects.isNull(value) || value.isEmpty()) {
            return "";
        }
        String scrubbed = redactor.redactText(value);
        if (scrubbed.length() <= maxLength) {
            return scrubbed;
        }
        return scrubbed.substring(0, maxLength);
    }

    private Map<String, Object> describe(final ShenyuPlugin plugin) {
        Map<String, Object> entry = new LinkedHashMap<>();
        entry.put("name", resolveName(plugin));
        entry.put("class", plugin.getClass().getName());
        entry.put("order", plugin.getOrder());
        return entry;
    }

    private String resolveName(final ShenyuPlugin plugin) {
        String named = plugin.named();
        return Objects.isNull(named) || named.isEmpty() ? plugin.getClass().getSimpleName() : named;
    }

    private long elapsedMs(final long startNanos) {
        return TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - startNanos);
    }
}
