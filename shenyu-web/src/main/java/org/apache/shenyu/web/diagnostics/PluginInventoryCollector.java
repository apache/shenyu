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

import org.apache.shenyu.common.plugin.capability.PluginCapabilityDescriptor;
import org.apache.shenyu.common.plugin.capability.PluginCapabilityRegistry;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.web.handler.ShenyuWebHandler;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.concurrent.TimeUnit;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

/**
 * Collects the installed plugin catalog, enabled legacy ordering, and active execution path state.
 *
 * <p>Installed plugin implementations are reported separately from the enabled legacy chain and
 * any active compiled graph plan so diagnostics never conflate installed plugins, inactive legacy
 * ordering, rejected candidate revisions, and the path actually serving traffic. Optional
 * capability declarations and implementation versions are reported alongside the observed
 * identity without loading or invoking plugin code. Configuration payloads remain summarized
 * separately as redacted digests by {@link EffectiveConfigDigestCollector}.</p>
 */
public final class PluginInventoryCollector implements SectionCollector {

    private static final String NAME = "plugins";

    private static final String GRAPH_ID_KEY = "graphId";

    private static final String REVISION_KEY = "revision";

    private static final String SNAPSHOT_CONSISTENCY = "point-in-time-unlocked";

    private static final String UNKNOWN = "UNKNOWN";

    private static final String DECLARED = "DECLARED";

    private static final String UNSPECIFIED = "UNSPECIFIED";

    private static final String UNRESOLVED = "UNRESOLVED";

    private static final String REQUEST_SELECTION_UNKNOWN = "UNKNOWN";

    private static final String SCOPE = "observed LEGACY chain; not a complete installation catalog";

    private static final int MAX_GRAPH_PLUGINS = 128;

    private static final int MAX_IDENTIFIER_LENGTH = 128;

    private static final int MAX_REASON_LENGTH = 256;

    private static final int MAX_INVENTORY_RECORDS = 64;

    private static final int MAX_PLUGIN_NAME_LENGTH = 64;

    private static final int MAX_CLASS_NAME_LENGTH = 256;

    private static final int MAX_VERSION_LENGTH = 64;

    private static final Pattern CONTROL_CHARS = Pattern.compile("[\\p{Cntrl}]");

    private final ShenyuWebHandler webHandler;

    private final ResourceRetirementCollector retirement;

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
        this(webHandler, redactor, executionPathProvider, null);
    }

    PluginInventoryCollector(final ShenyuWebHandler webHandler, final DiagnosticRedactor redactor,
                             final ExecutionPathDiagnosticsProvider executionPathProvider, final ResourceRetirementCollector retirement) {
        this.retirement = retirement;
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
        final long version = Objects.isNull(retirement) ? 0 : retirement.version();
        boolean linked = Objects.nonNull(retirement);
        List<ShenyuPlugin> enabledLegacy = safeList(webHandler.getPlugins());
        List<ShenyuPlugin> installed = resolveInstalled(enabledLegacy);
        Set<String> enabledNames = enabledLegacy.stream()
                .filter(Objects::nonNull)
                .map(this::resolveName)
                .collect(Collectors.toSet());
        List<Map<String, Object>> legacyInventory = new ArrayList<>();
        List<Map<String, Object>> installedInventory = new ArrayList<>();
        int[] usedBytes = {0};
        boolean complete = collectLegacy(enabledLegacy, legacyInventory, budget, usedBytes);
        if (complete) {
            complete = collectInstalled(installed, enabledNames, installedInventory, budget, usedBytes);
        }
        ExecutionPathSnapshot executionPath = resolveExecutionPath();
        while (true) {
            Map<String, Object> root = buildPayload(enabledLegacy, legacyInventory, installed, installedInventory, executionPath);
            String redactedJson = redactor.redactJson(GsonUtils.getInstance().toJson(root));
            byte[] payload = redactedJson.getBytes(StandardCharsets.UTF_8);
            if (stripInvalidReferences(linked, version, legacyInventory, installedInventory)) {
                linked = false;
                continue;
            }
            if (payload.length <= budget.maxBytes()) {
                if (!complete) {
                    return DiagnosticSection.truncated(NAME, observedAt, elapsedMs(startNanos), payload,
                            "inventory record, time or byte budget exhausted");
                }
                return DiagnosticSection.ok(NAME, observedAt, elapsedMs(startNanos), redactedJson);
            }
            complete = false;
            if (!installedInventory.isEmpty()) {
                installedInventory.remove(installedInventory.size() - 1);
            } else if (!legacyInventory.isEmpty()) {
                legacyInventory.remove(legacyInventory.size() - 1);
            } else {
                return DiagnosticSection.of(NAME, SectionStatus.TRUNCATED, observedAt, elapsedMs(startNanos),
                        "inventory byte budget too small");
            }
        }
    }

    private boolean stripInvalidReferences(final boolean linked, final long version,
                                           final List<Map<String, Object>> legacyInventory,
                                           final List<Map<String, Object>> installedInventory) {
        if (!linked || version == retirement.version()) {
            return false;
        }
        retirement.stripReferences(legacyInventory);
        retirement.stripReferences(installedInventory);
        return true;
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
                                  final DiagnosticBudget budget,
                                  final int[] usedBytes) {
        for (ShenyuPlugin plugin : enabledLegacy) {
            if (budget.shouldStop() || target.size() >= MAX_INVENTORY_RECORDS) {
                return false;
            }
            if (Objects.nonNull(plugin)) {
                Map<String, Object> entry = describe(plugin);
                int entryBytes = encode(entry).length + 1;
                if (usedBytes[0] + entryBytes > budget.maxBytes()) {
                    return false;
                }
                target.add(entry);
                usedBytes[0] += entryBytes;
            }
        }
        return true;
    }

    private boolean collectInstalled(final List<ShenyuPlugin> installed,
                                     final Set<String> enabledNames,
                                     final List<Map<String, Object>> target,
                                     final DiagnosticBudget budget,
                                     final int[] usedBytes) {
        for (ShenyuPlugin plugin : installed) {
            if (budget.shouldStop() || target.size() >= MAX_INVENTORY_RECORDS) {
                return false;
            }
            if (Objects.nonNull(plugin)) {
                Map<String, Object> entry = describe(plugin);
                entry.put("enabledInLegacy", enabledNames.contains(resolveName(plugin)));
                int entryBytes = encode(entry).length + 1;
                if (usedBytes[0] + entryBytes > budget.maxBytes()) {
                    return false;
                }
                target.add(entry);
                usedBytes[0] += entryBytes;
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
        root.put("scope", SCOPE);
        root.put("requestSelection", REQUEST_SELECTION_UNKNOWN);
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
        String scrubbed = CONTROL_CHARS.matcher(redactor.redactText(value)).replaceAll("_");
        if (scrubbed.length() <= maxLength) {
            return scrubbed;
        }
        return scrubbed.substring(0, maxLength);
    }

    private Map<String, Object> describe(final ShenyuPlugin plugin) {
        Map<String, Object> entry = new LinkedHashMap<>();
        if (Objects.nonNull(retirement)) {
            retirement.identify(plugin, entry);
        }
        String named = resolveName(plugin);
        String implementation = plugin.getClass().getName();
        entry.put("name", sanitizeBounded(named, MAX_PLUGIN_NAME_LENGTH));
        entry.put("class", sanitizeBounded(implementation, MAX_CLASS_NAME_LENGTH));
        entry.put("order", plugin.getOrder());
        entry.put("implementationVersion", implementationVersion(plugin));
        Optional<PluginCapabilityDescriptor> declaration = PluginCapabilityRegistry.shared().find(named, implementation);
        entry.put("declarationStatus", declaration.isPresent() ? DECLARED : UNKNOWN);
        declaration.ifPresent(value -> {
            entry.put("declaration", value);
            entry.put("configurationReferenceStatus", Objects.isNull(value.configurationReference()) ? UNSPECIFIED : UNRESOLVED);
        });
        return entry;
    }

    private String implementationVersion(final ShenyuPlugin plugin) {
        return Optional.ofNullable(plugin.getClass().getPackage())
                .map(Package::getImplementationVersion)
                .filter(value -> !value.isBlank())
                .map(value -> sanitizeBounded(value, MAX_VERSION_LENGTH))
                .orElse(UNKNOWN);
    }

    private String resolveName(final ShenyuPlugin plugin) {
        String named = plugin.named();
        return Objects.isNull(named) || named.isEmpty() ? plugin.getClass().getSimpleName() : named;
    }

    private byte[] encode(final Object value) {
        return GsonUtils.getInstance().toJson(value).getBytes(StandardCharsets.UTF_8);
    }

    private long elapsedMs(final long startNanos) {
        return TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - startNanos);
    }
}
