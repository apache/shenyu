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

import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.base.lifecycle.ResourceRetirementSource;

import java.nio.charset.StandardCharsets;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;

/** Joins remain verifiable after independent section sampling and archive trimming. */
final class ResourceRetirementCollector implements SectionCollector {

    private static final String COVERAGE = "coverage";

    private static final String MISMATCH = "CONTEXT_MISMATCH";

    private static final String UNKNOWN = "UNKNOWN";

    private static final String BOOT = "diagnosticsBootId";

    private static final String GENERATIONS = "generations";

    private final ResourceRetirementSource source;

    private final String unavailable;

    private final ConfigLifecycleEvidence evidence;

    private final DiagnosticRedactor redactor;

    private final AtomicLong sequence = new AtomicLong();

    ResourceRetirementCollector(final ResourceRetirementSource source, final ConfigLifecycleEvidence evidence,
                                final DiagnosticRedactor redactor, final boolean ambiguous) {
        this.source = Objects.nonNull(source) && source.ownedBy(evidence) ? source : null;
        this.unavailable = Objects.nonNull(source) ? MISMATCH : ambiguous ? UNKNOWN : "UNSUPPORTED";
        this.evidence = evidence;
        this.redactor = redactor;
    }

    @Override
    public String name() {
        return "resource-retirement";
    }

    long version() {
        return Objects.isNull(source) ? 0 : source.invalidationVersion();
    }

    void stripReferences(final List<Map<String, Object>> entries) {
        for (Map<String, Object> entry : entries) {
            entry.remove(BOOT);
            entry.remove("pluginInstanceRef");
            entry.remove("selectorRef");
            entry.remove("observedGenerationRef");
        }
    }

    void identify(final ShenyuPlugin plugin, final Map<String, Object> entry) {
        if (Objects.nonNull(source)) {
            addReference(entry, "pluginInstanceRef", source.pluginRef(plugin));
        }
    }

    void identify(final SelectorData data, final Map<String, Object> entry) {
        if (Objects.nonNull(source) && Objects.equals(entry.get("pluginName"), data.getPluginName())) {
            ResourceRetirementSource.SelectorLink link = source.selectorLink(data);
            if (Objects.nonNull(link)) {
                addReference(entry, "selectorRef", link.selectorRef());
                entry.put("observedGenerationRef", link.generationRef());
            }
        }
    }

    private void addReference(final Map<String, Object> entry, final String key, final String ref) {
        if (Objects.nonNull(ref)) {
            entry.put(BOOT, evidence.bootId());
            entry.put(key, ref);
        }
    }

    @Override
    public DiagnosticSection collect(final DiagnosticBudget budget) {
        long start = System.nanoTime();
        long now = System.currentTimeMillis();
        if (!budget.shouldStop() && budget.maxBytes() > 0) {
            Map<String, Object> root = new LinkedHashMap<>();
            root.put(BOOT, evidence.bootId());
            root.put("sampleSequence", sequence.incrementAndGet());
            root.put("observedAtEpochMs", now);
            root.put("atomicSnapshot", false);
            final long stamp = version();
            if (Objects.nonNull(source)) {
                root.putAll(source.snapshot(budget::shouldStop));
            } else {
                root.put(COVERAGE, unavailable);
            }
            byte[] content = fit(root, budget);
            if (stamp != version()) {
                root.keySet().retainAll(List.of(BOOT, "sampleSequence", "observedAtEpochMs", "atomicSnapshot"));
                root.put(GENERATIONS, List.of());
                root.put(COVERAGE, source.ownedBy(evidence) ? MISMATCH : UNKNOWN);
                content = render(root);
            }
            if (!budget.shouldStop() && content.length <= budget.maxBytes()) {
                long elapsed = TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - start);
                return root.containsKey("partial") ? DiagnosticSection.truncated(name(), now, elapsed, content, "Resource rows omitted")
                        : DiagnosticSection.ok(name(), now, elapsed, content);
            }
        }
        return DiagnosticSection.of(name(), SectionStatus.SKIPPED, now, 0, "Insufficient collection budget");
    }

    private byte[] fit(final Map<String, Object> root, final DiagnosticBudget budget) {
        byte[] bytes = render(root);
        if (bytes.length <= budget.maxBytes() || !(root.get(GENERATIONS) instanceof List<?> rows)) {
            return bytes;
        }
        // Find the longest prefix that fits. A large low-priority row must not displace the first row.
        root.put("partial", true);
        int low = 0;
        int high = rows.size() - 1;
        while (low <= high && !budget.shouldStop()) {
            int count = (low + high) / 2;
            root.put(GENERATIONS, rows.subList(0, count));
            byte[] candidate = render(root);
            if (candidate.length <= budget.maxBytes()) {
                bytes = candidate;
                low = count + 1;
            } else {
                high = count - 1;
            }
        }
        return bytes;
    }

    private byte[] render(final Map<String, Object> root) {
        return redactor.redactJson(GsonUtils.getInstance().toJson(root)).getBytes(StandardCharsets.UTF_8);
    }
}
