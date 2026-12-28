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

import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.lifecycle.ResourceRetirementSource;
import org.apache.shenyu.web.handler.ShenyuWebHandler;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.nio.charset.StandardCharsets;
import java.util.Collections;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/** Section budgets and restart boundaries. */
class ResourceRetirementCollectorTest {

    private final ResourceRetirementSource source = mock(ResourceRetirementSource.class);

    private final ConfigLifecycleEvidence evidence = new ConfigLifecycleEvidence();

    private ResourceRetirementCollector collector;

    @BeforeEach
    void setUp() {
        when(source.ownedBy(evidence)).thenReturn(true);
        collector = new ResourceRetirementCollector(source, evidence, new DiagnosticRedactor(), false);
        clearInvocations(source);
    }

    @Test
    void rejectsForeignIdentityAndAmbiguousSources() {
        ResourceRetirementCollector foreign = new ResourceRetirementCollector(source, new ConfigLifecycleEvidence(), new DiagnosticRedactor(), false);
        assertEquals("CONTEXT_MISMATCH", coverage(foreign));
        ResourceRetirementCollector ambiguous = new ResourceRetirementCollector(null, evidence, new DiagnosticRedactor(), true);
        assertEquals("UNKNOWN", coverage(ambiguous));
    }

    private String coverage(final ResourceRetirementCollector target) {
        DiagnosticSection section = target.collect(new DiagnosticBudget(2000, 1024));
        return JsonParser.parseString(new String(section.getContent(), StandardCharsets.UTF_8)).getAsJsonObject().get("coverage").getAsString();
    }

    @Test
    void revocationBeforeRenderingCompletesDiscardsDetails() {
        when(source.invalidationVersion()).thenReturn(0L, 1L);
        when(source.snapshot(any())).thenReturn(Map.of("generations", Collections.singletonList(Map.of("state", "ACTIVE"))));
        DiagnosticSection section = collector.collect(new DiagnosticBudget(2000, 1024));
        JsonObject result = JsonParser.parseString(new String(section.getContent(), StandardCharsets.UTF_8)).getAsJsonObject();
        assertEquals("CONTEXT_MISMATCH", result.get("coverage").getAsString());
        assertEquals(0, result.getAsJsonArray("generations").size());
    }

    @Test
    void keepsTheHighestPriorityRowEvenWhenTheFollowingRowIsLarger() {
        when(source.snapshot(any())).thenReturn(Map.of("coverage", "AVAILABLE", "generations", List.of(
                Map.of("forceExhausted", true, "state", "RETIRING"),
                Map.of("generationRef", "x".repeat(512), "state", "RETIRING"))));
        DiagnosticSection section = collector.collect(new DiagnosticBudget(2000, 300));
        assertEquals(SectionStatus.TRUNCATED, section.getStatus());
        JsonObject result = JsonParser.parseString(new String(section.getContent(), StandardCharsets.UTF_8)).getAsJsonObject();
        assertEquals(1, result.getAsJsonArray("generations").size());
        assertTrue(result.getAsJsonArray("generations").get(0).getAsJsonObject().get("forceExhausted").getAsBoolean());
    }

    @Test
    void invalidatedSelectorLinkLeavesOrdinaryDigestIntact() {
        SelectorData selector = SelectorData.builder().id("test-revocation").pluginName("grpc").sort(1).handle("field").build();
        BaseDataCache cache = BaseDataCache.getInstance();
        try {
            cache.cacheSelectData(selector);
            when(source.selectorLink(selector)).thenReturn(new ResourceRetirementSource.SelectorLink("old-ref", "old-generation"));
            when(source.invalidationVersion()).thenReturn(0L, 1L);
            EffectiveConfigDigestCollector digest = new EffectiveConfigDigestCollector(new DiagnosticRedactor(), collector);
            String json = new String(digest.collect(new DiagnosticBudget(2000, 4096)).getContent(), StandardCharsets.UTF_8);
            assertTrue(json.contains(new DiagnosticRedactor().digest("field")));
            assertFalse(json.contains("old-ref"));
            assertFalse(json.contains("old-generation"));
        } finally {
            cache.removeSelectData(selector);
        }
    }

    @Test
    void invalidatedPluginLinkLeavesInventoryIntact() {
        ShenyuPlugin plugin = mock(ShenyuPlugin.class);
        when(plugin.named()).thenReturn("grpc");
        when(source.pluginRef(plugin)).thenReturn("old-instance");
        when(source.invalidationVersion()).thenReturn(0L, 1L);
        ShenyuWebHandler handler = new ShenyuWebHandler(List.of(plugin), null, new ShenyuConfig());
        PluginInventoryCollector inventory = new PluginInventoryCollector(handler, new DiagnosticRedactor(), null, collector);
        String json = new String(inventory.collect(new DiagnosticBudget(2000, 4096)).getContent(), StandardCharsets.UTF_8);
        assertTrue(json.contains("grpc"));
        assertFalse(json.contains("old-instance"));
    }

    @Test
    void retainsWholeRowsWithinTheSectionLimit() {
        when(source.snapshot(any())).thenReturn(Map.of("coverage", "AVAILABLE", "generations",
                Collections.nCopies(128, Map.of("state", "RETIRING", "generationRef", "匿名引用"))));
        DiagnosticSection section = collector.collect(new DiagnosticBudget(2000, 700));
        assertEquals(SectionStatus.TRUNCATED, section.getStatus());
        assertTrue(section.getSizeBytes() <= 700);
        JsonObject root = JsonParser.parseString(new String(section.getContent(), StandardCharsets.UTF_8)).getAsJsonObject();
        assertTrue(root.get("partial").getAsBoolean());
        assertTrue(root.getAsJsonArray("generations").size() > 0);
        assertEquals(evidence.bootId(), root.get("diagnosticsBootId").getAsString());
        assertEquals(SectionStatus.SKIPPED, collector.collect(new DiagnosticBudget(2000, 1)).getStatus());
    }

    @Test
    void cancelledCollectionDoesNotEnterTheProvider() {
        DiagnosticBudget budget = new DiagnosticBudget(2000, 1024);
        budget.cancel();
        assertEquals(SectionStatus.SKIPPED, collector.collect(budget).getStatus());
        verifyNoInteractions(source);
    }

    @Test
    void sameSelectorIsIsolatedAcrossNamespacesAndRestarts() {
        String ref = evidence.selectorRef("one", "grpc", "id");
        assertNotEquals(ref, evidence.selectorRef("two", "grpc", "id"));
        assertNotEquals(ref, new ConfigLifecycleEvidence().selectorRef("one", "grpc", "id"));
        assertEquals(ref, evidence.selectorRef("one", "grpc", "id"));
    }
}
