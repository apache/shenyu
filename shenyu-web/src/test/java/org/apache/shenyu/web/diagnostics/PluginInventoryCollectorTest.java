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

import com.google.gson.JsonArray;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.PluginHandlerEventEnum;
import org.apache.shenyu.common.plugin.capability.PluginCapabilityDescriptor;
import org.apache.shenyu.common.plugin.capability.PluginCapabilityRegistry;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.base.cache.PluginHandlerEvent;
import org.apache.shenyu.web.handler.ShenyuWebHandler;
import org.apache.shenyu.web.loader.ShenyuLoaderService;
import org.junit.jupiter.api.Test;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.zip.ZipEntry;
import java.util.zip.ZipInputStream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link PluginInventoryCollector}.
 */
public final class PluginInventoryCollectorTest {

    private static final long DEFAULT_TIMEOUT_MS = 5_000L;

    private static final int DEFAULT_MAX_BYTES = 1024 * 1024;

    private static final int SMALL_MAX_BYTES = 64;

    private static final int EXCESSIVE_GRAPH_PLUGINS = 200;

    @Test
    public void reportsLegacyOnlyDeploymentAndDistinguishesInstalledFromEnabled() {
        ShenyuPlugin enabled = plugin("global", 1);
        ShenyuPlugin disabled = plugin("jwt", 20);
        ShenyuWebHandler webHandler = new ShenyuWebHandler(List.of(enabled, disabled),
                mock(ShenyuLoaderService.class), new ShenyuConfig());
        PluginData disabledData = PluginData.builder().name("jwt").enabled(false).sort(20).build();
        webHandler.onApplicationEvent(new PluginHandlerEvent(PluginHandlerEventEnum.DISABLED, disabledData));

        PluginInventoryCollector collector = new PluginInventoryCollector(webHandler);
        DiagnosticSection section = collector.collect(new DiagnosticBudget(DEFAULT_TIMEOUT_MS, DEFAULT_MAX_BYTES));

        assertEquals(SectionStatus.OK, section.getStatus());
        JsonObject root = parse(section);
        assertEquals(1, root.get("count").getAsInt());
        assertEquals(1, root.get("collected").getAsInt());
        assertEquals(2, root.get("installedCount").getAsInt());
        assertEquals(2, root.get("installedCollected").getAsInt());
        assertTrue(root.get("legacyPathActive").getAsBoolean());
        assertEquals("point-in-time-unlocked", root.get("snapshotConsistency").getAsString());

        JsonArray legacyPlugins = root.getAsJsonArray("plugins");
        assertEquals(1, legacyPlugins.size());
        assertEquals("global", legacyPlugins.get(0).getAsJsonObject().get("name").getAsString());

        JsonArray installedPlugins = root.getAsJsonArray("installedPlugins");
        assertEquals(2, installedPlugins.size());
        assertTrue(installedPlugins.get(0).getAsJsonObject().get("enabledInLegacy").getAsBoolean());
        assertFalse(installedPlugins.get(1).getAsJsonObject().get("enabledInLegacy").getAsBoolean());

        JsonObject executionPath = root.getAsJsonObject("executionPath");
        assertEquals("LEGACY", executionPath.get("configuredMode").getAsString());
        assertEquals("LEGACY", executionPath.get("activeMode").getAsString());
        assertEquals("READY", executionPath.get("readiness").getAsString());
        assertFalse(executionPath.has("activeGraph"));
        assertFalse(executionPath.has("rejectedCandidate"));
    }

    @Test
    public void reportsReadyGraphDeploymentWithoutConflatingInactiveLegacyOrder() {
        ShenyuPlugin global = plugin("global", 1);
        ShenyuPlugin divide = plugin("divide", 50);
        ShenyuPlugin unusedLegacy = plugin("rewrite", 60);
        ShenyuWebHandler webHandler = new ShenyuWebHandler(List.of(global, divide, unusedLegacy),
                mock(ShenyuLoaderService.class), new ShenyuConfig());

        ExecutionPathSnapshot.GraphSummary active = new ExecutionPathSnapshot.GraphSummary(
                "g-main", 4L, "sha256:abc123", List.of("global", "divide"));
        PluginInventoryCollector collector = new PluginInventoryCollector(
                webHandler, new DiagnosticRedactor(), () -> ExecutionPathSnapshot.graphReady(active, null));

        DiagnosticSection section = collector.collect(new DiagnosticBudget(DEFAULT_TIMEOUT_MS, DEFAULT_MAX_BYTES));
        assertEquals(SectionStatus.OK, section.getStatus());
        JsonObject root = parse(section);
        assertFalse(root.get("legacyPathActive").getAsBoolean());
        assertEquals(3, root.get("installedCount").getAsInt());
        assertEquals(3, root.get("count").getAsInt());

        JsonObject executionPath = root.getAsJsonObject("executionPath");
        assertEquals("GRAPH", executionPath.get("configuredMode").getAsString());
        assertEquals("GRAPH", executionPath.get("activeMode").getAsString());
        assertEquals("READY", executionPath.get("readiness").getAsString());
        JsonObject activeGraph = executionPath.getAsJsonObject("activeGraph");
        assertNotNull(activeGraph);
        assertEquals("g-main", activeGraph.get("graphId").getAsString());
        assertEquals(4L, activeGraph.get("revision").getAsLong());
        assertEquals("sha256:abc123", activeGraph.get("contentHash").getAsString());
        assertEquals(2, activeGraph.get("activePluginCount").getAsInt());
        assertEquals(2, activeGraph.getAsJsonArray("activePlugins").size());
        assertFalse(executionPath.has("rejectedCandidate"));
    }

    @Test
    public void reportsRejectedCandidateSeparatelyFromActiveGraphPlan() {
        ShenyuWebHandler webHandler = new ShenyuWebHandler(List.of(plugin("global", 1)),
                mock(ShenyuLoaderService.class), new ShenyuConfig());
        ExecutionPathSnapshot.GraphSummary active = new ExecutionPathSnapshot.GraphSummary(
                "g-orders", 7L, "hash-v7", List.of("global"));
        ExecutionPathSnapshot.RejectedCandidate rejected = new ExecutionPathSnapshot.RejectedCandidate(
                "g-orders", 8L, "cycle detected at node n-loop");
        PluginInventoryCollector collector = new PluginInventoryCollector(
                webHandler, new DiagnosticRedactor(), () -> ExecutionPathSnapshot.graphReady(active, rejected));

        DiagnosticSection section = collector.collect(new DiagnosticBudget(DEFAULT_TIMEOUT_MS, DEFAULT_MAX_BYTES));
        JsonObject executionPath = parse(section).getAsJsonObject("executionPath");
        assertEquals("GRAPH", executionPath.get("activeMode").getAsString());
        assertEquals("READY", executionPath.get("readiness").getAsString());
        assertEquals(7L, executionPath.getAsJsonObject("activeGraph").get("revision").getAsLong());
        JsonObject rejectedJson = executionPath.getAsJsonObject("rejectedCandidate");
        assertEquals("g-orders", rejectedJson.get("graphId").getAsString());
        assertEquals(8L, rejectedJson.get("revision").getAsLong());
        assertEquals("cycle detected at node n-loop", rejectedJson.get("reason").getAsString());
    }

    @Test
    public void reportsGraphNotReadyWithoutClaimingLegacyFallback() {
        ShenyuWebHandler webHandler = new ShenyuWebHandler(List.of(plugin("global", 1)),
                mock(ShenyuLoaderService.class), new ShenyuConfig());
        ExecutionPathSnapshot.RejectedCandidate rejected = new ExecutionPathSnapshot.RejectedCandidate(
                "g-missing-dep", 1L, "required plugin sign is disabled");
        PluginInventoryCollector collector = new PluginInventoryCollector(
                webHandler, new DiagnosticRedactor(), () -> ExecutionPathSnapshot.graphNotReady(rejected));

        DiagnosticSection section = collector.collect(new DiagnosticBudget(DEFAULT_TIMEOUT_MS, DEFAULT_MAX_BYTES));
        JsonObject root = parse(section);
        assertFalse(root.get("legacyPathActive").getAsBoolean());
        JsonObject executionPath = root.getAsJsonObject("executionPath");
        assertEquals("GRAPH", executionPath.get("configuredMode").getAsString());
        assertEquals("NONE", executionPath.get("activeMode").getAsString());
        assertEquals("NOT_READY", executionPath.get("readiness").getAsString());
        assertFalse(executionPath.has("activeGraph"));
        assertEquals("g-missing-dep", executionPath.getAsJsonObject("rejectedCandidate").get("graphId").getAsString());
    }

    @Test
    public void redactsSecretsAndBoundsGraphIdentifiersAndPluginLists() {
        ShenyuWebHandler webHandler = new ShenyuWebHandler(List.of(plugin("global", 1)),
                mock(ShenyuLoaderService.class), new ShenyuConfig());
        List<String> tooManyPlugins = new ArrayList<>();
        for (int i = 0; i < EXCESSIVE_GRAPH_PLUGINS; i++) {
            tooManyPlugins.add("plugin-" + i);
        }
        String jwt = "eyJhbGciOiJIUzI1NiJ9.eyJzdWIiOiJhZG1pbiJ9.signatureSecret123";
        ExecutionPathSnapshot.GraphSummary active = new ExecutionPathSnapshot.GraphSummary(
                "graph-Bearer topSecretToken999", 2L, "api_key=superSecretHash", tooManyPlugins);
        ExecutionPathSnapshot.RejectedCandidate rejected = new ExecutionPathSnapshot.RejectedCandidate(
                "cand-password=rawPasswordValue", 3L,
                "invalid condition header authorization: Bearer hiddenToken456 token=" + jwt + " " + "x".repeat(400));

        PluginInventoryCollector collector = new PluginInventoryCollector(
                webHandler, new DiagnosticRedactor(), () -> ExecutionPathSnapshot.graphReady(active, rejected));
        DiagnosticSection section = collector.collect(new DiagnosticBudget(DEFAULT_TIMEOUT_MS, DEFAULT_MAX_BYTES));
        String content = new String(section.getContent(), StandardCharsets.UTF_8);

        assertFalse(content.contains("topSecretToken999"));
        assertFalse(content.contains("superSecretHash"));
        assertFalse(content.contains("rawPasswordValue"));
        assertFalse(content.contains("hiddenToken456"));
        assertFalse(content.contains("signatureSecret123"));
        assertTrue(content.contains(DiagnosticRedactor.REDACTED));

        JsonObject executionPath = parse(section).getAsJsonObject("executionPath");
        JsonObject activeGraph = executionPath.getAsJsonObject("activeGraph");
        assertEquals(EXCESSIVE_GRAPH_PLUGINS, activeGraph.get("activePluginCount").getAsInt());
        assertEquals(128, activeGraph.getAsJsonArray("activePlugins").size());
        assertTrue(activeGraph.get("activePluginsTruncated").getAsBoolean());
        assertTrue(executionPath.getAsJsonObject("rejectedCandidate").get("reason").getAsString().length() <= 256);
    }

    @Test
    public void respectsBudgetExhaustionAndBundleTruncation() throws IOException {
        ShenyuWebHandler webHandler = new ShenyuWebHandler(List.of(plugin("global", 1)),
                mock(ShenyuLoaderService.class), new ShenyuConfig());
        PluginInventoryCollector collector = new PluginInventoryCollector(webHandler);

        DiagnosticSection skipped = collector.collect(new DiagnosticBudget(0L, DEFAULT_MAX_BYTES));
        assertEquals(SectionStatus.SKIPPED, skipped.getStatus());

        DiagnosticProperties properties = new DiagnosticProperties();
        properties.setMaxSectionBytes(SMALL_MAX_BYTES);
        DiagnosticBundleService service = new DiagnosticBundleService(
                List.of(collector), properties, new DiagnosticBundleWriter(properties));
        DiagnosticSection truncated = service.collect().getSections().get(0);
        assertEquals(SectionStatus.TRUNCATED, truncated.getStatus());
        assertTrue(truncated.getSizeBytes() <= SMALL_MAX_BYTES);

        DiagnosticProperties normalProps = new DiagnosticProperties();
        DiagnosticBundleService bundleService = new DiagnosticBundleService(
                List.of(collector), normalProps, new DiagnosticBundleWriter(normalProps));
        byte[] archive = bundleService.bundle();
        String entry = readEntry(archive, "sections/plugins.json");
        assertTrue(entry.contains("\"installedPlugins\""));
        assertTrue(entry.contains("\"executionPath\""));
    }

    @Test
    void legacyPluginReportsUnknownWithoutInvokingRequestEffects() {
        ShenyuPlugin plugin = mock(ShenyuPlugin.class);
        when(plugin.named()).thenReturn("external-plugin");
        when(plugin.getOrder()).thenReturn(7);
        ShenyuWebHandler handler = mock(ShenyuWebHandler.class);
        when(handler.getPlugins()).thenReturn(Collections.singletonList(plugin));
        DiagnosticSection section = new PluginInventoryCollector(handler).collect(new DiagnosticBudget(1000, 8192));
        assertEquals(SectionStatus.OK, section.getStatus());
        JsonObject json = json(section);
        assertEquals("UNKNOWN", json.getAsJsonArray("plugins").get(0).getAsJsonObject().get("declarationStatus").getAsString());
        assertEquals("UNKNOWN", json.get("requestSelection").getAsString());
        verify(plugin, never()).execute(any(), any());
        verify(plugin, never()).skip(any());
        verify(plugin, never()).before(any());
        verify(plugin, never()).after(any());
    }

    @Test
    void recordAndByteBudgetsBoundCollectionBeforeFullInventoryMaterialization() {
        ShenyuPlugin plugin = mock(ShenyuPlugin.class);
        when(plugin.named()).thenReturn("bounded");
        ShenyuWebHandler handler = mock(ShenyuWebHandler.class);
        when(handler.getPlugins()).thenReturn(Collections.nCopies(10000, plugin));
        DiagnosticSection section = new PluginInventoryCollector(handler).collect(new DiagnosticBudget(1000, 1024));
        assertEquals(SectionStatus.TRUNCATED, section.getStatus());
        assertTrue(section.getContent().length <= 1024);
        assertTrue(json(section).get("collected").getAsInt() < 64);
        assertEquals(10000, json(section).get("count").getAsInt());
    }

    @Test
    void capsInventoryRecordsAt64AndReportsDeclaredCapabilityMetadata() {
        ShenyuPlugin declared = mock(ShenyuPlugin.class);
        when(declared.named()).thenReturn("collector-declared-plugin");
        when(declared.getOrder()).thenReturn(3);
        PluginCapabilityRegistry.shared().register(new PluginCapabilityDescriptor(1, "1", "collector-declared-plugin",
                declared.getClass().getName(), Map.of("http", PluginCapabilityDescriptor.Support.DECLARED),
                List.of(new PluginCapabilityDescriptor.Mode("test", PluginCapabilityDescriptor.Body.NONE,
                        PluginCapabilityDescriptor.Body.NONE, Set.of())),
                Set.of(), Set.of(), Set.of(), "test:RULE:1", "collector test"));
        ShenyuWebHandler handler = mock(ShenyuWebHandler.class);
        List<ShenyuPlugin> many = new ArrayList<>(Collections.nCopies(100, mock(ShenyuPlugin.class)));
        many.set(0, declared);
        when(handler.getPlugins()).thenReturn(many);
        when(handler.getInstalledPlugins()).thenReturn(List.of(declared));
        DiagnosticSection section = new PluginInventoryCollector(handler).collect(new DiagnosticBudget(DEFAULT_TIMEOUT_MS, DEFAULT_MAX_BYTES));
        assertEquals(SectionStatus.TRUNCATED, section.getStatus());
        JsonObject json = json(section);
        assertEquals(64, json.get("collected").getAsInt());
        JsonObject entry = json.getAsJsonArray("plugins").get(0).getAsJsonObject();
        assertEquals("DECLARED", entry.get("declarationStatus").getAsString());
        assertEquals("UNRESOLVED", entry.get("configurationReferenceStatus").getAsString());
    }

    @Test
    public void testCollectSkipsWhenBudgetAlreadyStopped() {
        ShenyuWebHandler webHandler = mock(ShenyuWebHandler.class);
        PluginInventoryCollector collector = new PluginInventoryCollector(webHandler);
        assertEquals("plugins", collector.name());

        DiagnosticBudget budget = new DiagnosticBudget(DEFAULT_TIMEOUT_MS, DEFAULT_MAX_BYTES);
        budget.cancel();

        DiagnosticSection section = collector.collect(budget);
        assertEquals(SectionStatus.SKIPPED, section.getStatus());
        assertEquals("budget exhausted before start", section.getReason());
        assertEquals(0, section.getSizeBytes());
        verify(webHandler, never()).getPlugins();
    }

    @Test
    public void testCollectBuildsOrderedInventoryWithClassNameFallback() {
        ShenyuPlugin namedPlugin = new NamedTestPlugin("divide", 50);
        ShenyuPlugin unnamedPlugin = new UnnamedTestPlugin(100);
        ShenyuWebHandler webHandler = new ShenyuWebHandler(List.of(namedPlugin, unnamedPlugin), null, new ShenyuConfig());
        PluginInventoryCollector collector = new PluginInventoryCollector(webHandler);

        DiagnosticSection section = collector.collect(new DiagnosticBudget(DEFAULT_TIMEOUT_MS, DEFAULT_MAX_BYTES));

        assertEquals(SectionStatus.OK, section.getStatus());
        JsonObject root = parse(section);
        assertEquals(2, root.get("count").getAsInt());
        assertEquals(2, root.get("collected").getAsInt());

        JsonArray plugins = root.getAsJsonArray("plugins");
        assertEquals(2, plugins.size());
        JsonObject first = plugins.get(0).getAsJsonObject();
        assertEquals("divide", first.get("name").getAsString());
        assertEquals(NamedTestPlugin.class.getName(), first.get("class").getAsString());
        assertEquals(50, first.get("order").getAsInt());

        JsonObject second = plugins.get(1).getAsJsonObject();
        assertEquals("UnnamedTestPlugin", second.get("name").getAsString());
        assertEquals(UnnamedTestPlugin.class.getName(), second.get("class").getAsString());
        assertEquals(100, second.get("order").getAsInt());
    }

    @Test
    public void testCollectTruncatesWhenBudgetStopsMidInventory() {
        final DiagnosticBudget budget = new DiagnosticBudget(DEFAULT_TIMEOUT_MS, DEFAULT_MAX_BYTES);
        final AtomicInteger orderReads = new AtomicInteger();
        final ShenyuPlugin cancellingPlugin = new ShenyuPlugin() {
            @Override
            public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
                return Mono.empty();
            }

            @Override
            public int getOrder() {
                if (orderReads.incrementAndGet() > 1) {
                    budget.cancel();
                }
                return 10;
            }

            @Override
            public String named() {
                return "first";
            }
        };
        ShenyuPlugin secondPlugin = new NamedTestPlugin("second", 20);
        ShenyuWebHandler webHandler = new ShenyuWebHandler(List.of(cancellingPlugin, secondPlugin), null, new ShenyuConfig());
        PluginInventoryCollector collector = new PluginInventoryCollector(webHandler);

        DiagnosticSection section = collector.collect(budget);

        assertEquals(SectionStatus.TRUNCATED, section.getStatus());
        assertEquals("inventory record, time or byte budget exhausted", section.getReason());
        JsonObject root = parse(section);
        assertEquals(2, root.get("count").getAsInt());
        assertEquals(1, root.get("collected").getAsInt());
        assertEquals(2, root.get("installedCount").getAsInt());
        assertEquals(0, root.get("installedCollected").getAsInt());
        assertEquals("first", root.getAsJsonArray("plugins").get(0).getAsJsonObject().get("name").getAsString());
    }

    private ShenyuPlugin plugin(final String name, final int order) {
        ShenyuPlugin plugin = mock(ShenyuPlugin.class, name);
        when(plugin.named()).thenReturn(name);
        when(plugin.getOrder()).thenReturn(order);
        return plugin;
    }

    private JsonObject parse(final DiagnosticSection section) {
        return JsonParser.parseString(new String(section.getContent(), StandardCharsets.UTF_8)).getAsJsonObject();
    }

    private JsonObject json(final DiagnosticSection section) {
        return GsonUtils.getInstance().fromJson(new String(section.getContent(), StandardCharsets.UTF_8), JsonObject.class);
    }

    private String readEntry(final byte[] archive, final String target) throws IOException {
        try (ZipInputStream zip = new ZipInputStream(new ByteArrayInputStream(archive), StandardCharsets.UTF_8)) {
            ZipEntry entry = zip.getNextEntry();
            while (Objects.nonNull(entry)) {
                if (entry.getName().equals(target)) {
                    return new String(zip.readAllBytes(), StandardCharsets.UTF_8);
                }
                entry = zip.getNextEntry();
            }
        }
        return "";
    }

    private static final class NamedTestPlugin implements ShenyuPlugin {

        private final String name;

        private final int order;

        private NamedTestPlugin(final String name, final int order) {
            this.name = name;
            this.order = order;
        }

        @Override
        public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
            return Mono.empty();
        }

        @Override
        public int getOrder() {
            return order;
        }

        @Override
        public String named() {
            return name;
        }
    }

    private static final class UnnamedTestPlugin implements ShenyuPlugin {

        private final int order;

        private UnnamedTestPlugin(final int order) {
            this.order = order;
        }

        @Override
        public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
            return Mono.empty();
        }

        @Override
        public int getOrder() {
            return order;
        }

        @Override
        public String named() {
            return "";
        }
    }
}
