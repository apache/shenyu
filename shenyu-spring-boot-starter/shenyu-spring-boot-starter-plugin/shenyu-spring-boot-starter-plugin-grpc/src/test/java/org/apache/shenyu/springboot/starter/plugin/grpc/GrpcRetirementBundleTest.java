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

package org.apache.shenyu.springboot.starter.plugin.grpc;

import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.handler.DiscoveryUpstreamDataHandler;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.plugin.grpc.cache.GrpcClientCache;
import org.apache.shenyu.web.diagnostics.DiagnosticBundleService;
import org.apache.shenyu.web.diagnostics.DiagnosticsConfiguration;
import org.apache.shenyu.web.handler.ShenyuWebHandler;
import org.junit.jupiter.api.Test;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

import java.io.ByteArrayInputStream;
import java.nio.charset.StandardCharsets;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.zip.ZipEntry;
import java.util.zip.ZipInputStream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/** Exercises real starter wiring, selector callbacks and archive output. */
class GrpcRetirementBundleTest {

    private static final String ID = "private-selector-8066";

    private final ApplicationContextRunner runner = new ApplicationContextRunner()
            .withConfiguration(AutoConfigurations.of(GrpcPluginConfiguration.class, DiagnosticsConfiguration.class))
            .withUserConfiguration(Gateway.class);

    @Test
    void disabledDoesNotCreateHistory() {
        runner.run(context -> assertFalse(context.containsBean("grpcRetirement")));
    }

    @Test
    void childWithoutLocalGrpcNeverReportsParentResources() {
        runner.withPropertyValues("shenyu.diagnostics.enabled=true").run(parent -> {
            PluginDataHandler handler = parent.getBean(PluginDataHandler.class);
            try {
                handler.handlerSelector(selector("private-parent"));
                JsonObject resources = archive(parent.getBean(DiagnosticBundleService.class)).get("resource-retirement");
                String generation = resources.getAsJsonArray("generations").get(0).getAsJsonObject().get("generationRef").getAsString();
                new ApplicationContextRunner().withParent(parent)
                        .withConfiguration(AutoConfigurations.of(DiagnosticsConfiguration.class))
                        .withPropertyValues("shenyu.diagnostics.enabled=true")
                        .withBean("handler", ShenyuWebHandler.class, () -> new ShenyuWebHandler(List.of(), null, new ShenyuConfig()))
                        .run(child -> {
                            Map<String, JsonObject> childZip = archive(child.getBean(DiagnosticBundleService.class));
                            assertEquals("UNSUPPORTED", childZip.get("resource-retirement").get("coverage").getAsString());
                            assertFalse(childZip.toString().contains(generation));
                        });
            } finally {
                GrpcClientCache.removeClient(ID);
            }
        });
    }

    @Test
    void localSourcesAndDisabledChildAreIsolated() {
        runner.withPropertyValues("shenyu.diagnostics.enabled=true").run(parent -> {
            PluginDataHandler handler = parent.getBean(PluginDataHandler.class);
            try {
                handler.handlerSelector(selector("private-parent"));
                runner.withParent(parent).withPropertyValues("shenyu.diagnostics.enabled=true").run(child -> {
                    JsonObject resources = archive(child.getBean(DiagnosticBundleService.class)).get("resource-retirement");
                    assertEquals("AVAILABLE", resources.get("coverage").getAsString());
                    assertEquals(0, resources.getAsJsonArray("generations").size());
                    assertNotEquals(parent.getBean("grpcRetirement"), child.getBean("grpcRetirement"));
                });
                runner.withParent(parent).withPropertyValues("shenyu.diagnostics.enabled=false").run(child -> {
                    assertFalse(child.containsLocalBean("grpcRetirement"));
                    assertFalse(child.containsLocalBean("diagnosticBundleService"));
                });
                assertEquals(1, archive(parent.getBean(DiagnosticBundleService.class)).get("resource-retirement").getAsJsonArray("generations").size());
            } finally {
                GrpcClientCache.removeClient(ID);
            }
        });
    }

    @Test
    void discoveryFirstKeepsTheOriginalGenerationWithoutBackfillingItsHandle() {
        verifyCallbackOrder(true);
    }

    @Test
    void selectorFirstKeepsItsGenerationWhenDiscoveryArrives() {
        verifyCallbackOrder(false);
    }

    private void verifyCallbackOrder(final boolean discoveryFirst) {
        runner.withPropertyValues("shenyu.diagnostics.enabled=true").run(context -> {
            SelectorData data = selector("private-handle");
            data.setId(ID + (discoveryFirst ? "-discovery-first" : "-selector-first"));
            PluginDataHandler handler = context.getBean(PluginDataHandler.class);
            DiscoveryUpstreamDataHandler discovery = context.getBean(DiscoveryUpstreamDataHandler.class);
            DiagnosticBundleService service = context.getBean(DiagnosticBundleService.class);
            Runnable submit = () -> discovery.handlerDiscoveryUpstreamData(discoveryData(data));
            Runnable subscribe = () -> handler.handlerSelector(data);
            try {
                (discoveryFirst ? submit : subscribe).run();
                final JsonObject before = archive(service).get("resource-retirement").getAsJsonArray("generations").get(0).getAsJsonObject();
                (discoveryFirst ? subscribe : submit).run();
                JsonObject resources = archive(service).get("resource-retirement");
                assertEquals("AVAILABLE", resources.get("coverage").getAsString());
                assertEquals(1, resources.getAsJsonArray("generations").size());
                JsonObject row = resources.getAsJsonArray("generations").get(0).getAsJsonObject();
                assertEquals(before.get("generationRef"), row.get("generationRef"));
                assertEquals(discoveryFirst ? "DISCOVERY" : "SELECTOR", row.get("creationSource").getAsString());
                assertEquals(!discoveryFirst, row.has("observedHandleDigest"));
            } finally {
                handler.removeSelector(data);
            }
        });
    }

    private DiscoverySyncData discoveryData(final SelectorData selector) {
        DiscoveryUpstreamData upstream = new DiscoveryUpstreamData();
        upstream.setUrl("127.0.0.1:8189");
        upstream.setProtocol("grpc");
        upstream.setStatus(0);
        upstream.setWeight(50);
        DiscoverySyncData data = new DiscoverySyncData();
        data.setSelectorId(selector.getId());
        data.setPluginName(selector.getPluginName());
        data.setNamespaceId(selector.getNamespaceId());
        data.setUpstreamDataList(List.of(upstream));
        return data;
    }

    @Test
    void correlatesOnlyCreationFieldsInTheFinalArchive() {
        runner.withPropertyValues("shenyu.diagnostics.enabled=true").run(context -> {
            PluginDataHandler handler = context.getBean(PluginDataHandler.class);
            DiagnosticBundleService service = context.getBean(DiagnosticBundleService.class);
            SelectorData first = selector("private-handle-one");
            BaseDataCache cache = BaseDataCache.getInstance();
            try {
                cache.cacheSelectData(first);
                handler.handlerSelector(first);
                Map<String, JsonObject> archive = archive(service);
                JsonObject resources = archive.get("resource-retirement");
                JsonObject row = resources.getAsJsonArray("generations").get(0).getAsJsonObject();
                final JsonObject plugin = archive.get("plugins").getAsJsonArray("installedPlugins").get(0).getAsJsonObject();
                JsonObject digest = archive.get("config-digest").getAsJsonArray("selectors").get(0).getAsJsonObject();
                assertEquals("ACTIVE", row.get("state").getAsString());
                assertEquals(resources.get("diagnosticsBootId"), archive.get("config-lifecycle").get("diagnosticsBootId"));
                assertEquals(resources.get("diagnosticsBootId"), digest.get("diagnosticsBootId"));
                assertEquals(row.get("pluginInstanceRef").getAsString(), plugin.get("pluginInstanceRef").getAsString());
                assertEquals(row.get("selectorRef").getAsString(), digest.get("selectorRef").getAsString());
                assertEquals(row.get("generationRef").getAsString(), digest.get("observedGenerationRef").getAsString());
                assertEquals(row.get("observedHandleDigest").getAsString(), digest.get("handleDigest").getAsString());
                SelectorData replacement = selector("private-handle-two");
                cache.cacheSelectData(replacement);
                handler.handlerSelector(replacement);
                Map<String, JsonObject> changed = archive(service);
                JsonObject current = changed.get("config-digest").getAsJsonArray("selectors").get(0).getAsJsonObject();
                assertNotEquals(row.get("observedHandleDigest"), current.get("handleDigest"));
                assertFalse(current.has("selectorRef"));
                JsonObject retained = changed.get("resource-retirement").getAsJsonArray("generations").get(0).getAsJsonObject();
                assertEquals(row.get("observedHandleDigest"), retained.get("observedHandleDigest"));
                assertEquals(row.get("generationRef"), retained.get("generationRef"));
            } finally {
                cache.removeSelectData(first);
                GrpcClientCache.removeClient(ID);
            }
        });
    }

    private SelectorData selector(final String handle) {
        SelectorData selector = new SelectorData();
        selector.setNamespaceId("private-namespace");
        selector.setId(ID);
        selector.setPluginName("grpc");
        selector.setContinued(true);
        selector.setSort(1);
        selector.setHandle(handle);
        return selector;
    }

    private Map<String, JsonObject> archive(final DiagnosticBundleService service) throws Exception {
        Map<String, JsonObject> entries = new HashMap<>();
        Map<String, Integer> sizes = new HashMap<>();
        try (ZipInputStream zip = new ZipInputStream(new ByteArrayInputStream(service.bundle()))) {
            ZipEntry entry;
            while (Objects.nonNull(entry = zip.getNextEntry())) {
                String text = new String(zip.readAllBytes(), StandardCharsets.UTF_8);
                assertFalse(text.contains("private-"));
                sizes.put(entry.getName(), text.getBytes(StandardCharsets.UTF_8).length);
                if (!text.isEmpty()) {
                    entries.put(entry.getName().replace("sections/", "").replace(".json", ""), JsonParser.parseString(text).getAsJsonObject());
                }
            }
        }
        assertTrue(entries.containsKey("manifest"));
        entries.get("manifest").getAsJsonArray("sections").forEach(element -> {
            JsonObject summary = element.getAsJsonObject();
            String path = "sections/" + summary.get("name").getAsString() + ".json";
            assertEquals(sizes.get(path).intValue(), summary.get("sizeBytes").getAsInt());
        });
        return entries;
    }

    @Configuration
    static class Gateway {

        @Bean
        ShenyuWebHandler handler(final ShenyuPlugin plugin) {
            return new ShenyuWebHandler(List.of(plugin), null, new ShenyuConfig());
        }
    }
}
