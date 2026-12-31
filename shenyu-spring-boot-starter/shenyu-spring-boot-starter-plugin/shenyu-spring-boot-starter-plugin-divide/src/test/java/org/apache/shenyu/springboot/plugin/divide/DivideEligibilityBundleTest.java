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

package org.apache.shenyu.springboot.plugin.divide;

import com.google.gson.JsonArray;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import com.sun.net.httpserver.HttpServer;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.base.cache.DivideEligibilityEvidence;
import org.apache.shenyu.plugin.base.circuitbreaker.UpstreamCircuitBreaker;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.plugin.divide.handler.DivideUpstreamDataHandler;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamKey;
import org.apache.shenyu.web.diagnostics.DiagnosticBundleService;
import org.apache.shenyu.web.diagnostics.DiagnosticsConfiguration;
import org.apache.shenyu.web.handler.ShenyuWebHandler;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.zip.ZipEntry;
import java.util.zip.ZipInputStream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;

class DivideEligibilityBundleTest {

    private static final String NAMESPACE = "sensitive-namespace";

    private static final String SELECTOR = "sensitive-selector";

    private static final String ADDRESS = "private-inventory:8080";

    private static final String SECTION = "sections/divide-upstream-eligibility.json";

    private final ApplicationContextRunner runner = new ApplicationContextRunner()
            .withUserConfiguration(DividePluginConfiguration.class, DiagnosticsConfiguration.class)
            .withBean(ShenyuWebHandler.class, () -> mock(ShenyuWebHandler.class))
            .withBean(ShenyuConfig.class, () -> {
                ShenyuConfig config = new ShenyuConfig();
                config.setNamespace(NAMESPACE);
                return config;
            });

    @Test
    void bundleFollowsSuccessfulDiscoveryAndSelectorRemoval() {
        runner.withPropertyValues("shenyu.diagnostics.enabled=true", "shenyu.upstream-circuit-breaker.failure-threshold=1").run(context -> {
            DiagnosticBundleService bundles = context.getBean(DiagnosticBundleService.class);
            DivideUpstreamDataHandler handler = context.getBean(DivideUpstreamDataHandler.class);
            PluginDataHandler plugin = context.getBean("dividePluginDataHandler", PluginDataHandler.class);
            DiscoverySyncData data = data("{}");
            handler.handlerDiscoveryUpstreamData(data);
            String key = breakerKey(ADDRESS);
            UpstreamCircuitBreaker breaker = context.getBean(UpstreamCircuitBreaker.class);
            try {
                breaker.recordFailure(key);
                String text = entries(bundles).get(SECTION);
                JsonObject row = JsonParser.parseString(text).getAsJsonArray().get(0).getAsJsonObject();
                assertEquals("IN_POOL", row.get("poolMembership").getAsString());
                assertEquals("WAITING", row.getAsJsonObject("breaker").get("phase").getAsString());
                assertTrue(row.getAsJsonObject("discovery").get("ready").getAsBoolean());
                assertFalse(row.getAsJsonObject("discovery").get("draining").getAsBoolean());
                assertFalse(text.contains(NAMESPACE));
                assertFalse(text.contains(SELECTOR));
                assertFalse(text.contains(ADDRESS));

                handler.handlerDiscoveryUpstreamData(data("{\"draining\":true}"));
                JsonObject draining = rows(bundles).get(0).getAsJsonObject();
                assertEquals(row.get("endpointRef"), draining.get("endpointRef"));
                assertTrue(draining.getAsJsonObject("discovery").get("draining").getAsBoolean());
                assertFalse("IN_POOL".equals(draining.get("poolMembership").getAsString()));
                assertEquals("WAITING", draining.getAsJsonObject("breaker").get("phase").getAsString());

                handler.removeDiscoveryUpstreamData(DiscoveryUpstreamKey.from(data));
                assertTrue(rows(bundles).isEmpty());
                handler.handlerDiscoveryUpstreamData(data);
                JsonObject restored = rows(bundles).get(0).getAsJsonObject();
                assertEquals(row.get("endpointRef"), restored.get("endpointRef"));
                assertEquals("ORDINARY_ALLOWED", restored.getAsJsonObject("breaker").get("phase").getAsString());
                plugin.removeSelector(SelectorData.builder().id(SELECTOR).build());
                assertTrue(rows(bundles).isEmpty());
            } finally {
                breaker.reset(key);
                handler.removeDiscoveryUpstreamData(DiscoveryUpstreamKey.from(data));
            }
        });
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void discoveryRefreshRetiresOnlyRemovedGatewayBreakers(final boolean diagnostics) {
        runner.withPropertyValues("shenyu.diagnostics.enabled=" + diagnostics, "shenyu.upstream-circuit-breaker.failure-threshold=1").run(context -> {
            DivideUpstreamDataHandler handler = context.getBean(DivideUpstreamDataHandler.class);
            UpstreamCircuitBreaker breaker = context.getBean(UpstreamCircuitBreaker.class);
            DiscoverySyncData both = data("{}");
            DiscoverySyncData remaining = data("{}");
            String removedAddress = "removed:8080";
            DiscoveryUpstreamData removed = DiscoveryUpstreamData.builder().status(0).protocol("http://").url(removedAddress).build();
            both.setUpstreamDataList(List.of(removed, remaining.getUpstreamDataList().get(0)));
            try {
                handler.handlerDiscoveryUpstreamData(both);
                String removedKey = breakerKey(removedAddress);
                String retainedKey = breakerKey(ADDRESS);
                breaker.recordFailure(removedKey);
                breaker.recordFailure(retainedKey);

                assertFalse(breaker.isRequestAllowed(removedKey));
                handler.handlerDiscoveryUpstreamData(remaining);
                handler.handlerDiscoveryUpstreamData(both);
                assertTrue(breaker.isRequestAllowed(breakerKey(removedAddress)), "Reusing the removed address must not inherit the previous failure");
                assertFalse(breaker.isRequestAllowed(retainedKey), "Refreshing the retained endpoint must not reset its breaker");
            } finally {
                handler.removeDiscoveryUpstreamData(DiscoveryUpstreamKey.from(both));
            }
        });
    }

    @Test
    void pendingReadinessNarrowsRoutingWithoutChangingHealthyPoolEvidence() throws Exception {
        CountDownLatch requestReceived = new CountDownLatch(1);
        CountDownLatch finish = new CountDownLatch(1);
        HttpServer upstream = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        String path = "/private-health";
        upstream.createContext(path, exchange -> {
            try (exchange) {
                requestReceived.countDown();
                if (finish.await(10, TimeUnit.SECONDS)) {
                    exchange.sendResponseHeaders(200, -1);
                }
            } catch (InterruptedException ex) {
                Thread.currentThread().interrupt();
            }
        });
        upstream.start();
        try {
            runner.withPropertyValues("shenyu.diagnostics.enabled=true").run(context -> {
                String endpoint = "127.0.0.1:" + upstream.getAddress().getPort();
                String selector = "readiness-pool-evidence";
                DivideUpstreamDataHandler handler = context.getBean(DivideUpstreamDataHandler.class);
                PluginDataHandler plugin = context.getBean("dividePluginDataHandler", PluginDataHandler.class);
                DiscoverySyncData discovery = data("{\"healthCheckEnabled\":false,\"readinessProbe\":\"GET " + path + " 200\"}");
                discovery.setSelectorId(selector);
                DiscoveryUpstreamData registered = discovery.getUpstreamDataList().get(0);
                registered.setUrl(endpoint);
                registered.setId("private-member");
                registered.setDiscoveryHandlerId("private-registry");
                String config = "{\"readinessProbes\":[{\"selectorId\":\"" + selector + "\",\"targets\":[\"" + endpoint
                        + "\"],\"probe\":{\"type\":\"HTTP\",\"method\":\"GET\",\"path\":\"" + path + "\",\"expectedStatus\":\"200\"},\"timeoutMillis\":5000}]}";
                PluginData policy = PluginData.builder().name("divide").namespaceId(NAMESPACE).enabled(true).config(config).build();
                try {
                    plugin.handlerPlugin(policy);
                    handler.handlerDiscoveryUpstreamData(discovery);
                    assertTrue(requestReceived.await(5, TimeUnit.SECONDS));
                    assertTrue(UpstreamCacheManager.getInstance().findAllUpstreamListBySelectorId(selector).isEmpty());
                    Map<String, String> bundle = entries(context.getBean(DiagnosticBundleService.class));
                    JsonObject row = JsonParser.parseString(bundle.get(SECTION)).getAsJsonArray().get(0).getAsJsonObject();
                    assertEquals("IN_POOL", row.get("poolMembership").getAsString());
                    assertEquals(Set.of("selectorRef", "endpointRef", "discovery", "poolMembership", "breaker"), row.keySet());
                    assertEquals(Set.of("ready", "draining", "appliedAtEpochMs"), row.getAsJsonObject("discovery").keySet());
                    String archive = String.join("\n", bundle.values());
                    for (String raw : List.of(endpoint, selector, path, registered.getId(), registered.getDiscoveryHandlerId())) {
                        assertFalse(archive.contains(raw));
                    }
                } finally {
                    finish.countDown();
                    handler.removeDiscoveryUpstreamData(DiscoveryUpstreamKey.from(discovery));
                    plugin.removePlugin(policy);
                }
            });
        } finally {
            finish.countDown();
            upstream.stop(0);
        }
    }

    @Test
    void ambiguousNamespaceCannotExposeEvidenceFromThePreviousOwner() {
        runner.withPropertyValues("shenyu.diagnostics.enabled=true").run(context -> {
            DiagnosticBundleService bundles = context.getBean(DiagnosticBundleService.class);
            DivideUpstreamDataHandler handler = context.getBean(DivideUpstreamDataHandler.class);
            DiscoverySyncData foreign = data("{}");
            foreign.setNamespaceId("another-namespace");
            try {
                handler.handlerDiscoveryUpstreamData(foreign);
                handler.removeDiscoveryUpstreamData(DiscoveryUpstreamKey.from(foreign));
                handler.handlerDiscoveryUpstreamData(data("{}"));
                JsonObject row = rows(bundles).get(0).getAsJsonObject();
                assertEquals("UNKNOWN", row.getAsJsonObject("breaker").get("phase").getAsString());
                assertFalse(row.has("endpointRef"));
                assertFalse(row.has("selectorRef"));
            } finally {
                handler.removeDiscoveryUpstreamData(DiscoveryUpstreamKey.from(foreign));
            }
        });
    }

    @Test
    void optionalBeansReflectTheActualGatewayConfiguration() {
        runner.run(context -> {
            assertTrue(context.getBeansOfType(DivideEligibilityEvidence.class).isEmpty());
            assertTrue(context.getBeansOfType(DiagnosticBundleService.class).isEmpty());
        });
        runner.withPropertyValues("shenyu.diagnostics.enabled=true", "shenyu.plugins.divide.enabled=false").run(context -> {
            assertTrue(context.getBeansOfType(DivideEligibilityEvidence.class).isEmpty());
            Map<String, String> archive = entries(context.getBean(DiagnosticBundleService.class));
            assertTrue(archive.get("manifest.json").contains("UNSUPPORTED"));
        });
    }

    private static String breakerKey(final String address) {
        Upstream member = UpstreamCacheManager.getInstance().findAllUpstreamListBySelectorId(SELECTOR).stream()
                .filter(upstream -> address.equals(upstream.getUrl())).findFirst().orElseThrow();
        return UpstreamCircuitBreaker.buildKey(SELECTOR, member);
    }

    private DiscoverySyncData data(final String props) {
        DiscoverySyncData data = new DiscoverySyncData();
        data.setNamespaceId(NAMESPACE);
        data.setPluginName("divide");
        data.setSelectorId(SELECTOR);
        data.setUpstreamDataList(List.of(DiscoveryUpstreamData.builder().status(0).protocol("http://").url(ADDRESS).props(props).build()));
        return data;
    }

    private static JsonArray rows(final DiagnosticBundleService service) throws IOException {
        return JsonParser.parseString(entries(service).get(SECTION)).getAsJsonArray();
    }

    private static Map<String, String> entries(final DiagnosticBundleService service) throws IOException {
        Map<String, String> result = new HashMap<>();
        try (ZipInputStream zip = new ZipInputStream(new ByteArrayInputStream(service.bundle()))) {
            ZipEntry entry;
            while (Objects.nonNull(entry = zip.getNextEntry())) {
                result.put(entry.getName(), new String(zip.readAllBytes(), StandardCharsets.UTF_8));
            }
        }
        return result;
    }
}
