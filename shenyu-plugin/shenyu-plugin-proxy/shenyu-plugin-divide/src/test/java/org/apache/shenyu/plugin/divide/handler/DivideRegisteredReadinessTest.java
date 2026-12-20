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

package org.apache.shenyu.plugin.divide.handler;

import com.sun.net.httpserver.HttpServer;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamKey;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.context.ApplicationEventPublisher;

import java.io.IOException;
import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.BooleanSupplier;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;

class DivideRegisteredReadinessTest {

    @Test
    void applyPolicyToAnExistingSelectorAndFollowSubsequentProviderUpdates() throws Exception {
        AtomicInteger status = new AtomicInteger(503);
        AtomicInteger calls = new AtomicInteger();
        HttpServer server = HttpServer.create(new InetSocketAddress(InetAddress.getByName("127.0.0.1"), 0), 0);
        server.createContext("/ready", exchange -> {
            try (exchange) {
                calls.incrementAndGet();
                exchange.sendResponseHeaders(status.get(), -1);
            }
        });
        server.start();
        String selector = "registered-readiness-integration";
        String endpoint = "127.0.0.1:" + server.getAddress().getPort();
        String namespace = "readiness-test";
        String props = "{\"healthCheckEnabled\":false,\"labels\":{\"release\":\"canary\"},\"readinessProbe\":\"GET /ready 200\"}";
        UpstreamCacheManager cache = UpstreamCacheManager.getInstance();
        Map<String, String> labels = Map.of("release", "canary");
        DivideUpstreamDataHandler discovery = new DivideUpstreamDataHandler();
        try (DividePluginDataHandler plugins = new DividePluginDataHandler()) {
            DiscoveryUpstreamData member = DiscoveryUpstreamData.builder().url(endpoint).protocol("http").props(props).status(0).weight(1).build();
            member.setId("external-row-1");
            member.setDiscoveryHandlerId("external-provider");
            DiscoverySyncData snapshot = new DiscoverySyncData();
            snapshot.setNamespaceId(namespace);
            snapshot.setSelectorId(selector);
            snapshot.setPluginName("divide");
            snapshot.setUpstreamDataList(List.of(member));
            discovery.handlerDiscoveryUpstreamData(snapshot);
            cache.registerLabelSubsets(selector, "rule", List.of(labels));
            assertEquals(1, cache.findUpstreamListBySelectorId(selector).size());
            String config = "{\"readinessProbes\":[{\"selectorId\":\"" + selector + "\",\"targets\":[\"" + endpoint + "\"],"
                    + "\"probe\":{\"type\":\"HTTP\",\"method\":\"GET\",\"path\":\"/ready\",\"expectedStatus\":\"200\"},"
                    + "\"timeoutMillis\":500,\"intervalMillis\":1000,\"maxBackoffMillis\":1000,\"successThreshold\":1,\"failureThreshold\":1}]}";
            PluginData policy = PluginData.builder().name("divide").namespaceId(namespace).config(config).enabled(true).build();
            plugins.handlerPlugin(policy);
            await(() -> calls.get() >= 1);
            discovery.handlerDiscoveryUpstreamData(snapshot);
            assertTrue(cache.findUpstreamListBySelectorId(selector).isEmpty());
            assertTrue(cache.findUpstreamListByLabels(selector, labels).isEmpty());
            assertFalse(cache.allowsReadinessRetry(selector, "http://" + endpoint));
            status.set(200);
            await(() -> cache.findAllUpstreamListBySelectorId(selector).size() == 1);
            assertEquals(1, cache.findUpstreamListByLabels(selector, labels).size());
            assertTrue(cache.allowsReadinessRetry(selector, "http://" + endpoint));
            policy.setConfig(config.replace("500,", "-1,"));
            assertThrows(IllegalArgumentException.class, () -> plugins.handlerPlugin(policy));
            assertTrue(cache.allowsReadinessRetry(selector, "http://" + endpoint));
            member.setStatus(1);
            discovery.handlerDiscoveryUpstreamData(snapshot);
            assertTrue(cache.findAllUpstreamListBySelectorId(selector).isEmpty());
            member.setStatus(0);
            member.setProps(props.replace("{\"healthCheckEnabled\"", "{\"notReady\":true,\"healthCheckEnabled\""));
            discovery.handlerDiscoveryUpstreamData(snapshot);
            assertFalse(cache.allowsReadinessRetry(selector, "http://" + endpoint));
            member.setProps(props);
            discovery.handlerDiscoveryUpstreamData(snapshot);
            await(() -> cache.allowsReadinessRetry(selector, "http://" + endpoint));
            member.setId("replacement-row");
            status.set(503);
            discovery.handlerDiscoveryUpstreamData(snapshot);
            assertFalse(cache.allowsReadinessRetry(selector, "http://" + endpoint));
            discovery.removeDiscoveryUpstreamData(DiscoveryUpstreamKey.from(snapshot));
            assertNull(cache.findUpstreamListBySelectorId(selector));
            discovery.handlerDiscoveryUpstreamData(snapshot);
            assertTrue(cache.findUpstreamListBySelectorId(selector).isEmpty());
            plugins.removePlugin(policy);
            assertEquals(1, cache.findUpstreamListBySelectorId(selector).size());
        } finally {
            cache.removeByKey(selector);
            cache.removeLabelSubsets(selector);
            server.stop(0);
        }
    }

    @Test
    void scopedRefreshKeepsTheGateUntilAnAuthoritativeSnapshotOmitsDivide() {
        final String selector = "scoped-readiness";
        final String domain = "http://127.0.0.1:8080";
        final String config = """
                {"readinessProbes":[{"selectorId":"scoped-readiness","targets":["127.0.0.1:8080"],"probe":{"type":"TCP"}}]}
                """;
        final PluginData policy = PluginData.builder().name("divide").namespaceId("edge").enabled(true).config(config).build();
        final UpstreamCacheManager cache = UpstreamCacheManager.getInstance();
        try (DividePluginDataHandler handler = new DividePluginDataHandler()) {
            CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(handler), mock(ApplicationEventPublisher.class),
                    new ShenyuConfig.SelectorMatchCache(), new ShenyuConfig.RuleMatchCache());
            assertTrue(subscriber.trySubscribePlugin(policy));
            subscriber.preparePluginRefresh("foreign", List.of());
            subscriber.preparePluginRefresh("edge", null);
            subscriber.preparePluginRefresh("edge", List.of(policy));
            assertFalse(cache.allowsReadinessRetry(selector, domain));
            assertEquals(policy, BaseDataCache.getInstance().obtainPluginData("divide"));

            subscriber.preparePluginRefresh("edge", List.of());
            assertTrue(cache.allowsReadinessRetry(selector, domain));
            assertNull(BaseDataCache.getInstance().obtainPluginData("divide"));
        } finally {
            BaseDataCache.getInstance().removePluginDataByPluginName("divide");
        }
    }

    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    void policyReplayRequiresUnambiguousDiscoveryBeforeProbing(final boolean policyFirst) throws Exception {
        AtomicInteger targetCalls = new AtomicInteger();
        AtomicInteger witnessCalls = new AtomicInteger();
        HttpServer target = healthyService(targetCalls);
        HttpServer witness = healthyService(witnessCalls);
        final String selector = "conflicting-source-" + policyFirst;
        final String targetUrl = "127.0.0.1:" + target.getAddress().getPort();
        final String witnessUrl = "127.0.0.1:" + witness.getAddress().getPort();
        final UpstreamCacheManager cache = UpstreamCacheManager.getInstance();
        final DivideUpstreamDataHandler discovery = new DivideUpstreamDataHandler();
        try (DividePluginDataHandler plugins = new DividePluginDataHandler()) {
            String config = """
                    {"readinessProbes":[{"selectorId":"%s","targets":["%s","%s"],"intervalMillis":1000,"concurrency":2,
                    "successThreshold":1,"probe":{"type":"HTTP","method":"GET","path":"/ready","expectedStatus":"200"}}]}
                    """.formatted(selector, targetUrl, witnessUrl);
            PluginData policy = PluginData.builder().name("divide").namespaceId("edge").enabled(true).config(config).build();
            DiscoveryUpstreamData first = registeredMember(targetUrl, "one");
            DiscoveryUpstreamData other = registeredMember(targetUrl, "two");
            DiscoveryUpstreamData witnessMember = registeredMember(witnessUrl, "witness");
            DiscoverySyncData snapshot = new DiscoverySyncData();
            snapshot.setSelectorId(selector);
            snapshot.setNamespaceId("edge");
            snapshot.setPluginName("divide");
            snapshot.setUpstreamDataList(List.of(first, other, witnessMember));
            if (policyFirst) {
                plugins.handlerPlugin(policy);
            }
            discovery.handlerDiscoveryUpstreamData(snapshot);
            plugins.handlerPlugin(policy);

            // Two successful witness probes establish scheduler progress while the target remains ambiguous.
            await(() -> witnessCalls.get() >= 2);
            assertEquals(List.of(witnessUrl), cache.findUpstreamListBySelectorId(selector).stream().map(Upstream::getUrl).toList());
            assertEquals(0, targetCalls.get());
            snapshot.setUpstreamDataList(List.of(first, witnessMember));
            discovery.handlerDiscoveryUpstreamData(snapshot);
            await(() -> cache.findUpstreamListBySelectorId(selector).stream().anyMatch(up -> targetUrl.equals(up.getUrl())));
            assertTrue(targetCalls.get() > 0);
        } finally {
            cache.removeByKey(selector);
            target.stop(0);
            witness.stop(0);
        }
    }

    private static DiscoveryUpstreamData registeredMember(final String endpoint, final String id) {
        DiscoveryUpstreamData row = DiscoveryUpstreamData.builder().url(endpoint).protocol("http").status(0).weight(1)
                .props("{\"healthCheckEnabled\":false,\"readinessProbe\":\"GET /ready 200\"}").build();
        row.setId(id);
        row.setDiscoveryHandlerId("registry");
        return row;
    }

    private static HttpServer healthyService(final AtomicInteger calls) throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress(InetAddress.getByName("127.0.0.1"), 0), 0);
        server.createContext("/ready", exchange -> {
            try (exchange) {
                calls.incrementAndGet();
                exchange.sendResponseHeaders(200, -1);
            }
        });
        server.start();
        return server;
    }

    private static void await(final BooleanSupplier condition) throws InterruptedException {
        long deadline = System.nanoTime() + Duration.ofSeconds(8).toNanos();
        while (!condition.getAsBoolean() && System.nanoTime() < deadline) {
            Thread.sleep(10);
        }
        assertTrue(condition.getAsBoolean());
    }
}
