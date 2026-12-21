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

import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamKey;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.UpstreamCheckUtils;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.cache.UpstreamCheckTask;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.base.cache.DivideEligibilityEvidence;
import org.apache.shenyu.plugin.base.circuitbreaker.UpstreamCircuitBreaker;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.MockedStatic;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;
import org.springframework.test.util.ReflectionTestUtils;

import java.sql.Timestamp;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.when;

@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public class DivideUpstreamDataHandlerTest {

    private DiscoverySyncData discoverySyncData;

    private DivideUpstreamDataHandler divideUpstreamDataHandler;

    private MockedStatic<UpstreamCheckUtils> mockCheckUtils;

    @BeforeEach
    public void setUp() {
        this.divideUpstreamDataHandler = new DivideUpstreamDataHandler();
        List<DiscoveryUpstreamData> divideUpstreamList = Stream.of(3)
                .map(weight -> DiscoveryUpstreamData.builder()
                        .url("mock-" + weight)
                        .dateUpdated(new Timestamp(System.currentTimeMillis()))
                        .build())
                .collect(Collectors.toList());
        this.discoverySyncData = mock(DiscoverySyncData.class);
        when(discoverySyncData.getSelectorId()).thenReturn("handler");
        when(discoverySyncData.getUpstreamDataList()).thenReturn(divideUpstreamList);

        // mock static
        mockCheckUtils = mockStatic(UpstreamCheckUtils.class);
        mockCheckUtils.when(() -> UpstreamCheckUtils.checkUrl(anyString(), anyInt())).thenReturn(true);
    }

    @AfterEach
    public void tearDown() {
        UpstreamCacheManager.getInstance().removeByKey("handler");
        mockCheckUtils.close();
    }

    /**
     * Handler selector test.
     */
    @Test
    public void handlerDiscoveryUpstreamDataTest() {
        divideUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);
        List<Upstream> result = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler");
        assertEquals(discoverySyncData.getUpstreamDataList().get(0).getUrl(), result.get(0).getUrl());
        DiscoverySyncData discoverySyncData = new DiscoverySyncData();
        discoverySyncData.setSelectorId(null);
        divideUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);
    }

    @Test
    public void removeDiscoveryUpstreamDataTest() {
        divideUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);
        assertNotNull(UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler"));

        divideUpstreamDataHandler.removeDiscoveryUpstreamData(DiscoveryUpstreamKey.from(discoverySyncData));

        assertNull(UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler"));
    }

    /**
     * Handler discovery upstream props metadata test.
     */
    @Test
    public void handlerDiscoveryUpstreamDataWithPropsMetadataTest() {
        Properties properties = new Properties();
        properties.setProperty("warmup", "20");
        properties.setProperty("gray", "true");
        properties.setProperty("healthCheckEnabled", "false");
        properties.setProperty("az", "az1");
        properties.setProperty("version", "v2");
        Timestamp created = Timestamp.valueOf("2025-01-02 03:04:05");
        DiscoveryUpstreamData discoveryUpstreamData = DiscoveryUpstreamData.builder()
                .url("mock-props")
                .status(0)
                .weight(10)
                .props(GsonUtils.getInstance().toJson(properties))
                .dateCreated(created)
                .build();
        when(discoverySyncData.getUpstreamDataList()).thenReturn(List.of(discoveryUpstreamData));

        divideUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);

        Upstream upstream = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler").get(0);
        assertEquals("az1", upstream.getMetadata().get("az"));
        assertEquals("v2", upstream.getMetadata().get("version"));
        assertEquals("20", upstream.getMetadata().get("warmup"));
        assertEquals(20, upstream.getWarmup());
        assertEquals(created.getTime(), upstream.getTimestamp());
        assertEquals(false, upstream.isHealthCheckEnabled());
    }

    @Test
    public void handlerDiscoveryUpdatesProtocolAndPropsTest() {
        final DiscoveryUpstreamData original = DiscoveryUpstreamData.builder().url("mock-update:8080").protocol("http://").status(0).weight(10)
                .props("{\"warmup\":\"10\",\"healthCheckEnabled\":\"false\",\"az\":\"old\"}").build();
        when(discoverySyncData.getUpstreamDataList()).thenReturn(List.of(original));
        divideUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);
        final Upstream cached = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler").get(0);
        final DiscoveryUpstreamData updated = DiscoveryUpstreamData.builder().url(original.getUrl()).protocol("https://").status(0).weight(20)
                .props("{\"warmup\":\"30\",\"healthCheckEnabled\":\"false\",\"az\":\"new\"}").build();
        when(discoverySyncData.getUpstreamDataList()).thenReturn(List.of(updated));

        divideUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);

        final List<Upstream> after = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler");
        assertEquals(1, after.size());
        assertSame(cached, after.get(0));
        assertEquals("https://", cached.getProtocol());
        assertEquals(30, cached.getWarmup());
        assertEquals("new", cached.getMetadata().get("az"));
    }

    /**
     * Plugin named test.
     */
    @Test
    public void pluginNamedTest() {
        assertEquals(divideUpstreamDataHandler.pluginName(), PluginEnum.DIVIDE.getName());
    }

    @ParameterizedTest
    @ValueSource(strings = {
        "{\"warmup\":\"12\",\"gray\":\"true\",\"healthCheckEnabled\":\"false\",\"labels\":{\"release\":\"canary\"}}",
        "{\"warmup\":12,\"gray\":true,\"healthCheckEnabled\":false,\"labels\":{\"release\":\"canary\"}}"
    })
    public void testScalarCompatibilityRetainsLegacyGraySelection(final String props) {
        publish(List.of(instance("canary:8080", props), instance("stable:8080", "{\"labels\":{\"release\":\"stable\"}}")));
        List<Upstream> upstreams = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler");
        assertEquals(1, upstreams.size());
        Upstream canary = upstreams.get(0);
        assertEquals(12, canary.getWarmup());
        assertTrue(canary.isGray());
        assertFalse(canary.isHealthCheckEnabled());
        assertEquals(Map.of("release", "canary"), canary.getLabels());
    }

    @Test
    public void testRoutingLabelsDoNotOverwriteFlatMetadata() {
        publish(List.of(instance("backend:8080", "{\"release\":\"metadata-value\",\"labels\":{\"release\":\"canary\"},\"custom\":{\"nested\":true}}")));
        Upstream original = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler").get(0);
        assertEquals("metadata-value", original.getMetadata().get("release"));
        assertEquals(Map.of("release", "canary"), original.getLabels());
        publish(List.of(instance("backend:8080", "{\"release\":\"new-metadata\"}")));
        Upstream updated = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler").get(0);
        assertSame(original, updated);
        assertTrue(updated.getLabels().isEmpty());
        assertEquals("new-metadata", updated.getMetadata().get("release"));
    }

    @Test
    public void testLabelUpdatesAndDeletionRetainStatistics() {
        publish(List.of(instance("backend:8080", "{\"labels\":{\"release\":\"canary\",\"region\":\"shanghai\"}}")));
        Upstream original = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler").get(0);
        original.getSucceeded().set(17);
        original.setLag(42);
        publish(List.of(instance("backend:8080", "{\"labels\":{\"release\":\"stable\"}}")));
        Upstream updated = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler").get(0);
        assertSame(original, updated);
        assertEquals(17, updated.getSucceeded().get());
        assertEquals(42, updated.getLag());
        assertFalse(updated.isGray());
        assertEquals(Map.of("release", "stable"), updated.getLabels());
        publish(List.of(instance("backend:8080", "{\"labels\":{}}")));
        assertTrue(original.getLabels().isEmpty());
        publish(List.of(instance("backend:8080", "{\"labels\":{\"release\":\"canary\"}}")));
        publish(List.of(instance("backend:8080", "{}")));
        assertTrue(original.getLabels().isEmpty());
    }

    @ParameterizedTest
    @ValueSource(strings = {"[]", "{\"labels\":[]}", "{\"labels\":null}", "{\"labels\":{\"release\":1}}",
        "{\"labels\":{\"release\":true}}", "{\"labels\":{\"release\":null}}", "{\"labels\":{\"release\":{}}}",
        "{\"labels\":{\"release\":\" \"}}", "{\"warmup\":1.5}"})
    public void testInvalidUpdateDoesNotPublishPartialState(final String invalidProps) {
        publish(List.of(instance("backend:8080", "{\"gray\":true,\"labels\":{\"release\":\"canary\"}}")));
        final List<Upstream> before = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler");
        assertThrows(RuntimeException.class, () -> publish(List.of(instance("backend:8080", "{}"), instance("bad:8080", invalidProps))));
        List<Upstream> after = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler");
        assertEquals(before, after);
        assertSame(before.get(0), after.get(0));
        assertEquals(1, before.size());
        assertTrue(before.get(0).isGray());
        assertEquals(Map.of("release", "canary"), before.get(0).getLabels());
    }

    @Test
    public void testMissingPropsKeepLegacyDefaults() {
        publish(List.of(instance("backend:8080", null)));
        Upstream upstream = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler").get(0);
        assertEquals(10, upstream.getWarmup());
        assertFalse(upstream.isGray());
        assertTrue(upstream.isHealthCheckEnabled());
        assertTrue(upstream.getLabels().isEmpty());
    }

    @Test
    public void testLabelsDoNotFilterInstancesWithoutLegacyGray() {
        publish(List.of(instance("canary:8080", "{\"labels\":{\"release\":\"canary\"}}"),
                instance("stable:8080", "{\"labels\":{\"release\":\"stable\"}}")));
        List<Upstream> upstreams = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler");
        assertEquals(2, upstreams.size());
        assertEquals(Map.of("release", "canary"), upstreams.get(0).getLabels());
        assertEquals(Map.of("release", "stable"), upstreams.get(1).getLabels());
    }

    @Test
    public void testSerializedDiscoveryUpdatePreservesLabelsAndNestedProps() {
        final String props = "{\"az\":\"east\",\"custom\":{\"tls\":true},\"labels\":{\"release\":\"stable\"}}";
        DiscoverySyncData payload = new DiscoverySyncData();
        payload.setSelectorId("handler");
        payload.setUpstreamDataList(List.of(instance("backend:8080", props)));
        DiscoverySyncData received = GsonUtils.getInstance().fromJson(GsonUtils.getInstance().toJson(payload), DiscoverySyncData.class);
        divideUpstreamDataHandler.handlerDiscoveryUpstreamData(received);
        Upstream upstream = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler").get(0);
        assertEquals(props, received.getUpstreamDataList().get(0).getProps());
        assertEquals(Map.of("release", "stable"), upstream.getLabels());
        assertEquals("east", upstream.getMetadata().get("az"));
        assertFalse(upstream.getMetadata().containsKey("labels"));
        assertFalse(upstream.getMetadata().containsKey("custom"));
    }

    @Test
    public void testLabelDeletionAlsoUpdatesUnhealthyInstance() {
        publish(List.of(instance("backend:8080", "{\"labels\":{\"release\":\"canary\"}}")));
        final Upstream original = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler").get(0);
        final UpstreamCheckTask task = (UpstreamCheckTask) ReflectionTestUtils.getField(UpstreamCacheManager.getInstance(), "task");
        original.setHealthy(false);
        original.setLastUnhealthyTimestamp(123);
        original.getSucceeded().set(17);
        task.putToMap(task.getUnhealthyUpstream(), "handler", original);
        task.removeFromMap(task.getHealthyUpstream(), "handler", original);
        publish(List.of(instance("backend:8080", "{}")));
        assertSame(original, task.getUnhealthyUpstream().get("handler").get(0));
        assertTrue(original.getLabels().isEmpty());
        assertFalse(original.isHealthy());
        assertEquals(123, original.getLastUnhealthyTimestamp());
        assertEquals(17, original.getSucceeded().get());
    }

    @Test
    public void testLegacyGrayPolicyAndLiveFlagUpdates() {
        DiscoveryUpstreamData gray = instance("gray:8080", "{\"gray\":true}");
        DiscoveryUpstreamData ordinary = instance("ordinary:8080", "{}");
        publish(List.of(gray, ordinary));
        UpstreamCacheManager manager = UpstreamCacheManager.getInstance();
        assertEquals(List.of("gray:8080"), manager.findUpstreamListBySelectorId("handler").stream().map(Upstream::getUrl).toList());
        assertEquals(2, manager.findAllUpstreamListBySelectorId("handler").size());
        Upstream cached = manager.findUpstreamListBySelectorId("handler").get(0);
        cached.getSucceeded().set(17);
        gray.setProps("{}");
        ordinary.setProps("{\"gray\":true}");
        publish(List.of(gray, ordinary));
        assertEquals(List.of("ordinary:8080"), manager.findUpstreamListBySelectorId("handler").stream().map(Upstream::getUrl).toList());
        assertFalse(cached.isGray());
        assertEquals(17, cached.getSucceeded().get());
        ordinary.setProps("{}");
        publish(List.of(gray, ordinary));
        assertEquals(2, manager.findUpstreamListBySelectorId("handler").size());
    }

    @Test
    public void testUnhealthyGrayDoesNotFallBackAndRemovalClearsGrayPolicy() {
        DiscoveryUpstreamData gray = instance("gray:8080", "{\"gray\":true}");
        gray.setStatus(1);
        DiscoveryUpstreamData ordinary = instance("ordinary:8080", "{}");
        publish(List.of(gray, ordinary));
        UpstreamCacheManager manager = UpstreamCacheManager.getInstance();
        assertTrue(manager.findUpstreamListBySelectorId("handler").isEmpty());
        assertEquals(List.of("ordinary:8080"), manager.findAllUpstreamListBySelectorId("handler").stream().map(Upstream::getUrl).toList());
        publish(List.of());
        assertNull(manager.findAllUpstreamListBySelectorId("handler"));
        publish(List.of(ordinary));
        assertEquals(1, manager.findUpstreamListBySelectorId("handler").size());
    }

    @Test
    public void testDrainingUpstreamIsNotSelectable() {
        publish(List.of(instance("sibling:8080", "{}"), instance("draining:8080", "{\"draining\":true}")));
        List<Upstream> upstreams = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler");
        assertEquals(1, upstreams.size());
        assertEquals("sibling:8080", upstreams.get(0).getUrl());
        // draining travels through props into the loadbalancer entity, not through status
        publish(List.of(instance("sibling:8080", "{}"), instance("draining:8080", "{}")));
        assertEquals(2, UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler").size());
    }

    @Test
    public void testNotReadyUpstreamIsNotSelectable() {
        publish(List.of(instance("sibling:8080", "{}"), instance("starting:8080", "{\"notReady\":true}")));
        List<Upstream> upstreams = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler");
        assertEquals(1, upstreams.size());
        assertEquals("sibling:8080", upstreams.get(0).getUrl());
        // readiness travels through props into the loadbalancer entity, not through status
        publish(List.of(instance("sibling:8080", "{}"), instance("starting:8080", "{}")));
        assertEquals(2, UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler").size());
    }

    @Test
    public void removalUsesTheEvidenceBreakerWithoutClearingTheSharedBreaker() {
        UpstreamCircuitBreaker gateway = UpstreamCircuitBreaker.create(1, UpstreamCircuitBreaker.DEFAULT_HALF_OPEN_WAIT_MILLIS);
        UpstreamCircuitBreaker shared = UpstreamCircuitBreaker.getInstance();
        DivideUpstreamDataHandler handler = new DivideUpstreamDataHandler(new DivideEligibilityEvidence("test", gateway));
        String key = UpstreamCircuitBreaker.buildKey("handler", Upstream.builder().url("isolated:8080").build());
        try {
            gateway.recordFailure(key);
            for (int i = 0; i < UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD; i++) {
                shared.recordFailure(key);
            }
            handler.removeDiscoveryUpstreamData(DiscoveryUpstreamKey.from(discoverySyncData));
            assertTrue(gateway.isRequestAllowed(key));
            assertFalse(shared.isRequestAllowed(key));
        } finally {
            shared.reset(key);
        }
    }

    @Test
    public void testInstanceIdPropagatesFromPropsAndAppearsInToString() {
        publish(List.of(instance("reused:8080", "{\"instanceId\":\"pod-uid-1\"}")));
        List<Upstream> upstreams = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("handler");
        assertEquals(1, upstreams.size());
        Upstream first = upstreams.get(0);
        assertEquals("pod-uid-1", first.getInstanceId());
        assertTrue(first.toString().contains("pod-uid-1"));

        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        String retiredKey = UpstreamCircuitBreaker.buildKey("handler", first);
        for (int i = 0; i < UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD; i++) {
            breaker.recordFailure(retiredKey);
        }
        assertTrue(breaker.isBlocking(retiredKey));

        publish(List.of(instance("reused:8080", "{\"instanceId\":\"pod-uid-2\"}")));
        assertFalse(breaker.isBlocking(retiredKey));
    }

    private DiscoveryUpstreamData instance(final String url, final String props) {
        return DiscoveryUpstreamData.builder().protocol("http://").url(url).status(0).props(props).build();
    }

    private void publish(final List<DiscoveryUpstreamData> upstreams) {
        when(discoverySyncData.getUpstreamDataList()).thenReturn(upstreams);
        divideUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);
    }

}
