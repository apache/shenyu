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
import org.apache.shenyu.common.dto.BaseData;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.common.utils.InitialSyncApplication;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Channel;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Delivery;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Mutation;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Outcome;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Signal;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;
import java.util.zip.ZipEntry;
import java.util.zip.ZipInputStream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.fail;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

class ConfigLifecycleCollectorTest {

    private final ConfigLifecycleEvidence store = new ConfigLifecycleEvidence();

    private final ConfigLifecycleCollector collector = new ConfigLifecycleCollector(store, new DiagnosticRedactor());

    private final BaseDataCache cache = BaseDataCache.getInstance();

    @AfterEach
    void clear() {
        cache.removeSelectDataByPluginName("lifecycle-test");
        store.close();
    }

    @Test
    void failureAfterCacheWriteIsVisibleInRedactedArchive() throws IOException {
        SelectorData row = selector();
        PluginDataHandler handler = mock(PluginDataHandler.class);
        when(handler.pluginNamed()).thenReturn(row.getPluginName());
        doThrow(new IllegalArgumentException("sensitive-value")).when(handler).handlerSelector(row);
        ShenyuConfig config = new ShenyuConfig();
        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(handler), null,
                config.getSelectorMatchCache(), config.getRuleMatchCache(), store);
        Channel channel = store.channel(true);
        channel.signal(Signal.OPEN, 0);
        try (Delivery delivery = channel.begin(ConfigGroupEnum.SELECTOR, DataEventTypeEnum.UPDATE, false)) {
            subscriber.onSelectorSubscribe(row);
            delivery.application(CompletableFuture.completedFuture(false), false);
        }
        assertEquals(row, cache.obtainSelectorData(row.getPluginName()).get(0));
        DiagnosticProperties properties = new DiagnosticProperties();
        DiagnosticBundleService service = new DiagnosticBundleService(List.of(collector), properties, new DiagnosticBundleWriter(properties));
        try (ZipInputStream zip = new ZipInputStream(new ByteArrayInputStream(service.bundle()))) {
            ZipEntry entry;
            while (Objects.nonNull(entry = zip.getNextEntry())) {
                String body = new String(zip.readAllBytes(), StandardCharsets.UTF_8);
                assertFalse(body.contains("sensitive-value"));
                if ("sections/config-lifecycle.json".equals(entry.getName())) {
                    JsonObject root = JsonParser.parseString(body).getAsJsonObject();
                    JsonObject failure = root.getAsJsonObject("subscriber").getAsJsonArray("recentRejections").get(0).getAsJsonObject();
                    assertEquals("WRITTEN", failure.get("cached").getAsString());
                    assertEquals("HANDLER_ERROR", failure.get("reason").getAsString());
                    assertEquals(group(root).get("eventId"), failure.get("eventId"));
                    assertEquals("UNSUPPORTED", root.getAsJsonObject("stages").getAsJsonObject("active").get("state").getAsString());
                    assertEquals("FAILED", group(root).get("completion").getAsString());
                    return;
                }
            }
            fail("Lifecycle section missing");
        }
    }

    @Test
    void digestIgnoresLocalIdsAndRejectsIncompleteReads() {
        SelectorData data = selector();
        cache.cacheSelectData(data);
        String initial = digest();
        data.setId("renumbered");
        assertEquals(initial, digest());
        data.setContinued(false);
        assertNotEquals(initial, digest());
        store.writing(true);
        store.writing(true);
        store.writing(false);
        DiagnosticSection partial = collect();
        assertEquals(SectionStatus.TRUNCATED, partial.getStatus());
        assertFalse(new String(partial.getContent(), StandardCharsets.UTF_8).contains("aggregateDigest"));
        store.writing(false);
        assertEquals(SectionStatus.OK, collect().getStatus());
    }

    @Test
    void deferredCompletionCannotReplaceCurrentApplication() {
        Channel channel = store.channel(true);
        channel.signal(Signal.OPEN, 0);
        CompletableFuture<Boolean> pending = new CompletableFuture<>();
        deliver(channel, pending, false);
        deliver(channel, pending, true);
        assertEquals("PENDING_SHARED", group(json()).get("delivery").getAsString());
        assertEquals(1, pending.getNumberOfDependents());
        deliver(channel, CompletableFuture.completedFuture(true), false);
        pending.complete(false);
        assertEquals("SUCCEEDED", group(json()).get("completion").getAsString());
        channel.signal(Signal.DISCONNECTED, 0);
        channel.signal(Signal.OPEN, 0);
        assertEquals(0, json().getAsJsonArray("receipts").get(0).getAsJsonObject().getAsJsonArray("groups").size());
        assertEquals("STALE", json().getAsJsonArray("receipts").get(1).getAsJsonObject()
                .getAsJsonArray("groups").get(0).getAsJsonObject().get("freshness").getAsString());
    }

    @Test
    void httpRuleCompletionDistinguishesFailureFromCursorMovement() {
        Channel channel = store.channel(false);
        for (boolean success : List.of(false, true)) {
            CompletableFuture<Boolean> result = new CompletableFuture<>();
            try (Delivery delivery = channel.begin(ConfigGroupEnum.RULE, null, true)) {
                delivery.signal(Signal.REFRESH, 0);
                delivery.signal(Signal.PENDING, 0);
                delivery.application(result, false);
            }
            assertEquals("PENDING", group(json()).get("decision").getAsString());
            assertFalse(group(json()).get("cursorAdvanced").getAsBoolean());
            result.complete(success);
            JsonObject snapshot = group(json());
            assertEquals(success ? "UPDATED" : "FAILED", snapshot.get("decision").getAsString());
            assertEquals(success, snapshot.get("cursorAdvanced").getAsBoolean());
            assertEquals("REFRESH", snapshot.getAsJsonObject("lastFailure").get("phase").getAsString());
            assertFalse(snapshot.getAsJsonObject("lastFailure").get("cursorAdvanced").getAsBoolean());
            assertEquals(success, snapshot.has("lastSuccess"));
        }
    }

    @Test
    void newHttpPollKeepsItsDecisionWhenPreviousRuleApplicationFails() {
        Channel channel = store.channel(false);
        CompletableFuture<Boolean> result = new CompletableFuture<>();
        try (Delivery delivery = channel.begin(ConfigGroupEnum.RULE, null, true)) {
            delivery.signal(Signal.PENDING, 0);
            delivery.application(result, false);
        }
        final long original = group(json()).get("eventId").getAsLong();
        try (Delivery delivery = channel.begin(ConfigGroupEnum.RULE, null, true)) {
            delivery.signal(Signal.IN_FLIGHT, 0);
        }
        result.completeExceptionally(new IllegalStateException("sensitive-value"));
        JsonObject latest = group(json());
        assertEquals("IN_FLIGHT", latest.get("decision").getAsString());
        assertFalse(latest.get("cursorAdvanced").getAsBoolean());
        assertNotEquals(original, latest.get("eventId").getAsLong());
        assertEquals(original, latest.getAsJsonObject("lastFailure").get("eventId").getAsLong());
        assertFalse(latest.toString().contains("sensitive-value"));
    }

    @Test
    void deferredRuleCleanupCountsOnlyTheOriginalRow() {
        PluginDataHandler handler = mock(PluginDataHandler.class);
        when(handler.pluginNamed()).thenReturn("lifecycle-test");
        ShenyuConfig config = new ShenyuConfig();
        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(handler), null,
                config.getSelectorMatchCache(), config.getRuleMatchCache(), store);
        RuleData original = RuleData.builder().id("rule").selectorId("deferred").pluginName("lifecycle-test").namespaceId("ns").sort(1).build();
        RuleData replacement = RuleData.builder().id("rule").selectorId("deferred").pluginName("lifecycle-test").namespaceId("ns").sort(2).build();
        CompletableFuture<Void> first = new CompletableFuture<>();
        CompletableFuture<Void> second = new CompletableFuture<>();
        doAnswer(invocation -> {
            InitialSyncApplication.register(first);
            return null;
        }).when(handler).removeRule(original);
        doAnswer(invocation -> {
            InitialSyncApplication.register(second);
            return null;
        }).when(handler).removeRule(replacement);
        cache.cacheRuleData(original);
        try {
            CompletableFuture<Void> old = InitialSyncApplication.observe(() -> subscriber.applyRuleDataSnapshot("ns", List.of()));
            cache.cacheRuleData(replacement);
            first.complete(null);
            assertTrue(old.isDone());
            assertEquals(List.of(replacement), cache.obtainRuleData("deferred"));
            assertEquals(0, counts("RULE").get("batchRemoved").getAsInt());
            CompletableFuture<Void> latest = InitialSyncApplication.observe(() -> subscriber.applyRuleDataSnapshot("ns", List.of()));
            assertFalse(latest.isDone());
            second.complete(null);
            latest.join();
            assertFalse(cache.getRuleMap().containsKey("deferred"));
            assertEquals(1, counts("RULE").get("batchRemoved").getAsInt());
        } finally {
            cache.removeRuleDataBySelectorId("deferred");
        }
    }

    @Test
    void unchangedHttpResponseDoesNotErasePreviousFailure() {
        Channel channel = store.channel(false);
        try (Delivery delivery = channel.begin(ConfigGroupEnum.RULE, null, true)) {
            delivery.signal(Signal.ADVANCED, 0);
            delivery.signal(Signal.FAILED, 0);
        }
        try (Delivery delivery = channel.begin(ConfigGroupEnum.RULE, null, true)) {
            delivery.signal(Signal.UNCHANGED, 0);
        }
        JsonObject group = group(json());
        assertEquals("UNCHANGED", group.get("decision").getAsString());
        assertFalse(group.get("cursorAdvanced").getAsBoolean());
        assertTrue(group.getAsJsonObject("lastFailure").get("cursorAdvanced").getAsBoolean());
    }

    @Test
    void bootIdentityAndBudgets() {
        String id = json().get("diagnosticsBootId").getAsString();
        assertEquals(id, json().get("diagnosticsBootId").getAsString());
        assertNotEquals("******", id);
        try (ConfigLifecycleEvidence next = new ConfigLifecycleEvidence()) {
            assertNotEquals(id, next.snapshot().get("diagnosticsBootId"));
        }
        DiagnosticBudget budget = new DiagnosticBudget(2000, 10000);
        budget.cancel();
        assertEquals(SectionStatus.SKIPPED, collector.collect(budget).getStatus());
        assertEquals(SectionStatus.SKIPPED, collector.collect(new DiagnosticBudget(2000, 1)).getStatus());
    }

    @Test
    void unsupportedRowsCannotContaminateRuleDelivery() {
        try (Delivery delivery = store.channel(false).begin(ConfigGroupEnum.RULE, null, true)) {
            store.row(new BaseData(), false, Mutation.WRITTEN, Outcome.FAILED);
            delivery.signal(Signal.UPDATED, 0);
        }
        JsonObject snapshot = json();
        JsonObject subscriber = snapshot.getAsJsonObject("subscriber");
        assertEquals(0, counts("RULE").get("failed").getAsInt());
        assertEquals(0, subscriber.getAsJsonArray("recentRejections").size());
        assertFalse(group(snapshot).has("subscriber"));
    }

    @Test
    void subscriberKindsFollowPluginSelectorRuleOrder() {
        var kinds = json().getAsJsonObject("subscriber").getAsJsonArray("kinds");
        assertEquals("PLUGIN", kinds.get(0).getAsJsonObject().get("kind").getAsString());
        assertEquals("SELECTOR", kinds.get(1).getAsJsonObject().get("kind").getAsString());
        assertEquals("RULE", kinds.get(2).getAsJsonObject().get("kind").getAsString());
    }

    @Test
    void rejectionHistoryRotatesWithoutRetainingRawInput() {
        SelectorData data = selector();
        for (int i = 0; i < 19; i++) {
            store.row(data, false, Mutation.WRITTEN, Outcome.FAILED);
        }
        JsonObject subscriber = json().getAsJsonObject("subscriber");
        assertEquals(16, subscriber.getAsJsonArray("recentRejections").size());
        assertEquals(3, subscriber.get("rejectionsDropped").getAsInt());
        assertFalse(subscriber.toString().contains(data.getId()));
        assertEquals(SectionStatus.OK, collect().getStatus());
    }

    @Test
    void observerLimitDoesNotCancelOrRetainExtraWork() {
        Channel channel = store.channel(true);
        channel.signal(Signal.OPEN, 0);
        CompletableFuture<Boolean> pending = new CompletableFuture<>();
        for (int i = 0; i < 65; i++) {
            deliver(channel, pending, false);
        }
        assertEquals(64, pending.getNumberOfDependents());
        assertEquals("OBSERVER_LIMIT", group(json()).get("reason").getAsString());
        assertEquals(SectionStatus.TRUNCATED, collect().getStatus());
        store.close();
        assertFalse(pending.isCancelled());
        pending.complete(true);
        assertEquals(64, store.observers().availablePermits());
    }

    @Test
    void recorderFailureDoesNotPreventCachePublication() {
        ConfigLifecycleRecorder broken = mock(ConfigLifecycleRecorder.class);
        SelectorData row = selector();
        doThrow(new IllegalArgumentException()).when(broken).writing(true);
        doThrow(new IllegalArgumentException()).when(broken).writing(false);
        doThrow(new IllegalArgumentException()).when(broken).row(row, false, Mutation.WRITTEN, Outcome.NO_HANDLER);
        ShenyuConfig config = new ShenyuConfig();
        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(), null,
                config.getSelectorMatchCache(), config.getRuleMatchCache(), broken);
        subscriber.onSelectorSubscribe(row);
        assertEquals(row, cache.obtainSelectorData(row.getPluginName()).get(0));
    }

    @Test
    void independentRevisionsSurviveRedactionInVersionedSourceFixture() throws IOException {
        Map<String, Object> fixture = store.snapshot();
        fixture.put("stages", Map.of("received", Map.of("revision", 128, "observedAtEpochMs", 1100),
                "prepared", Map.of("revision", 128, "state", "REJECTED", "reason", "INVALID_HANDLE", "ref", "opaque-rule", "observedAtEpochMs", 1110),
                "active", Map.of("revision", 127, "observedAtEpochMs", 1000)));
        ConfigLifecycleEvidence versioned = mock(ConfigLifecycleEvidence.class);
        when(versioned.snapshot()).thenReturn(fixture);
        ConfigLifecycleCollector versionedCollector = new ConfigLifecycleCollector(versioned, new DiagnosticRedactor());
        DiagnosticSection section = versionedCollector.collect(new DiagnosticBudget(5000, 524288));
        String encoded = archive(section, new DiagnosticProperties()).get("sections/config-lifecycle.json");
        JsonObject stages = JsonParser.parseString(encoded).getAsJsonObject().getAsJsonObject("stages");
        assertEquals(128, stages.getAsJsonObject("received").get("revision").getAsInt());
        assertEquals("INVALID_HANDLE", stages.getAsJsonObject("prepared").get("reason").getAsString());
        assertEquals(1110, stages.getAsJsonObject("prepared").get("observedAtEpochMs").getAsInt());
        assertEquals("opaque-rule", stages.getAsJsonObject("prepared").get("ref").getAsString());
        assertEquals(127, stages.getAsJsonObject("active").get("revision").getAsInt());
        assertFalse(json().getAsJsonObject("stages").getAsJsonObject("active").has("revision"));
    }

    @Test
    void disconnectFreezesAttemptEvenWhenCollectedAfterDeadline() {
        Channel source = store.channel(true);
        source.signal(Signal.OPEN, 0);
        source.signal(Signal.PENDING, 0);
        source.signal(Signal.DISCONNECTED, 0);
        Object generation = ReflectionTestUtils.getField(ReflectionTestUtils.getField(source, "generations"), "active");
        ReflectionTestUtils.setField(generation, "attempt", System.nanoTime() - TimeUnit.SECONDS.toNanos(61));
        assertEquals("DISCONNECTED", receipt(0).getAsJsonObject("initialSync").get("reason").getAsString());
        source.signal(Signal.OPEN, 0);
        source.signal(Signal.COMPLETE, 0);
        source.signal(Signal.DISCONNECTED, 0);
        assertEquals("COMPLETE", receipt(0).getAsJsonObject("initialSync").get("state").getAsString());
        assertEquals("UNKNOWN", receipt(0).getAsJsonObject("currentConfirmation").get("state").getAsString());
        source.signal(Signal.OPEN, 0);
        assertEquals("SUPERSEDED", receipt(1).get("freshnessReason").getAsString());
    }

    @Test
    void missingHandlerDoesNotEvictFailuresAndSecondDeleteChangesNothing() {
        CommonPluginDataSubscriber subscriber = subscriber();
        SelectorData row = selector();
        store.row(row, false, Mutation.UNKNOWN, Outcome.FAILED);
        subscriber.onSelectorSubscribe(row);
        subscriber.unSelectorSubscribe(row);
        assertEquals("REMOVED", counts("SELECTOR").get("lastCached").getAsString());
        for (int i = 0; i < 17; i++) {
            subscriber.unSelectorSubscribe(row);
        }
        assertEquals("UNCHANGED", counts("SELECTOR").get("lastCached").getAsString());
        assertEquals(19, counts("SELECTOR").get("noHandler").getAsInt());
        JsonObject block = json().getAsJsonObject("subscriber");
        assertEquals(1, block.getAsJsonArray("recentRejections").size());
        assertEquals(0, block.get("rejectionsDropped").getAsInt());
    }

    @Test
    void recordsPublicationAndNullSnapshotRows() {
        CommonPluginDataSubscriber subscriber = subscriber();
        PluginData row = PluginData.builder().name("lifecycle-test").sort(1).enabled(true).build();
        try {
            subscriber.onSubscribe(row);
            assertEquals("WRITTEN", counts("PLUGIN").get("lastCached").getAsString());
            subscriber.applySelectorDataSnapshot("lifecycle-ns", java.util.Collections.singletonList(null));
            assertEquals(1, counts("SELECTOR").get("invalid").getAsInt());
        } finally {
            cache.removePluginData(row);
        }
    }

    @Test
    void unavailableCacheCountsAndCursorAreNotReportedAsZero() {
        cache.cacheSelectData(selector());
        store.writing(true);
        assertFalse(json().getAsJsonObject("cacheSummary").has("counts"));
        store.writing(false);
        try (Delivery delivery = store.channel(false).begin(ConfigGroupEnum.RULE, null, true)) {
            delivery.signal(Signal.FAILED, 0);
        }
        assertFalse(group(json()).has("cursorAdvanced"));
        assertTrue(group(json()).has("cursorReason"));
    }

    @Test
    void closedStoreIsInert() {
        store.close();
        final long old = store.stamp();
        store.writing(true);
        store.writing(false);
        store.cleared(ConfigGroupEnum.RULE);
        assertEquals(old, store.stamp());
        assertEquals(0, counts("RULE").get("clears").getAsInt());
    }

    @Test
    void decodeAndRefreshFailuresRetainTheirOwnPhases() {
        Channel source = store.channel(false);
        try (Delivery delivery = source.begin(ConfigGroupEnum.RULE, null, true)) {
            delivery.signal(Signal.DECODE, 0);
            delivery.signal(Signal.FAILED, 0);
        }
        assertEquals("DECODE", group(json()).get("phase").getAsString());
        assertEquals("PARSE_ERROR", group(json()).get("reason").getAsString());
        assertFalse(group(json()).get("cursorAdvanced").getAsBoolean());
        try (Delivery delivery = source.begin(ConfigGroupEnum.RULE, null, true)) {
            delivery.signal(Signal.REFRESH, 0);
            delivery.signal(Signal.ADVANCED, 0);
            delivery.signal(Signal.FAILED, 0);
        }
        JsonObject failure = group(json()).getAsJsonObject("lastFailure");
        assertEquals("REFRESH", failure.get("phase").getAsString());
        assertEquals("APPLICATION_FAILED", failure.get("reason").getAsString());
        assertTrue(failure.get("cursorAdvanced").getAsBoolean());
    }

    @Test
    void truncatedOutputPrioritizesFailuresAndManifestReflectsWriterCut() throws IOException {
        Channel source = store.channel(false);
        try (Delivery delivery = source.begin(ConfigGroupEnum.RULE, null, true)) {
            delivery.signal(Signal.REFRESH, 0);
            delivery.signal(Signal.FAILED, 0);
        }
        for (int i = 0; i < 16; i++) {
            store.row(selector(), false, Mutation.WRITTEN, Outcome.FAILED);
        }
        DiagnosticSection partial = collector.collect(new DiagnosticBudget(5000, 1500));
        assertEquals(SectionStatus.TRUNCATED, partial.getStatus());
        assertTrue(partial.getSizeBytes() <= 1500);
        JsonObject root = JsonParser.parseString(new String(partial.getContent(), StandardCharsets.UTF_8)).getAsJsonObject();
        assertTrue(group(root).has("lastFailure"));
        assertEquals(1, root.getAsJsonObject("subscriber").getAsJsonArray("recentRejections").size());
        DiagnosticProperties properties = new DiagnosticProperties();
        properties.setMaxTotalBytes(2000);
        Map<String, String> entries = archive(collect(), properties);
        JsonObject manifest = JsonParser.parseString(entries.get("manifest.json")).getAsJsonObject();
        JsonObject summary = manifest.getAsJsonArray("sections").get(0).getAsJsonObject();
        assertEquals("TRUNCATED", summary.get("status").getAsString());
        assertEquals(entries.get("sections/config-lifecycle.json").getBytes(StandardCharsets.UTF_8).length, summary.get("sizeBytes").getAsInt());
    }

    private Map<String, String> archive(final DiagnosticSection section, final DiagnosticProperties properties) throws IOException {
        DiagnosticManifest manifest = new DiagnosticManifest(1L, Map.of(), Map.of(), List.of(section));
        Map<String, String> entries = new LinkedHashMap<>();
        byte[] archive = new DiagnosticBundleWriter(properties).write(manifest);
        try (ZipInputStream zip = new ZipInputStream(new ByteArrayInputStream(archive))) {
            ZipEntry entry;
            while (Objects.nonNull(entry = zip.getNextEntry())) {
                entries.put(entry.getName(), new String(zip.readAllBytes(), StandardCharsets.UTF_8));
            }
        }
        return entries;
    }

    @Test
    void digestPreservesMatchingAndTiedOrderButOmitsAmbiguousParents() {
        SelectorData first = selector();
        SelectorData second = selector();
        second.setId("second");
        second.setName("second");
        String bucket = first.getPluginName();
        cache.getSelectorMap().put(bucket, List.of(first, second));
        final String original = digest();
        cache.getSelectorMap().put(bucket, List.of(second, first));
        assertNotEquals(original, digest());
        cache.getSelectorMap().put(bucket, List.of(first, second));
        first.setMatchMode(0);
        String and = digest();
        first.setMatchMode(1);
        assertNotEquals(and, digest());
        String beforeType = digest();
        first.setType(1);
        assertNotEquals(beforeType, digest());
        ConditionData left = new ConditionData();
        ConditionData right = new ConditionData();
        left.setParamValue("left");
        right.setParamValue("right");
        first.setConditionList(List.of(left, right));
        String ordered = digest();
        first.setConditionList(List.of(right, left));
        assertNotEquals(ordered, digest());
        second.setId(first.getId());
        JsonObject summary = json().getAsJsonObject("cacheSummary");
        assertFalse(summary.has("aggregateDigest"));
        assertEquals("AMBIGUOUS_PARENT", summary.get("reason").getAsString());
    }

    @Test
    void bucketIterationAndRenumberedMembershipDoNotChangeDigest() {
        SelectorData parent = selector();
        RuleData rule = RuleData.builder().id("rule-id").pluginName(parent.getPluginName()).selectorId(parent.getId()).sort(1).build();
        cache.cacheSelectData(parent);
        cache.cacheRuleData(rule);
        PluginData first = PluginData.builder().name("Aa").build();
        PluginData second = PluginData.builder().name("BB").build();
        try {
            cache.cachePluginData(first);
            cache.cachePluginData(second);
            final String original = digest();
            cache.removePluginData(first);
            cache.cachePluginData(first);
            cache.removeRuleData(rule);
            parent.setId("new-parent");
            rule.setSelectorId(parent.getId());
            rule.setId("new-rule");
            cache.cacheRuleData(rule);
            assertEquals(original, digest());
            parent.setHandle("x".repeat(4 * 1024 * 1024 + 1));
            JsonObject summary = json().getAsJsonObject("cacheSummary");
            assertEquals("INPUT_LIMIT", summary.get("reason").getAsString());
            assertFalse(summary.has("aggregateDigest"));
            assertTrue(summary.has("partialCounts"));
        } finally {
            cache.removeRuleData(rule);
            cache.removePluginData(first);
            cache.removePluginData(second);
        }
    }

    @Test
    void evictedSourceCannotPublishLateCompletion() {
        Channel first = store.channel(true);
        first.signal(Signal.OPEN, 0);
        CompletableFuture<Boolean> pending = new CompletableFuture<>();
        deliver(first, pending, false);
        final String ref = receipt(0).get("sourceRef").getAsString();
        for (int i = 0; i < 8; i++) {
            store.channel(true).signal(Signal.OPEN, 0);
        }
        pending.complete(false);
        assertEquals(8, json().getAsJsonArray("receipts").size());
        assertEquals(1, json().get("observationsLost").getAsLong());
        assertFalse(json().toString().contains("\"" + ref + "\""));
    }

    @Test
    void onlyLiveEvictionsMakeTheCurrentBundleIncomplete() {
        for (boolean websocket : List.of(true, false)) {
            Channel first = store.channel(websocket);
            if (websocket) {
                first.signal(Signal.OPEN, 0);
            }
            for (int i = 0; i < 8; i++) {
                store.channel(websocket);
            }
            assertEquals(1, json().get("omittedSources").getAsInt());
            assertEquals(SectionStatus.TRUNCATED, collect().getStatus());
            first.signal(Signal.DISCONNECTED, 0);
            first.signal(Signal.DISCONNECTED, 0);
            assertFalse(json().has("omittedSources"));
            assertEquals(SectionStatus.OK, collect().getStatus());
            if (websocket) {
                first.signal(Signal.OPEN, 0);
                assertEquals(SectionStatus.TRUNCATED, collect().getStatus());
                first.signal(Signal.DISCONNECTED, 0);
            }
        }
        assertEquals(2, json().get("observationsLost").getAsLong());
    }

    @Test
    void retainedSubscriberDetachesRecorderOnContextShutdown() {
        CommonPluginDataSubscriber retained = subscriber();
        retained.destroy();
        assertEquals(ConfigLifecycleRecorder.NONE, retained.recorder());
        retained.onSelectorSubscribe(selector());
        assertEquals(1, cache.obtainSelectorData("lifecycle-test").size());
        assertEquals(0, counts("SELECTOR").get("noHandler").getAsInt());
    }

    @Test
    void disconnectedFailureCannotBecomeSuccessInAnotherGeneration() {
        Channel source = store.channel(true);
        source.signal(Signal.OPEN, 0);
        source.signal(Signal.PENDING, 0);
        source.signal(Signal.STRUCTURED, 1);
        source.signal(Signal.OUT_OF_SEQUENCE, 3);
        source.signal(Signal.DISCONNECTED, 0);
        source.signal(Signal.COMPLETE, 0);
        source.signal(Signal.OPEN, 1);
        assertEquals("OUT_OF_SEQUENCE", receipt(1).getAsJsonObject("initialSync").get("reason").getAsString());
        assertEquals("FAILED", receipt(1).getAsJsonObject("initialSync").get("state").getAsString());
        assertEquals(1, receipt(0).get("consecutiveFailures").getAsInt());
        assertEquals("UNKNOWN", receipt(0).getAsJsonObject("currentConfirmation").get("state").getAsString());
        source.signal(Signal.PENDING, 0);
        source.signal(Signal.FRAMED, 0);
        source.signal(Signal.COMPLETE, 0);
        assertEquals("OBSERVED", receipt(0).getAsJsonObject("currentConfirmation").get("state").getAsString());
    }

    @Test
    void pendingWithoutMoreFramesExpiresOnlyAfterDeadline() {
        Channel source = store.channel(true);
        source.signal(Signal.OPEN, 0);
        source.signal(Signal.PENDING, 0);
        assertEquals("PENDING", receipt(0).getAsJsonObject("initialSync").get("state").getAsString());
        Object generation = ReflectionTestUtils.getField(ReflectionTestUtils.getField(source, "generations"), "active");
        ReflectionTestUtils.setField(generation, "attempt", System.nanoTime() - TimeUnit.SECONDS.toNanos(61));
        assertEquals("INITIAL_SYNC_TIMEOUT", receipt(0).getAsJsonObject("initialSync").get("reason").getAsString());
        source.signal(Signal.DISCONNECTED, 0);
        assertEquals("INITIAL_SYNC_TIMEOUT", receipt(0).getAsJsonObject("initialSync").get("reason").getAsString());
    }

    @Test
    void independentPollersAndCredentialGroupsExposeOnlyDeliveryEvidence() throws IOException {
        Channel first = store.channel(false);
        Channel second = store.channel(false);
        try (Delivery delivery = first.begin(ConfigGroupEnum.APP_AUTH, null, true)) {
            delivery.signal(Signal.SOURCE_TIME, 20);
            delivery.signal(Signal.ADVANCED, 0);
            delivery.signal(Signal.UPDATED, 0);
        }
        try (Delivery delivery = second.begin(ConfigGroupEnum.APP_AUTH, null, true)) {
            delivery.signal(Signal.SOURCE_TIME, 10);
            delivery.signal(Signal.UNCHANGED, 0);
        }
        JsonObject original = group(json());
        first.signal(Signal.TRANSPORT_ERROR, 0);
        second.signal(Signal.PARSE_ERROR, 0);
        assertEquals(original.get("eventId"), group(json()).get("eventId"));
        assertNotEquals(receipt(0).get("sourceRef"), receipt(1).get("sourceRef"));
        assertEquals(20, group(json()).get("lastModifyTime").getAsInt());
        assertEquals(10, receipt(1).getAsJsonArray("groups").get(0).getAsJsonObject().get("lastModifyTime").getAsInt());
        try (Delivery delivery = second.begin(ConfigGroupEnum.AI_PROXY_API_KEY, null, true)) {
            delivery.signal(Signal.ADVANCED, 0);
            delivery.signal(Signal.UPDATED, 0);
        }
        for (String entry : archive(collect(), new DiagnosticProperties()).values()) {
            assertFalse(entry.contains("md5"));
            assertFalse(entry.contains("fingerprint"));
            assertFalse(entry.contains("payload"));
        }
    }

    @Test
    void snapshotWithFailedCleanupRetainsTheRowAndReportsOneFailure() {
        SelectorData row = selector();
        cache.cacheSelectData(row);
        PluginDataHandler handler = mock(PluginDataHandler.class);
        when(handler.pluginNamed()).thenReturn(row.getPluginName());
        doThrow(new IllegalStateException("do-not-export")).when(handler).removeSelector(row);
        ShenyuConfig config = new ShenyuConfig();
        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(handler), event -> { },
                config.getSelectorMatchCache(), config.getRuleMatchCache(), store);
        subscriber.applySelectorDataSnapshot(row.getNamespaceId(), List.of());
        assertEquals(List.of(row), cache.obtainSelectorData(row.getPluginName()));
        assertEquals(1, counts("SELECTOR").get("failed").getAsInt());
        assertEquals(0, counts("SELECTOR").get("batchRemoved").getAsInt());
        assertFalse(json().toString().contains("do-not-export"));
        subscriber.refreshSelectorDataSelf(List.of(row));
        assertEquals(1, counts("SELECTOR").get("clears").getAsInt());
        assertEquals(1, counts("SELECTOR").get("failed").getAsInt());
    }

    @Test
    void overlappingWritersSuppressDigestUntilBothHaveExited() throws Exception {
        var executor = Executors.newFixedThreadPool(2);
        CountDownLatch started = new CountDownLatch(2);
        CountDownLatch releaseFirst = new CountDownLatch(1);
        CountDownLatch releaseSecond = new CountDownLatch(1);
        try {
            final var first = executor.submit(() -> holdWrite(started, releaseFirst));
            final var second = executor.submit(() -> holdWrite(started, releaseSecond));
            assertTrue(started.await(5, TimeUnit.SECONDS));
            assertFalse(json().getAsJsonObject("cacheSummary").has("aggregateDigest"));
            releaseFirst.countDown();
            assertTrue(first.get(5, TimeUnit.SECONDS));
            assertEquals(SectionStatus.TRUNCATED, collect().getStatus());
            releaseSecond.countDown();
            assertTrue(second.get(5, TimeUnit.SECONDS));
            assertTrue(json().getAsJsonObject("cacheSummary").has("aggregateDigest"));
        } finally {
            releaseFirst.countDown();
            releaseSecond.countDown();
            executor.shutdownNow();
        }
    }

    private boolean holdWrite(final CountDownLatch started, final CountDownLatch release) throws InterruptedException {
        store.writing(true);
        try {
            started.countDown();
            return release.await(10, TimeUnit.SECONDS);
        } finally {
            store.writing(false);
        }
    }

    @Test
    void cancellationDuringProjectionReleasesCollector() {
        DiagnosticBudget budget = new DiagnosticBudget(5000, 524288);
        SelectorData row = mock(SelectorData.class);
        when(row.getPluginName()).thenReturn("lifecycle-test");
        when(row.getId()).thenReturn("id");
        when(row.getName()).thenAnswer(invocation -> {
            budget.cancel();
            return "cancelled";
        });
        cache.getSelectorMap().put("lifecycle-test", List.of(row));
        assertEquals(SectionStatus.SKIPPED, collector.collect(budget).getStatus());
        assertTrue(budget.isCancelled());
        cache.removeSelectDataByPluginName("lifecycle-test");
        assertEquals(SectionStatus.OK, collect().getStatus());
    }

    @Test
    void reconnectDuringReadDoesNotDuplicateTheGeneration() {
        LifecycleChannel channel = (LifecycleChannel) store.channel(true);
        channel.signal(Signal.OPEN, 0);
        channel.signal(Signal.COMPLETE, 0);
        List<Map<String, Object>> rows = new ArrayList<>() {
            @Override
            public boolean add(final Map<String, Object> row) {
                if (isEmpty()) {
                    channel.signal(Signal.DISCONNECTED, 0);
                    channel.signal(Signal.OPEN, 0);
                }
                return super.add(row);
            }
        };
        channel.append(rows);
        assertEquals(1, rows.size());
        assertEquals(1L, rows.get(0).get("generation"));
        assertEquals(2, receipt(0).get("generation").getAsInt());
        assertEquals(1, receipt(1).get("generation").getAsInt());
    }

    @Test
    void invalidationEndsPendingAttemptAndRevokesOnlyCurrentConfirmationAfterSuccess() {
        Channel source = store.channel(true);
        source.signal(Signal.OPEN, 0);
        source.signal(Signal.PENDING, 0);
        source.signal(Signal.PARSE_ERROR, 0);
        source.signal(Signal.INVALIDATED, 0);
        assertEquals("FAILED", receipt(0).getAsJsonObject("initialSync").get("state").getAsString());
        assertEquals("PARSE_ERROR", receipt(0).get("lastError").getAsString());
        source.signal(Signal.DISCONNECTED, 0);
        source.signal(Signal.OPEN, 0);
        source.signal(Signal.PENDING, 0);
        source.signal(Signal.COMPLETE, 0);
        source.signal(Signal.INVALIDATED, 0);
        assertEquals("COMPLETE", receipt(0).getAsJsonObject("initialSync").get("state").getAsString());
        assertEquals("UNKNOWN", receipt(0).getAsJsonObject("currentConfirmation").get("state").getAsString());
        assertEquals("INVALIDATED", receipt(0).getAsJsonObject("currentConfirmation").get("reason").getAsString());
        assertEquals("FAILED", receipt(1).getAsJsonObject("initialSync").get("state").getAsString());
    }

    @Test
    void snapshotCleanupReportsOnlyActualRemovalsAndCountsCallbacksOnce() {
        SelectorData parent = selector();
        RuleData rule = RuleData.builder().id("rule").selectorId(parent.getId()).pluginName(parent.getPluginName())
                .namespaceId(parent.getNamespaceId()).sort(1).build();
        CommonPluginDataSubscriber subscriber = subscriber();
        cache.cacheSelectData(parent);
        cache.cacheRuleData(rule);
        try {
            Channel source = store.channel(false);
            try (Delivery delivery = source.begin(ConfigGroupEnum.RULE, null, true)) {
                subscriber.applyRuleDataSnapshot(rule.getNamespaceId(), List.of());
                delivery.signal(Signal.UPDATED, 0);
            }
            try (Delivery delivery = source.begin(ConfigGroupEnum.SELECTOR, null, true)) {
                subscriber.applySelectorDataSnapshot(parent.getNamespaceId(), List.of());
                delivery.signal(Signal.UPDATED, 0);
            }
            assertFalse(cache.getRuleMap().containsKey(parent.getId()));
            assertFalse(cache.getSelectorMap().containsKey(parent.getPluginName()));
            var groups = receipt(0).getAsJsonArray("groups");
            assertEquals(2, groups.size());
            for (var item : groups) {
                JsonObject row = item.getAsJsonObject().getAsJsonObject("subscriber");
                assertEquals(1, row.get("removed").getAsInt());
                assertEquals(1, row.get("noHandler").getAsInt());
                assertFalse(row.has("unknown"));
            }
            assertEquals(1, counts("RULE").get("batchRemoved").getAsInt());
            assertEquals(1, counts("SELECTOR").get("batchRemoved").getAsInt());
            assertEquals("REMOVED", counts("RULE").get("lastCached").getAsString());
            assertEquals("REMOVED", counts("SELECTOR").get("lastCached").getAsString());
        } finally {
            cache.removeRuleData(rule);
        }
    }

    @Test
    void cleanupDoesNotClaimARowRemovedBeforeTheBatchWrite() {
        SelectorData row = selector();
        cache.cacheSelectData(row);
        PluginDataHandler handler = mock(PluginDataHandler.class);
        when(handler.pluginNamed()).thenReturn(row.getPluginName());
        org.mockito.Mockito.doAnswer(invocation -> {
            cache.removeSelectData(row);
            return null;
        }).when(handler).removeSelector(row);
        ShenyuConfig config = new ShenyuConfig();
        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(handler), event -> { },
                config.getSelectorMatchCache(), config.getRuleMatchCache(), store);
        try (Delivery delivery = store.channel(false).begin(ConfigGroupEnum.SELECTOR, null, true)) {
            subscriber.applySelectorDataSnapshot(row.getNamespaceId(), List.of());
            delivery.signal(Signal.UPDATED, 0);
        }
        assertEquals(1, counts("SELECTOR").get("returned").getAsInt());
        assertEquals(0, counts("SELECTOR").get("batchRemoved").getAsInt());
        assertFalse(group(json()).getAsJsonObject("subscriber").has("removed"));
    }

    @Test
    void pluginRetryDoesNotAdvanceCursorEvenOnAnException() {
        Channel channel = store.channel(false);
        try (Delivery delivery = channel.begin(ConfigGroupEnum.PLUGIN, null, true)) {
            delivery.signal(Signal.REFRESH, 0);
            delivery.signal(Signal.RETRY, 0);
            delivery.signal(Signal.RETRIED_ROW, 0);
            delivery.signal(Signal.RETRY_REJECTED, 0);
            delivery.signal(Signal.UPDATED, 0);
        }
        JsonObject retry = group(json());
        assertEquals(1, retry.get("retriedRows").getAsInt());
        assertEquals(1, retry.get("retryRejectedRows").getAsInt());
        assertFalse(retry.get("cursorAdvanced").getAsBoolean());
        assertEquals("UPDATED", retry.get("decision").getAsString());
        try (Delivery delivery = channel.begin(ConfigGroupEnum.PLUGIN, null, true)) {
            delivery.signal(Signal.REFRESH, 0);
            delivery.signal(Signal.RETRY, 0);
            delivery.signal(Signal.RETRIED_ROW, 0);
            delivery.signal(Signal.FAILED, 0);
        }
        JsonObject failed = group(json());
        assertFalse(failed.get("cursorAdvanced").getAsBoolean());
        assertEquals("FAILED", failed.get("decision").getAsString());
        assertEquals("REFRESH", failed.get("phase").getAsString());
        assertEquals(0, failed.get("retryRejectedRows").getAsInt());
    }

    @Test
    void cacheFailureBeforeHandlerIsCorrelatedWithDelivery() {
        Channel source = store.channel(true);
        source.signal(Signal.OPEN, 0);
        try (Delivery delivery = source.begin(ConfigGroupEnum.RULE, DataEventTypeEnum.UPDATE, false)) {
            subscriber().onRuleSubscribe(RuleData.builder().id("secret-rule").pluginName("divide").sort(1).build());
            delivery.signal(Signal.FAILED, 0);
        }
        JsonObject root = json();
        JsonObject rejection = root.getAsJsonObject("subscriber").getAsJsonArray("recentRejections").get(0).getAsJsonObject();
        assertEquals("CACHE_ERROR", rejection.get("reason").getAsString());
        assertEquals("UNKNOWN", rejection.get("cached").getAsString());
        assertEquals(group(root).get("eventId"), rejection.get("eventId"));
        assertEquals(1, group(root).getAsJsonObject("subscriber").get("cacheErrors").getAsInt());
        assertEquals(1, counts("RULE").get("cacheErrors").getAsInt());
        assertEquals(1, counts("RULE").get("failed").getAsInt());
        assertEquals(1, group(root).getAsJsonObject("subscriber").get("failed").getAsInt());
        assertEquals(1, root.getAsJsonObject("subscriber").getAsJsonArray("recentRejections").size());
        assertFalse(root.toString().contains("secret-rule"));
    }

    @Test
    void batchCacheExceptionPropagatesWithoutInventingARejectedRow() {
        CommonPluginDataSubscriber subscriber = subscriber();
        RuleData orphan = RuleData.builder().id("secret-rule").pluginName("divide").sort(1).build();
        try (Delivery delivery = store.channel(false).begin(ConfigGroupEnum.RULE, null, true)) {
            assertThrows(NullPointerException.class, () -> subscriber.onRuleRefresh(List.of(orphan)));
            delivery.signal(Signal.FAILED, 0);
        }
        assertEquals(1, counts("RULE").get("batchCacheErrors").getAsInt());
        assertEquals(0, counts("RULE").get("failed").getAsInt());
        assertEquals(1, group(json()).getAsJsonObject("subscriber").get("batchCacheErrors").getAsInt());
        assertEquals(0, json().getAsJsonObject("subscriber").getAsJsonArray("recentRejections").size());
    }

    @Test
    void pollerOutcomesAreIndependentAndScopedToOneDelivery() {
        Channel first = store.channel(false);
        Channel second = store.channel(false);
        try (Delivery delivery = first.begin(ConfigGroupEnum.SELECTOR, null, true)) {
            store.cleared(ConfigGroupEnum.SELECTOR);
            store.row(selector(), false, Mutation.WRITTEN, Outcome.RETURNED);
            delivery.signal(Signal.UPDATED, 0);
        }
        try (Delivery delivery = second.begin(ConfigGroupEnum.SELECTOR, null, true)) {
            subscriber().onSelectorSubscribe(selector());
            delivery.signal(Signal.UPDATED, 0);
        }
        JsonObject a = group(json()).getAsJsonObject("subscriber");
        JsonObject b = receipt(1).getAsJsonArray("groups").get(0).getAsJsonObject().getAsJsonObject("subscriber");
        assertEquals(1, a.get("returned").getAsInt());
        assertEquals(1, a.get("clears").getAsInt());
        assertEquals(1, b.get("noHandler").getAsInt());
        assertEquals(1, b.get("written").getAsInt());
        assertFalse(b.has("returned"));
        try (Delivery delivery = first.begin(ConfigGroupEnum.SELECTOR, null, true)) {
            delivery.signal(Signal.UNCHANGED, 0);
        }
        assertFalse(group(json()).has("subscriber"));
        assertEquals(a, group(json()).getAsJsonObject("lastSuccess").get("subscriber"));
    }

    @Test
    void foreignSubscriberDoesNotAttributeRowsToEitherContext() {
        try (ConfigLifecycleEvidence foreign = new ConfigLifecycleEvidence()) {
            try (Delivery delivery = store.channel(false).begin(ConfigGroupEnum.SELECTOR, null, true)) {
                foreign.cleared(ConfigGroupEnum.SELECTOR);
                foreign.row(selector(), false, Mutation.WRITTEN, Outcome.FAILED);
                delivery.signal(Signal.UPDATED, 0);
            }
            assertEquals("CONTEXT_MISMATCH", group(json()).getAsJsonObject("subscriber").get("reason").getAsString());
            assertEquals(0, counts("SELECTOR").get("failed").getAsInt());
            assertEquals(List.of(), ((Map<?, ?>) foreign.snapshot().get("subscriber")).get("recentRejections"));
            foreign.row(selector(), false, Mutation.WRITTEN, Outcome.FAILED);
            assertFalse(((List<?>) ((Map<?, ?>) foreign.snapshot().get("subscriber")).get("recentRejections")).isEmpty());
        }
    }

    @Test
    void tightBudgetRetainsSourceFailuresWithoutAnyGroup() {
        Channel source = store.channel(true);
        source.signal(Signal.OPEN, 0);
        source.signal(Signal.PENDING, 0);
        source.signal(Signal.OUT_OF_SEQUENCE, 0);
        assertCompactFailure("OUT_OF_SEQUENCE");
        source.signal(Signal.OPEN, 0);
        source.signal(Signal.PARSE_ERROR, 0);
        assertCompactFailure("PARSE_ERROR");
        source.signal(Signal.TRANSPORT_ERROR, 0);
        assertCompactFailure("TRANSPORT_ERROR");
    }

    private void assertCompactFailure(final String reason) {
        DiagnosticSection section = collector.collect(new DiagnosticBudget(5000, 1250));
        assertEquals(SectionStatus.TRUNCATED, section.getStatus());
        assertTrue(section.getSizeBytes() <= 1250);
        String content = new String(section.getContent(), StandardCharsets.UTF_8);
        assertTrue(content.contains(reason), content);
        assertTrue(content.contains("sourceRef"));
    }

    @Test
    void observerLossDoesNotPermanentlyTruncateSubsequentResults() {
        Channel channel = store.channel(true);
        channel.signal(Signal.OPEN, 0);
        CompletableFuture<Boolean> pending = new CompletableFuture<>();
        for (int i = 0; i < 65; i++) {
            deliver(channel, pending, false);
        }
        pending.complete(true);
        assertEquals(SectionStatus.TRUNCATED, collect().getStatus());
        deliver(channel, CompletableFuture.completedFuture(true), false);
        assertEquals(SectionStatus.OK, collect().getStatus());
        channel.signal(Signal.OPEN, 0);
        assertEquals(SectionStatus.OK, collect().getStatus());
        assertEquals(1, json().get("observationsLost").getAsLong());
    }

    @Test
    void customPluginReferenceIsDistinctFromObjectAndScopedToNamespaceAndBoot() {
        SelectorData data = selector();
        store.row(data, false, Mutation.WRITTEN, Outcome.FAILED);
        data.setId("second-object");
        store.row(data, false, Mutation.WRITTEN, Outcome.FAILED);
        data.setNamespaceId("second-namespace");
        store.row(data, false, Mutation.WRITTEN, Outcome.FAILED);
        var rows = json().getAsJsonObject("subscriber").getAsJsonArray("recentRejections");
        JsonObject first = rows.get(0).getAsJsonObject();
        String ref = first.get("pluginRef").getAsString();
        assertEquals(ref, rows.get(1).getAsJsonObject().get("pluginRef").getAsString());
        assertNotEquals(first.get("ref"), rows.get(1).getAsJsonObject().get("ref"));
        assertNotEquals(ref, rows.get(2).getAsJsonObject().get("pluginRef").getAsString());
        assertFalse(rows.toString().contains(data.getPluginName()));
        try (ConfigLifecycleEvidence other = new ConfigLifecycleEvidence()) {
            other.row(selector(), false, Mutation.WRITTEN, Outcome.FAILED);
            assertFalse(other.snapshot().toString().contains(ref));
        }
    }

    private CommonPluginDataSubscriber subscriber() {
        ShenyuConfig config = new ShenyuConfig();
        return new CommonPluginDataSubscriber(List.of(), event -> { }, config.getSelectorMatchCache(), config.getRuleMatchCache(), store);
    }

    private JsonObject receipt(final int index) {
        return json().getAsJsonArray("receipts").get(index).getAsJsonObject();
    }

    private JsonObject counts(final String kind) {
        for (var entry : json().getAsJsonObject("subscriber").getAsJsonArray("kinds")) {
            if (kind.equals(entry.getAsJsonObject().get("kind").getAsString())) {
                return entry.getAsJsonObject();
            }
        }
        throw new AssertionError(kind);
    }

    private SelectorData selector() {
        return SelectorData.builder().id("sensitive-value").pluginName("lifecycle-test").name("selector")
                .enabled(false).continued(true).handle("sensitive-value").namespaceId("sensitive-value").sort(1).build();
    }

    private void deliver(final Channel source, final CompletableFuture<Boolean> result, final boolean duplicate) {
        try (Delivery delivery = source.begin(ConfigGroupEnum.RULE, DataEventTypeEnum.UPDATE, false)) {
            delivery.application(result, duplicate);
        }
    }

    private String digest() {
        return json().getAsJsonObject("cacheSummary").get("aggregateDigest").getAsString();
    }

    private DiagnosticSection collect() {
        return collector.collect(new DiagnosticBudget(5000, 524288));
    }

    private JsonObject json() {
        return JsonParser.parseString(new String(collect().getContent(), StandardCharsets.UTF_8)).getAsJsonObject();
    }

    private JsonObject group(final JsonObject root) {
        return root.getAsJsonArray("receipts").get(0).getAsJsonObject().getAsJsonArray("groups").get(0).getAsJsonObject();
    }
}
