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

package org.apache.shenyu.sync.data.http.refresh;

import com.google.gson.JsonArray;
import com.google.gson.JsonNull;
import com.google.gson.JsonObject;
import org.apache.shenyu.common.dto.AppAuthData;
import org.apache.shenyu.common.dto.ConfigData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.sync.data.api.AuthDataSubscriber;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.BooleanSupplier;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests for {@link AppAuthDataRefresh}.
 */
public final class AppAuthDataRefreshTest {

    private static final long OLDER_VERSION = 1L;

    private static final long NEWER_VERSION = 2L;

    private static final long AWAIT_SECONDS = 5L;

    private static final long POLL_MILLIS = 10L;

    private final AppAuthDataRefresh mockAppAuthDataRefresh = this.buildMockAppAuthDataRefresh();

    private final RecordingSubscriber subscriber = new RecordingSubscriber();

    private final AppAuthDataRefresh dataRefresh = new AppAuthDataRefresh(Collections.singletonList(subscriber));

    @BeforeEach
    public void resetAppAuthGroup() {
        AbstractDataRefresh.GROUP_CACHE.remove(ConfigGroupEnum.APP_AUTH);
    }

    @AfterEach
    public void clearAppAuthGroup() {
        AbstractDataRefresh.GROUP_CACHE.remove(ConfigGroupEnum.APP_AUTH);
    }

    @Test
    public void testConvert() {
        JsonObject jsonObject = new JsonObject();
        JsonObject expectJsonObject = new JsonObject();
        jsonObject.add(ConfigGroupEnum.APP_AUTH.name(), expectJsonObject);
        assertThat(mockAppAuthDataRefresh.convert(jsonObject), is(expectJsonObject));
    }

    @Test
    public void testFromJson() {
        ConfigData<AppAuthData> appAuthDataConfigData = new ConfigData<>();
        AppAuthData appAuthData = new AppAuthData();
        appAuthDataConfigData.setData(Collections.singletonList(appAuthData));
        JsonObject jsonObject = GsonUtils.getGson().fromJson(GsonUtils.getGson().toJson(appAuthDataConfigData), JsonObject.class);
        assertThat(mockAppAuthDataRefresh.fromJson(jsonObject), is(appAuthDataConfigData));
    }

    @Test
    public void testUpdateCacheIfNeed() {
        final AppAuthDataRefresh appAuthDataRefresh = mockAppAuthDataRefresh;
        // update cache, then assert equals
        ConfigData<AppAuthData> expect = new ConfigData<>();
        expect.setLastModifyTime(System.currentTimeMillis());
        appAuthDataRefresh.updateCacheIfNeed(expect);
        assertThat(appAuthDataRefresh.cacheConfigData(), is(expect));
    }

    @Test
    public void testRefreshCoverage() {
        final AppAuthDataRefresh appAuthDataRefresh = mockAppAuthDataRefresh;
        AppAuthData appAuthData = new AppAuthData();
        List<AppAuthData> appAuthDataList = new ArrayList<>();
        appAuthDataRefresh.refresh(appAuthDataList);
        appAuthDataList.add(appAuthData);
        appAuthDataRefresh.refresh(appAuthDataList);
    }

    @Test
    public void testNonEmptySnapshotRemovesEveryMissingApp() {
        assertTrue(dataRefresh.refresh(snapshot(1, "appA", "appB", "appC")));
        assertTrue(dataRefresh.refresh(snapshot(2, "appC")));

        assertEquals(Set.of("appC"), subscriber.appKeys, "the apps missing from the snapshot must be unsubscribed");
        assertEquals(List.of("appA", "appB"), subscriber.removed);
        assertFalse(subscriber.refreshed, "the retained app must not be torn down by a full clear");

        assertFalse(dataRefresh.refresh(snapshot(2, "appC")));
        assertEquals(Set.of("appC"), subscriber.appKeys);
        assertTrue(dataRefresh.refresh(snapshot(1, "appA", "appB", "appC")), "a different digest wins even with an earlier Admin timestamp");
        assertEquals(Set.of("appA", "appB", "appC"), subscriber.appKeys);
        assertEquals(List.of("appA", "appB"), subscriber.removed);
    }

    @Test
    public void testRemovedAppIsSubscribedAgainWhenASnapshotContainsItAgain() {
        assertTrue(dataRefresh.refresh(snapshot(1, "appA", "appB")));
        assertTrue(dataRefresh.refresh(snapshot(2, "appB")));
        assertEquals(List.of("appA"), subscriber.removed);

        assertTrue(dataRefresh.refresh(snapshot(3, "appA", "appB")));

        assertEquals(Set.of("appA", "appB"), subscriber.appKeys);
        assertEquals(List.of("appA", "appB", "appB", "appA", "appB"), subscriber.subscribed);
    }

    @Test
    public void testEmptyEntriesAreNotSubscribedAndKeepTheValidOnesWorking() {
        JsonArray entries = new JsonArray();
        entries.add(JsonNull.INSTANCE);
        entries.add(app("appA"));
        entries.add(app(" "));
        JsonObject withoutAppKey = new JsonObject();
        withoutAppKey.addProperty("appSecret", "secret");
        entries.add(withoutAppKey);

        assertTrue(dataRefresh.refresh(snapshot(1, entries)));

        assertEquals(List.of("appA"), subscriber.subscribed, "an entry without an app key cannot be tracked or applied");
        assertEquals(Set.of("appA"), subscriber.appKeys);
        assertFalse(subscriber.refreshed, "a non-empty snapshot is not a full clear");
    }

    @Test
    public void testEmptySnapshotForgetsTheTrackedApps() {
        assertTrue(dataRefresh.refresh(snapshot(1, "appA")));

        assertTrue(dataRefresh.refresh(snapshot(2)));

        assertTrue(subscriber.refreshed, "an empty snapshot clears the cache through the subscribers");
        assertTrue(dataRefresh.refresh(snapshot(3, "appA")));
        assertTrue(subscriber.removed.isEmpty(), "the apps were already cleared by the empty snapshot");
        assertEquals(Set.of("appA"), subscriber.appKeys);
    }

    @Test
    public void testOlderSnapshotSelectedFirstIsAppliedBeforeTheNewerOne() throws Exception {
        final PausingAppAuthDataRefresh pausingRefresh =
                new PausingAppAuthDataRefresh(Collections.singletonList(subscriber), OLDER_VERSION);
        final ExecutorService executor = Executors.newFixedThreadPool(2);
        try {
            final Future<Boolean> older = executor.submit(() -> pausingRefresh.refresh(snapshot(OLDER_VERSION, "removed")));
            assertTrue(pausingRefresh.selected.await(AWAIT_SECONDS, TimeUnit.SECONDS));
            final AtomicReference<Thread> newerThread = new AtomicReference<>();
            final Future<Boolean> newer = executor.submit(() -> {
                newerThread.set(Thread.currentThread());
                return pausingRefresh.refresh(snapshot(NEWER_VERSION, "kept"));
            });
            // The newer snapshot is applied while the older one is paused unless selection and callbacks keep their
            // order; with the order kept it waits for the monitor of refresh. Wait for either, without a fixed delay.
            await(() -> newer.isDone() || Objects.nonNull(newerThread.get()) && newerThread.get().getState() == Thread.State.BLOCKED);
            pausingRefresh.resume.countDown();

            assertTrue(older.get(AWAIT_SECONDS, TimeUnit.SECONDS));
            assertTrue(newer.get(AWAIT_SECONDS, TimeUnit.SECONDS));
            assertEquals(Set.of("kept"), subscriber.appKeys, "the newest snapshot decides the cache");
            assertEquals(List.of("removed"), subscriber.removed, "an app of the newest snapshot is never removed");
        } finally {
            pausingRefresh.resume.countDown();
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(AWAIT_SECONDS, TimeUnit.SECONDS));
        }
    }

    @Test
    public void testSnapshotWithoutAnAppKeyKeepsTheAppliedApps() {
        assertTrue(dataRefresh.refresh(snapshot(1, "appA", "appB")));
        JsonArray unusable = new JsonArray();
        unusable.add(JsonNull.INSTANCE);
        JsonObject withoutAppKey = new JsonObject();
        withoutAppKey.addProperty("appSecret", "secret");
        unusable.add(withoutAppKey);
        unusable.add(app(" "));

        dataRefresh.refresh(snapshot(2, unusable));

        assertEquals(Set.of("appA", "appB"), subscriber.appKeys, "a snapshot without any usable entry is not an empty snapshot");
        assertTrue(subscriber.removed.isEmpty());
        assertFalse(subscriber.refreshed);
    }

    @Test
    public void testAnAppAppliedBeforeASubscriberThrewIsRemovedByTheNextSnapshot() {
        final RecordingSubscriber failing = new RecordingSubscriber();
        failing.failOnSubscribeOf = "appB";
        final AppAuthDataRefresh refresh = new AppAuthDataRefresh(List.of(subscriber, failing));
        assertTrue(refresh.refresh(snapshot(1, "appA")));

        // the first subscriber applies appB, then the second one throws on it
        assertThrows(IllegalStateException.class, () -> refresh.refresh(snapshot(2, "appA", "appB")));
        assertEquals(Set.of("appA", "appB"), subscriber.appKeys);

        assertTrue(refresh.refresh(snapshot(3, "appA")));

        assertEquals(List.of("appB"), subscriber.removed, "an app of a snapshot a subscriber threw on must still be removed later");
        assertEquals(Set.of("appA"), subscriber.appKeys);
    }

    private static void await(final BooleanSupplier condition) throws InterruptedException {
        long deadline = System.currentTimeMillis() + TimeUnit.SECONDS.toMillis(AWAIT_SECONDS);
        while (!condition.getAsBoolean() && System.currentTimeMillis() < deadline) {
            Thread.sleep(POLL_MILLIS);
        }
        assertTrue(condition.getAsBoolean(), "the newer snapshot must be applied or wait for the older one");
    }

    private JsonObject snapshot(final long version, final String... appKeys) {
        JsonArray entries = new JsonArray();
        for (String appKey : appKeys) {
            entries.add(app(appKey));
        }
        return snapshot(version, entries);
    }

    private JsonObject snapshot(final long version, final JsonArray entries) {
        JsonObject group = new JsonObject();
        group.addProperty("md5", "v" + version);
        group.addProperty("lastModifyTime", version);
        group.add("data", entries);
        JsonObject response = new JsonObject();
        response.add(ConfigGroupEnum.APP_AUTH.name(), group);
        return response;
    }

    private JsonObject app(final String appKey) {
        JsonObject item = new JsonObject();
        item.addProperty("appKey", appKey);
        return item;
    }

    private AppAuthDataRefresh buildMockAppAuthDataRefresh() {
        List<AuthDataSubscriber> authDataSubscribers = new ArrayList<>();
        authDataSubscribers.add(new AuthDataSubscriber() {
            @Override
            public void onSubscribe(final AppAuthData appAuthData) {

            }

            @Override
            public void unSubscribe(final AppAuthData appAuthData) {

            }
        });
        return new AppAuthDataRefresh(authDataSubscribers);
    }

    private static final class RecordingSubscriber implements AuthDataSubscriber {

        private final Set<String> appKeys = new LinkedHashSet<>();

        private final List<String> subscribed = new ArrayList<>();

        private final List<String> removed = new ArrayList<>();

        private String failOnSubscribeOf;

        private boolean refreshed;

        @Override
        public void onSubscribe(final AppAuthData appAuthData) {
            subscribed.add(appAuthData.getAppKey());
            appKeys.add(appAuthData.getAppKey());
            if (appAuthData.getAppKey().equals(failOnSubscribeOf)) {
                throw new IllegalStateException("subscriber failed for " + appAuthData.getAppKey());
            }
        }

        @Override
        public void unSubscribe(final AppAuthData appAuthData) {
            removed.add(appAuthData.getAppKey());
            appKeys.remove(appAuthData.getAppKey());
        }

        @Override
        public void refresh() {
            appKeys.clear();
            refreshed = true;
        }
    }

    /**
     * Pauses an accepted snapshot between its version selection and its subscriber callbacks.
     */
    private static final class PausingAppAuthDataRefresh extends AppAuthDataRefresh {

        private final long pausedVersion;

        private final CountDownLatch selected = new CountDownLatch(1);

        private final CountDownLatch resume = new CountDownLatch(1);

        private PausingAppAuthDataRefresh(final List<AuthDataSubscriber> authDataSubscribers, final long pausedVersion) {
            super(authDataSubscribers);
            this.pausedVersion = pausedVersion;
        }

        @Override
        protected boolean updateCacheIfNeed(final ConfigData<AppAuthData> result) {
            final boolean accepted = super.updateCacheIfNeed(result);
            if (accepted && result.getLastModifyTime() == pausedVersion) {
                selected.countDown();
                try {
                    assertTrue(resume.await(AWAIT_SECONDS, TimeUnit.SECONDS), "the paused snapshot must be resumed");
                } catch (InterruptedException e) {
                    Thread.currentThread().interrupt();
                    throw new AssertionError(e);
                }
            }
            return accepted;
        }
    }
}
