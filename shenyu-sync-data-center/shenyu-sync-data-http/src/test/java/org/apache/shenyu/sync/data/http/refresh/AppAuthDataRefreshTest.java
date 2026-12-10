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
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

public final class AppAuthDataRefreshTest {

    private final StubAuthDataSubscriber subscriber = new StubAuthDataSubscriber();

    private final AppAuthDataRefresh mockAppAuthDataRefresh = new AppAuthDataRefresh(Collections.singletonList(subscriber));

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
    public void testNonEmptySnapshotRemovesOnlyDeletedAppAuth() {
        assertTrue(mockAppAuthDataRefresh.refresh(snapshot(1, auth("kept-key", "kept-secret"), auth("revoked-key", "revoked-secret"))));
        assertEquals("kept-secret", subscriber.cache.get("kept-key").getAppSecret());
        assertEquals("revoked-secret", subscriber.cache.get("revoked-key").getAppSecret());

        assertTrue(mockAppAuthDataRefresh.refresh(snapshot(2, auth("kept-key", "kept-secret"))));
        assertNull(subscriber.cache.get("revoked-key"));
        assertEquals("kept-secret", subscriber.cache.get("kept-key").getAppSecret());
        assertEquals(List.of("revoked-key"), subscriber.removedKeys);
        assertFalse(subscriber.refreshed);

        assertFalse(mockAppAuthDataRefresh.refresh(snapshot(1, auth("kept-key", "kept-secret"), auth("revoked-key", "revoked-secret"))));
        assertNull(subscriber.cache.get("revoked-key"));

        assertTrue(mockAppAuthDataRefresh.refresh(snapshot(3)));
        assertTrue(subscriber.cache.isEmpty());
        assertTrue(subscriber.refreshed);
    }

    @Test
    public void testNullAndMissingAppKeyEntriesAreIgnored() {
        JsonArray entries = new JsonArray();
        entries.add(JsonNull.INSTANCE);
        entries.add(auth("valid-key", "valid-secret"));
        JsonObject missingKey = auth("ignored", "secret");
        missingKey.remove("appKey");
        entries.add(missingKey);

        assertTrue(mockAppAuthDataRefresh.refresh(snapshot(1, entries)));
        assertEquals(1, subscriber.cache.size());
        assertEquals("valid-secret", subscriber.cache.get("valid-key").getAppSecret());
    }

    private JsonObject snapshot(final long lastModifyTime, final JsonObject... items) {
        JsonArray entries = new JsonArray();
        for (JsonObject item : items) {
            entries.add(item);
        }
        return snapshot(lastModifyTime, entries);
    }

    private JsonObject snapshot(final long lastModifyTime, final JsonArray entries) {
        JsonObject group = new JsonObject();
        group.addProperty("md5", "md5-" + lastModifyTime + "-" + entries.size());
        group.addProperty("lastModifyTime", lastModifyTime);
        group.add("data", entries);
        JsonObject root = new JsonObject();
        root.add(ConfigGroupEnum.APP_AUTH.name(), group);
        return root;
    }

    private JsonObject auth(final String appKey, final String appSecret) {
        JsonObject obj = new JsonObject();
        obj.addProperty("appKey", appKey);
        obj.addProperty("appSecret", appSecret);
        obj.addProperty("enabled", true);
        obj.addProperty("open", true);
        obj.addProperty("namespaceId", "649330b6-c2d7-4edc-be8e-8a54df9eb385");
        return obj;
    }

    private static final class StubAuthDataSubscriber implements AuthDataSubscriber {

        private final Map<String, AppAuthData> cache = new LinkedHashMap<>();

        private final List<String> removedKeys = new ArrayList<>();

        private boolean refreshed;

        @Override
        public void onSubscribe(final AppAuthData appAuthData) {
            cache.put(appAuthData.getAppKey(), appAuthData);
        }

        @Override
        public void unSubscribe(final AppAuthData appAuthData) {
            cache.remove(appAuthData.getAppKey());
            removedKeys.add(appAuthData.getAppKey());
        }

        @Override
        public void refresh() {
            cache.clear();
            refreshed = true;
        }
    }
}
