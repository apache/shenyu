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

package org.apache.shenyu.plugin.base.cache;

import org.apache.shenyu.common.dto.MetaData;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

class MetaDataCacheTest {

    private final MetaDataCache cache = MetaDataCache.getInstance();

    @AfterEach
    void tearDown() {
        cache.removeAll();
    }

    @Test
    void shouldPreferMostSpecificMatchingPattern() {
        MetaData broad = createMetaData("p", "/api/**");
        MetaData specific = createMetaData("a", "/api/users/**");
        cache.cache(broad);
        assertSame(broad, cache.obtain("/api/users/42"));

        cache.cache(specific);

        assertSame(specific, cache.obtain("/api/users/42"));
    }

    @Test
    void shouldRemoveByIdOnlyRecordWithoutPath() {
        MetaData full = createMetaData("id-1", "/rpc/dubbo/save");
        cache.cache(full);
        assertSame(full, cache.obtain("/rpc/dubbo/save"));

        MetaData idOnly = new MetaData();
        idOnly.setId("id-1");

        assertDoesNotThrow(() -> cache.remove(idOnly));
        assertNull(cache.obtain("/rpc/dubbo/save"));
    }

    @Test
    void shouldRemoveByPathOnlyRecordWithoutId() {
        MetaData full = createMetaData("id-2", "/rpc/sofa/find");
        cache.cache(full);
        assertSame(full, cache.obtain("/rpc/sofa/find"));

        MetaData pathOnly = new MetaData();
        pathOnly.setPath("/rpc/sofa/find");

        assertDoesNotThrow(() -> cache.remove(pathOnly));
        assertNull(cache.obtain("/rpc/sofa/find"));
    }

    @Test
    void shouldKeepRemovingFullRecord() {
        MetaData full = createMetaData("id-3", "/rpc/http/get");
        cache.cache(full);

        cache.remove(createMetaData("id-3", "/rpc/http/get"));

        assertNull(cache.obtain("/rpc/http/get"));
    }

    @Test
    void shouldBeIdempotentForPartialRecords() {
        MetaData idOnly = new MetaData();
        idOnly.setId("missing-id");
        MetaData pathOnly = new MetaData();
        pathOnly.setPath("/rpc/never/cached");

        assertDoesNotThrow(() -> cache.remove(idOnly));
        assertDoesNotThrow(() -> cache.remove(pathOnly));
        assertDoesNotThrow(() -> cache.remove(idOnly));
    }

    @Test
    void removeAllForgetsIndexedPathsAndCachedMisses() {
        MetaData wildcard = createMetaData("w", "/api/**");
        cache.cache(wildcard);
        assertSame(wildcard, cache.obtain("/api/users/42"));
        assertNull(cache.obtain("/missing"));
        assertTrue(cache.getMetaDataCache().containsKey("/missing"));

        cache.removeAll();

        assertTrue(cache.getMetaDataMap().isEmpty());
        assertFalse(cache.getMetaDataCache().containsKey("/missing"));
        assertNull(cache.obtain("/api/users/42"), "the path index must not keep metadata that removeAll dropped");
    }

    @Test
    void disabledExactPathIsNotReturned() {
        MetaData disabled = createMetaData("disabled", "/api/admin");
        disabled.setEnabled(false);
        cache.cache(disabled);
        assertNull(cache.obtain("/api/admin"));
    }

    @Test
    void nullEnabledExactPathIsNotReturned() {
        MetaData metadata = createMetaData("null-enabled", "/api/admin");
        metadata.setEnabled(null);
        cache.cache(metadata);
        assertNull(cache.obtain("/api/admin"));
    }

    @Test
    void disabledExactPathDoesNotOverrideCachedMiss() {
        cache.cache(createMetaData("wildcard", "/x/*/z"));
        assertNull(cache.obtain("/x/y"));
        assertTrue(cache.getMetaDataCache().containsKey("/x/y"));
        MetaData disabled = createMetaData("disabled", "/x/y");
        disabled.setEnabled(false);
        cache.cache(disabled);
        assertNull(cache.obtain("/x/y"));
    }

    @Test
    void disablingExactPathInvalidatesItsCachedResult() {
        MetaData enabled = createMetaData("exact", "/api/admin");
        cache.cache(enabled);
        assertSame(enabled, cache.obtain("/api/admin"));
        MetaData disabled = createMetaData("exact", "/api/admin");
        disabled.setEnabled(false);
        cache.cache(disabled);
        assertNull(cache.obtain("/api/admin"));
    }

    @Test
    void disabledExactPathFallsBackToEnabledPattern() {
        MetaData broad = createMetaData("broad", "/api/**");
        cache.cache(broad);
        MetaData disabled = createMetaData("exact", "/api/admin");
        disabled.setEnabled(false);
        cache.cache(disabled);
        assertSame(broad, cache.obtain("/api/admin"));
    }

    @Test
    void disabledWildcardIsNotReturned() {
        MetaData disabled = createMetaData("disabled", "/api/**");
        disabled.setEnabled(false);
        cache.cache(disabled);
        assertNull(cache.obtain("/api/admin"));
    }

    @Test
    void disablingAndReenablingExactPathUpdatesFallback() {
        MetaData broad = createMetaData("broad", "/api/**");
        MetaData exact = createMetaData("exact", "/api/admin");
        cache.cache(broad);
        cache.cache(exact);
        assertSame(exact, cache.obtain("/api/admin"));
        MetaData disabled = createMetaData("exact", "/api/admin");
        disabled.setEnabled(false);
        cache.cache(disabled);
        assertSame(broad, cache.obtain("/api/admin"));
        MetaData reenabled = createMetaData("exact", "/api/admin");
        cache.cache(reenabled);
        assertSame(reenabled, cache.obtain("/api/admin"));
    }

    private MetaData createMetaData(final String id, final String path) {
        MetaData metaData = new MetaData();
        metaData.setId(id);
        metaData.setPath(path);
        metaData.setEnabled(true);
        return metaData;
    }
}
