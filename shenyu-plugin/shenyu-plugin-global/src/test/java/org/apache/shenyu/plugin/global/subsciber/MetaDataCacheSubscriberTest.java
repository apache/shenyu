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

package org.apache.shenyu.plugin.global.subsciber;

import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.plugin.base.cache.MetaDataCache;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * The Test Case For MetaDataCacheSubscriber.
 */
public final class MetaDataCacheSubscriberTest {
    
    private MetaDataCacheSubscriber metaDataCacheSubscriber;

    private MetaDataCache metaDataCache;

    private MetaData metaData;

    @BeforeEach
    public void setUp() {
        metaDataCacheSubscriber = new MetaDataCacheSubscriber();
        metaDataCache = MetaDataCache.getInstance();
        metaData = MetaData.builder()
                .id("1")
                .path("/home")
                .build();
    }

    @AfterEach
    public void tearDown() {
        metaDataCache.getMetaDataMap().clear();
        metaDataCache.getMetaDataCache().clear();
    }

    @Test
    public void testMetaDataAllSubscriber() {
        assertNull(this.metaDataCache.obtain("/home"));
        metaDataCacheSubscriber.onSubscribe(this.metaData);
        assertNotNull(this.metaDataCache.obtain("/home"));
        metaDataCacheSubscriber.unSubscribe(this.metaData);
        assertNull(this.metaDataCache.obtain("/home"));
    }

    @Test
    public void testRefreshRemovesMetadataMissingFromTheNewSnapshot() {
        MetaData kept = MetaData.builder().id("kept").path("/kept/findById").enabled(true).build();
        MetaData deleted = MetaData.builder().id("deleted").path("/deleted/findById").enabled(true).build();
        MetaData deletedPattern = MetaData.builder().id("deleted-pattern").path("/pattern/**").enabled(true).build();
        metaDataCacheSubscriber.onSubscribe(kept);
        metaDataCacheSubscriber.onSubscribe(deleted);
        metaDataCacheSubscriber.onSubscribe(deletedPattern);
        assertNotNull(metaDataCache.obtain("/deleted/findById"));
        assertNotNull(metaDataCache.obtain("/pattern/findById"));

        // the websocket full refresh: refresh() first, then onSubscribe for every metadata of the snapshot
        metaDataCacheSubscriber.refresh();
        // a request that arrives before the snapshot is applied again caches a miss, which must not hide the metadata afterwards
        metaDataCache.obtain("/kept/findById");
        metaDataCacheSubscriber.onSubscribe(kept);

        assertEquals(kept, metaDataCache.obtain("/kept/findById"));
        assertNull(metaDataCache.obtain("/deleted/findById"), "metadata deleted while the gateway was disconnected must not match requests");
        assertNull(metaDataCache.obtain("/pattern/findById"), "a deleted path pattern must not match requests");
        assertEquals(1, metaDataCache.getMetaDataMap().size());
    }
}
