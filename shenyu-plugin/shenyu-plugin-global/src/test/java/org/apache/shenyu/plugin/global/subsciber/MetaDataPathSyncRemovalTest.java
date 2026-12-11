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

import org.apache.shenyu.common.constant.DefaultPathConstants;
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.base.cache.MetaDataCache;
import org.apache.shenyu.sync.data.core.AbstractPathDataSyncService;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.Collections;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * A metadata deletion that path sync derives from a node path must remove the cached metadata.
 */
public final class MetaDataPathSyncRemovalTest {

    private static final String NAMESPACE = "/namespace";

    private static final String REGISTER_PATH = NAMESPACE + DefaultPathConstants.META_DATA;

    private final MetaDataCache metaDataCache = MetaDataCache.getInstance();

    private AbstractPathDataSyncService pathSync;

    @BeforeEach
    public void setUp() {
        pathSync = new AbstractPathDataSyncService(null, List.of(new MetaDataCacheSubscriber()),
                Collections.emptyList(), Collections.emptyList(), Collections.emptyList()) {
            @Override
            public void close() {
            }
        };
    }

    @AfterEach
    public void tearDown() {
        metaDataCache.getMetaDataMap().clear();
        metaDataCache.getMetaDataCache().clear();
    }

    @Test
    public void testMetadataDeletedThroughPathSyncIsNoLongerObtained() {
        MetaData metaData = metadata("1516548628199075840", "/http/test/findById");
        put(metaData);
        assertNotNull(metaDataCache.obtain("/http/test/findById"));

        pathSync.event(NAMESPACE, nodePath(metaData), null, REGISTER_PATH, AbstractPathDataSyncService.EventType.DELETE);

        assertNull(metaDataCache.obtain("/http/test/findById"), "the metadata of the deleted node must not match requests anymore");
        assertFalse(metaDataCache.getMetaDataMap().containsKey(metaData.getId()));
    }

    @Test
    public void testMetadataWithAndWithoutALeadingSlashIsRemovedWithTheSharedNode() {
        // the write side turns the leading slash into the node separator, so both paths name the same node
        MetaData slashed = metadata("1516548628199075841", "/http/test/findById");
        MetaData plain = metadata("1516548628199075840", "http/test/findById");
        assertEquals(nodePath(slashed), nodePath(plain));
        put(slashed);
        put(plain);

        pathSync.event(NAMESPACE, nodePath(plain), null, REGISTER_PATH, AbstractPathDataSyncService.EventType.DELETE);

        assertNull(metaDataCache.obtain("/http/test/findById"));
        assertFalse(metaDataCache.getMetaDataMap().containsKey(slashed.getId()));
        assertFalse(metaDataCache.getMetaDataMap().containsKey(plain.getId()));
    }

    @Test
    public void testMetadataOfAnotherDeletedNodeIsKept() {
        MetaData metaData = metadata("1516548628199075840", "/http/test/findById");
        put(metaData);

        pathSync.event(NAMESPACE, nodePath(metadata("1516548628199075842", "/dubbo/findAll")), null,
                REGISTER_PATH, AbstractPathDataSyncService.EventType.DELETE);

        assertNotNull(metaDataCache.obtain("/http/test/findById"));
        assertNull(metaDataCache.obtain("/dubbo/findAll"));
    }

    private static MetaData metadata(final String id, final String path) {
        return MetaData.builder().id(id).path(path).rpcType("http").enabled(true).build();
    }

    private static String nodePath(final MetaData metaData) {
        return DefaultPathConstants.buildMetaDataPath("namespace", metaData.getPath());
    }

    private void put(final MetaData metaData) {
        pathSync.event(NAMESPACE, nodePath(metaData), GsonUtils.getInstance().toJson(metaData),
                REGISTER_PATH, AbstractPathDataSyncService.EventType.PUT);
    }
}
