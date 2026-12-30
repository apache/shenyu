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

package org.apache.shenyu.plugin.dubbo.common.handler;

import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AbstractDubboMetaDataHandler}.
 */
public final class AbstractDubboMetaDataHandlerTest {

    private static final String TEST_PATH = "/dubbo/abstract-handler-test";

    private final RecordingHandler handler = new RecordingHandler();

    @AfterEach
    public void tearDown() {
        handler.remove(metaData("svc", "m1", "java.lang.String", "{}"));
    }

    @Test
    public void testRpcTypeIsDubbo() {
        assertEquals(RpcTypeEnum.DUBBO.getName(), handler.rpcType());
    }

    @Test
    public void testHandleInitializesUpdatesOnlyOnCallAffectingFieldsAndReinitializesAfterRemove() {
        MetaData initial = metaData("com.example.OrderService", "find", "java.lang.String", "{\"timeout\":1000}");
        handler.handle(initial);
        assertEquals(1, handler.inits.size());
        assertTrue(handler.updates.isEmpty());

        // Same four call-affecting fields with only appName changed -> no update or re-init.
        MetaData unchanged = metaData("com.example.OrderService", "find", "java.lang.String", "{\"timeout\":1000}");
        unchanged.setAppName("renamed-app");
        handler.handle(unchanged);
        assertEquals(1, handler.inits.size());
        assertTrue(handler.updates.isEmpty());

        // Each of the four fields triggers updateReference.
        handler.handle(metaData("com.example.OrderServiceV2", "find", "java.lang.String", "{\"timeout\":1000}"));
        handler.handle(metaData("com.example.OrderServiceV2", "findV2", "java.lang.String", "{\"timeout\":1000}"));
        handler.handle(metaData("com.example.OrderServiceV2", "findV2", "java.lang.Long", "{\"timeout\":1000}"));
        handler.handle(metaData("com.example.OrderServiceV2", "findV2", "java.lang.Long", "{\"timeout\":5000}"));
        assertEquals(1, handler.inits.size());
        assertEquals(4, handler.updates.size());

        // Uninitialized cache forces initReference even when path exists.
        handler.initialized = false;
        handler.handle(metaData("com.example.OrderServiceV2", "findV2", "java.lang.Long", "{\"timeout\":5000}"));
        assertEquals(2, handler.inits.size());
        assertEquals(4, handler.updates.size());

        // Remove invalidates reference and clears cached path so next handle re-initializes.
        handler.initialized = true;
        handler.remove(initial);
        assertEquals(1, handler.invalidations.size());

        handler.handle(initial);
        assertEquals(3, handler.inits.size());
    }

    private static MetaData metaData(final String serviceName, final String methodName,
                                     final String parameterTypes, final String rpcExt) {
        return MetaData.builder()
                .path(TEST_PATH)
                .serviceName(serviceName)
                .methodName(methodName)
                .parameterTypes(parameterTypes)
                .rpcExt(rpcExt)
                .build();
    }

    private static final class RecordingHandler extends AbstractDubboMetaDataHandler {

        private final List<MetaData> inits = new ArrayList<>();

        private final List<MetaData> updates = new ArrayList<>();

        private final List<MetaData> invalidations = new ArrayList<>();

        private boolean initialized = true;

        @Override
        protected boolean isInitialized(final MetaData metaData) {
            return initialized;
        }

        @Override
        protected void initReference(final MetaData metaData) {
            inits.add(metaData);
        }

        @Override
        protected void updateReference(final MetaData metaData) {
            updates.add(metaData);
        }

        @Override
        protected void invalidateReference(final MetaData metaData) {
            invalidations.add(metaData);
        }
    }
}
