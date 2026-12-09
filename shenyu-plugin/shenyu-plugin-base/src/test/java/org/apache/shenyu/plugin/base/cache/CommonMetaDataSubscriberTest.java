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

import org.apache.shenyu.common.constant.DefaultPathConstants;
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.plugin.base.handler.MetaDataHandler;
import org.apache.shenyu.sync.data.api.MetaDataSubscriber;
import org.apache.shenyu.sync.data.core.AbstractNodeDataSyncService;
import org.apache.shenyu.sync.data.core.AbstractPathDataSyncService;
import org.junit.jupiter.api.Test;
import org.mockito.InOrder;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Consumer;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.atLeastOnce;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Tests dispatch of metadata events to the handler registered for the RPC type.
 */
class CommonMetaDataSubscriberTest {

    @Test
    void testSubscribeAndRemoveDispatchToTheMatchingHandler() {
        MetaDataHandler dubbo = handler("dubbo");
        MetaDataHandler grpc = handler("grpc");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(dubbo, grpc));
        clearInvocations(dubbo, grpc);
        MetaData metaData = MetaData.builder().rpcType("dubbo").path("/orders/find").namespaceId("tenant-1").build();

        subscriber.onSubscribe(metaData);
        subscriber.unSubscribe(metaData);

        InOrder events = inOrder(dubbo);
        events.verify(dubbo).handle(metaData);
        events.verify(dubbo).remove(metaData);
        verifyNoInteractions(grpc);
    }

    @Test
    void testUnregisteredRpcTypeDoesNotInvokeAnyHandler() {
        MetaDataHandler grpc = handler("grpc");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(grpc));
        clearInvocations(grpc);
        MetaData metaData = MetaData.builder().rpcType("unknown").path("/unknown").build();

        subscriber.onSubscribe(metaData);
        subscriber.unSubscribe(metaData);

        verifyNoInteractions(grpc);
    }

    @Test
    void testRemovalWithoutRpcTypeReachesNoHandler() {
        MetaDataHandler dubbo = handler("dubbo");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(dubbo));
        clearInvocations(dubbo);

        // path sync removes by path only and node sync by id only, so the record carries no RPC type
        assertDoesNotThrow(() -> subscriber.unSubscribe(MetaData.builder().path("/dubbo/findAll").build()));
        assertDoesNotThrow(() -> subscriber.unSubscribe(MetaData.builder().id("1516548628199075840").build()));

        verifyNoInteractions(dubbo);
    }

    @Test
    void testSubscriptionWithoutRpcTypeReachesNoHandler() {
        MetaDataHandler dubbo = handler("dubbo");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(dubbo));
        clearInvocations(dubbo);

        assertDoesNotThrow(() -> subscriber.onSubscribe(MetaData.builder().path("/dubbo/findAll").build()));

        verifyNoInteractions(dubbo);
    }

    @Test
    void testNodeSyncRemovalStillRemovesTheListener() {
        NodeSyncService nodeSync = new NodeSyncService(List.of(new CommonMetaDataSubscriber(List.of(handler("dubbo")))));

        nodeSync.removeMetaData("namespace.meta.1516548628199075840");

        assertEquals(List.of("namespace.meta.1516548628199075840"), nodeSync.removedListeners);
    }

    @Test
    void testPathSyncRemovalStillReachesTheLaterSubscribers() {
        MetaDataSubscriber downstream = mock(MetaDataSubscriber.class);
        AbstractPathDataSyncService pathSync = new AbstractPathDataSyncService(null,
                List.of(new CommonMetaDataSubscriber(List.of(handler("dubbo"))), downstream), List.of(), List.of(), List.of()) {
            @Override
            public void close() {
            }
        };
        String registerPath = "/namespace" + DefaultPathConstants.META_DATA;

        pathSync.event("/namespace", registerPath + "/dubbo/findAll", null, registerPath,
                AbstractPathDataSyncService.EventType.DELETE);

        // the number of removal records is the sync service's choice; the subscriber chain must get through
        verify(downstream, atLeastOnce()).unSubscribe(any(MetaData.class));
    }

    @Test
    void testRefreshNotifiesEveryRegisteredHandler() {
        MetaDataHandler dubbo = handler("dubbo");
        MetaDataHandler grpc = handler("grpc");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(dubbo, grpc));

        subscriber.refresh();

        verify(dubbo).refresh();
        verify(grpc).refresh();
    }

    @Test
    void testRefreshCanRunWithoutRegisteredHandlers() {
        assertDoesNotThrow(new CommonMetaDataSubscriber(List.of())::refresh);
    }

    @Test
    void testDuplicateRpcTypeCannotReplaceARegisteredHandler() {
        MetaDataHandler first = handler("grpc");
        MetaDataHandler second = handler("grpc");

        assertThrows(IllegalStateException.class, () -> new CommonMetaDataSubscriber(List.of(first, second)));
    }

    private static MetaDataHandler handler(final String rpcType) {
        MetaDataHandler handler = mock(MetaDataHandler.class);
        when(handler.rpcType()).thenReturn(rpcType);
        return handler;
    }

    private static final class NodeSyncService extends AbstractNodeDataSyncService {

        private final List<String> removedListeners = new ArrayList<>();

        private NodeSyncService(final List<MetaDataSubscriber> metaDataSubscribers) {
            super(null, null, metaDataSubscribers, List.of(), List.of(), List.of(), null);
        }

        private void removeMetaData(final String removeKey) {
            unCacheMetaData(removeKey);
        }

        @Override
        protected String getServiceConfig(final String key, final Consumer<String> updateHandler,
                                          final Consumer<String> deleteHandler) {
            return "";
        }

        @Override
        protected void doRemoveListener(final String removeKey) {
            removedListeners.add(removeKey);
        }
    }
}
