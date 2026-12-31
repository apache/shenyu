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
import org.mockito.ArgumentCaptor;
import org.mockito.InOrder;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.function.Consumer;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.atLeastOnce;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.verifyNoMoreInteractions;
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
    void testRemovalOfARecordThatWasNotSubscribedReachesNoHandler() {
        MetaDataHandler dubbo = handler("dubbo");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(dubbo));
        clearInvocations(dubbo);

        // path sync removes by path only and node sync by id only, so the record carries no RPC type
        assertDoesNotThrow(() -> subscriber.unSubscribe(MetaData.builder().path("/dubbo/findAll").build()));
        assertDoesNotThrow(() -> subscriber.unSubscribe(MetaData.builder().id("1516548628199075840").build()));

        verifyNoInteractions(dubbo);
    }

    @Test
    void testRemovalWithoutRpcTypeReachesTheHandlerOfTheSubscribedRecord() {
        MetaDataHandler dubbo = handler("dubbo");
        MetaDataHandler grpc = handler("grpc");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(dubbo, grpc));
        clearInvocations(dubbo, grpc);
        MetaData subscribed = MetaData.builder().id("1516548628199075840").path("/dubbo/findAll").rpcType("dubbo")
                .serviceName("org.apache.shenyu.DubboService").methodName("findAll").build();

        // node sync removes by id only; the handler gets the subscribed record, which has the path and id of its references
        subscriber.onSubscribe(subscribed);
        clearInvocations(dubbo, grpc);
        subscriber.unSubscribe(MetaData.builder().id("1516548628199075840").build());

        verify(dubbo).remove(subscribed);
        verifyNoInteractions(grpc);
        clearInvocations(dubbo, grpc);

        // path sync removes by path only, and forgets the record: a repeated removal reaches no handler
        MetaData other = MetaData.builder().id("1516548628199075841").path("/grpc/findAll").rpcType("grpc").build();
        subscriber.onSubscribe(other);
        clearInvocations(dubbo, grpc);
        subscriber.unSubscribe(MetaData.builder().path("/grpc/findAll").build());
        verify(grpc).remove(other);
        verifyNoInteractions(dubbo);
        clearInvocations(dubbo, grpc);
        subscriber.unSubscribe(MetaData.builder().path("/grpc/findAll").build());
        verifyNoInteractions(dubbo, grpc);
    }

    @Test
    void testAFailedRemovalKeepsTheRecordForARetry() {
        MetaDataHandler dubbo = handler("dubbo");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(dubbo));
        MetaData subscribed = MetaData.builder().id("1516548628199075840").path("/dubbo/findAll").rpcType("dubbo").build();
        subscriber.onSubscribe(subscribed);
        clearInvocations(dubbo);
        doThrow(new IllegalStateException("the first removal fails")).doNothing().when(dubbo).remove(subscribed);

        // node sync removes by id only: the removal fails inside the handler
        assertThrows(IllegalStateException.class, () -> subscriber.unSubscribe(MetaData.builder().id("1516548628199075840").build()));
        // and the retry reaches the handler again with the subscribed record
        subscriber.unSubscribe(MetaData.builder().id("1516548628199075840").build());
        verify(dubbo, times(2)).remove(subscribed);

        // the record is forgotten once its removal succeeded
        clearInvocations(dubbo);
        subscriber.unSubscribe(MetaData.builder().id("1516548628199075840").build());
        verifyNoInteractions(dubbo);
    }

    @Test
    void testRemovingAFormerPathKeepsTheRecordSubscribedSince() {
        MetaDataHandler dubbo = handler("dubbo");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(dubbo));
        MetaData former = MetaData.builder().id("1516548628199075840").path("/dubbo/former").rpcType("dubbo").build();
        MetaData current = MetaData.builder().id("1516548628199075840").path("/dubbo/current").rpcType("dubbo").build();
        subscriber.onSubscribe(former);
        subscriber.onSubscribe(current);
        clearInvocations(dubbo);

        // path sync removes the path the record no longer has, then node sync removes the record by its id
        subscriber.unSubscribe(MetaData.builder().path("/dubbo/former").build());
        subscriber.unSubscribe(MetaData.builder().id("1516548628199075840").build());

        InOrder removals = inOrder(dubbo);
        removals.verify(dubbo).remove(former);
        removals.verify(dubbo).remove(current);
    }

    @Test
    void testRemovingAFormerIdReachesNoHandlerAndKeepsTheRecordUnderThePath() {
        MetaDataHandler dubbo = handler("dubbo");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(dubbo));
        MetaData former = MetaData.builder().id("1516548628199075840").path("/dubbo/findAll").rpcType("dubbo").build();
        MetaData current = MetaData.builder().id("1516548628199075841").path("/dubbo/findAll").rpcType("dubbo").build();
        subscriber.onSubscribe(former);
        subscriber.onSubscribe(current);
        clearInvocations(dubbo);

        // the handlers keep the record subscribed last under the path, so the removal of the other id by id must not
        // remove what they keep for it; the id is retired, so a repeated removal reaches no handler either
        subscriber.unSubscribe(MetaData.builder().id("1516548628199075840").build());
        subscriber.unSubscribe(MetaData.builder().id("1516548628199075840").build());
        verifyNoInteractions(dubbo);

        // the record under the path is still removed by its path
        subscriber.unSubscribe(MetaData.builder().path("/dubbo/findAll").build());
        verify(dubbo).remove(current);
        verifyNoMoreInteractions(dubbo);
    }

    @Test
    void testRemovingARecordWhosePathWasRemovedReachesNoHandlerAgain() {
        MetaDataHandler dubbo = handler("dubbo");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(dubbo));
        MetaData former = MetaData.builder().id("1516548628199075840").path("/dubbo/findAll").rpcType("dubbo").build();
        MetaData current = MetaData.builder().id("1516548628199075841").path("/dubbo/findAll").rpcType("dubbo").build();
        subscriber.onSubscribe(former);
        subscriber.onSubscribe(current);
        clearInvocations(dubbo);

        // path sync removes the path together with the record subscribed last under it
        subscriber.unSubscribe(MetaData.builder().path("/dubbo/findAll").build());
        verify(dubbo).remove(current);
        clearInvocations(dubbo);

        // the removal of the other record by id finds no path to remove and reaches no handler
        subscriber.unSubscribe(MetaData.builder().id("1516548628199075840").build());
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

        // path sync removes the path in both stored forms, and the record of a removal carries the path and no id
        ArgumentCaptor<MetaData> removals = ArgumentCaptor.forClass(MetaData.class);
        verify(downstream, atLeastOnce()).unSubscribe(removals.capture());
        assertEquals(List.of("dubbo/findAll", "/dubbo/findAll"), removals.getAllValues().stream().map(MetaData::getPath).collect(Collectors.toList()));
        assertTrue(removals.getAllValues().stream().allMatch(removal -> Objects.isNull(removal.getId())));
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

    @Test
    void testRpcTypeChangeDeleteThenUpdateRemovesOldHandlerOnceBeforeSubscribingNewHandler() {
        MetaDataHandler dubbo = handler("dubbo");
        MetaDataHandler grpc = handler("grpc");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(dubbo, grpc));
        MetaData oldDubbo = MetaData.builder().id("1").path("/order/find").rpcType("dubbo").build();
        subscriber.onSubscribe(oldDubbo);
        clearInvocations(dubbo, grpc);

        subscriber.unSubscribe(oldDubbo);
        MetaData newGrpc = MetaData.builder().id("1").path("/order/find").rpcType("grpc").build();
        subscriber.onSubscribe(newGrpc);

        InOrder order = inOrder(dubbo, grpc);
        order.verify(dubbo).remove(oldDubbo);
        order.verify(grpc).handle(newGrpc);
        verifyNoMoreInteractions(dubbo, grpc);
    }

    @Test
    void testInPlaceRpcTypeChangeRetiresOldHandlerBeforeSubscribingNewHandler() {
        MetaDataHandler dubbo = handler("dubbo");
        MetaDataHandler grpc = handler("grpc");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(dubbo, grpc));
        MetaData oldDubbo = MetaData.builder().id("1").path("/order/find").rpcType("dubbo").build();
        subscriber.onSubscribe(oldDubbo);
        clearInvocations(dubbo, grpc);

        MetaData newGrpc = MetaData.builder().id("1").path("/order/find").rpcType("grpc").build();
        subscriber.onSubscribe(newGrpc);

        InOrder order = inOrder(dubbo, grpc);
        order.verify(dubbo).remove(oldDubbo);
        order.verify(grpc).handle(newGrpc);
        clearInvocations(dubbo, grpc);

        subscriber.unSubscribe(MetaData.builder().path("/order/find").build());
        verify(grpc).remove(newGrpc);
        verifyNoInteractions(dubbo);
    }

    @Test
    void testPathAndRpcTypeChangeWithoutDeleteRetiresOldHandlerOnOldPath() {
        MetaDataHandler dubbo = handler("dubbo");
        MetaDataHandler grpc = handler("grpc");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(dubbo, grpc));
        MetaData oldDubbo = MetaData.builder().id("1").path("/order/v1").rpcType("dubbo").build();
        subscriber.onSubscribe(oldDubbo);
        clearInvocations(dubbo, grpc);

        MetaData newGrpc = MetaData.builder().id("1").path("/order/v2").rpcType("grpc").build();
        subscriber.onSubscribe(newGrpc);

        InOrder order = inOrder(dubbo, grpc);
        order.verify(dubbo).remove(oldDubbo);
        order.verify(grpc).handle(newGrpc);
    }

    @Test
    void testStaleOldRpcTypeRemovalAfterSwitchKeepsNewSubscriptionTracked() {
        MetaDataHandler dubbo = handler("dubbo");
        MetaDataHandler grpc = handler("grpc");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(dubbo, grpc));
        MetaData oldDubbo = MetaData.builder().id("1").path("/order/find").rpcType("dubbo").build();
        MetaData newGrpc = MetaData.builder().id("1").path("/order/find").rpcType("grpc").build();
        subscriber.onSubscribe(oldDubbo);
        subscriber.onSubscribe(newGrpc);
        clearInvocations(dubbo, grpc);

        subscriber.unSubscribe(oldDubbo);
        verify(dubbo).remove(oldDubbo);
        clearInvocations(dubbo, grpc);

        subscriber.unSubscribe(MetaData.builder().path("/order/find").build());
        verify(grpc).remove(newGrpc);
        verifyNoInteractions(dubbo);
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
