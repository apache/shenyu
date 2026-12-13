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
import org.apache.shenyu.plugin.base.handler.MetaDataHandler;
import org.junit.jupiter.api.Test;
import org.mockito.InOrder;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoMoreInteractions;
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
    void testPartialDeleteAllowsTheNextMetadataEvent() {
        MetaDataHandler grpc = handler("grpc");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(grpc));
        clearInvocations(grpc);

        subscriber.unSubscribe(MetaData.builder().path("/old").build());
        subscriber.unSubscribe(MetaData.builder().id("removed").build());
        verifyNoInteractions(grpc);

        MetaData next = MetaData.builder().rpcType("grpc").path("/echo").build();
        subscriber.onSubscribe(next);
        verify(grpc).handle(next);
    }

    @Test
    void testPartialDeletesUseTheLatestExactIdentityOnlyOnce() {
        MetaDataHandler dubbo = handler("dubbo");
        MetaDataHandler grpc = handler("grpc");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(dubbo, grpc));
        MetaData old = MetaData.builder().id("1").rpcType("dubbo").path("/old").build();
        MetaData updated = MetaData.builder().id("1").rpcType("dubbo").path("/orders/find").build();
        MetaData wildcard = MetaData.builder().id("2").rpcType("grpc").path("/orders/**").build();
        subscriber.onSubscribe(old);
        subscriber.onSubscribe(updated);
        subscriber.onSubscribe(wildcard);
        clearInvocations(dubbo, grpc);

        subscriber.unSubscribe(MetaData.builder().path("/old").build());
        subscriber.unSubscribe(MetaData.builder().path("/orders/other").build());
        verifyNoInteractions(dubbo, grpc);
        subscriber.unSubscribe(MetaData.builder().path(updated.getPath()).build());
        subscriber.unSubscribe(MetaData.builder().id(updated.getId()).build());
        verify(dubbo).remove(updated);
        verifyNoInteractions(grpc);
        subscriber.refresh();
        subscriber.unSubscribe(MetaData.builder().id(wildcard.getId()).build());
        verify(dubbo).refresh();
        verify(grpc).refresh();
        verifyNoMoreInteractions(dubbo, grpc);
    }

    @Test
    void testDeleteWithoutIdentityLeavesSubscribedMetadataIntact() {
        MetaDataHandler grpc = handler("grpc");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(grpc));
        MetaData data = MetaData.builder().id("1").rpcType("grpc").path("/echo").build();
        subscriber.onSubscribe(data);
        clearInvocations(grpc);

        subscriber.unSubscribe(new MetaData());
        verifyNoInteractions(grpc);

        subscriber.unSubscribe(MetaData.builder().id(data.getId()).build());
        verify(grpc).remove(data);
    }

    @Test
    void testTypedPathDeleteOnlyResolvesTheMatchingProtocol() {
        MetaDataHandler grpc = handler("grpc");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(grpc));
        MetaData data = MetaData.builder().id("1").rpcType("grpc").path("/echo").build();
        subscriber.onSubscribe(data);
        clearInvocations(grpc);

        subscriber.unSubscribe(MetaData.builder().path(data.getPath()).rpcType("dubbo").build());
        verifyNoInteractions(grpc);

        subscriber.unSubscribe(MetaData.builder().path(data.getPath()).rpcType("grpc").build());
        verify(grpc).remove(data);
        subscriber.unSubscribe(MetaData.builder().id(data.getId()).build());
        verifyNoMoreInteractions(grpc);
    }

    @Test
    void testFailedPartialRemovalCanBeRetried() {
        MetaDataHandler grpc = handler("grpc");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(grpc));
        MetaData data = MetaData.builder().id("1").rpcType("grpc").path("/echo").build();
        subscriber.onSubscribe(data);
        subscriber.unSubscribe(MetaData.builder().id("1").rpcType("other").build());
        doThrow(new IllegalStateException("cleanup failed")).doNothing().when(grpc).remove(data);

        MetaData event = MetaData.builder().id("1").build();
        assertThrows(IllegalStateException.class, () -> subscriber.unSubscribe(event));
        subscriber.unSubscribe(event);
        subscriber.unSubscribe(event);
        verify(grpc, times(2)).remove(data);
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
}
