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

package org.apache.shenyu.plugin.sync.data.websocket.handler;

import com.google.gson.Gson;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamDataSubscriber;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamKey;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.InOrder;

import java.util.Arrays;
import java.util.Collections;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.verifyNoMoreInteractions;

public final class DiscoveryUpstreamDataHandlerTest {

    @Test
    public void testDoRefresh() {
        DiscoveryUpstreamDataSubscriber firstSubscriber = mock(DiscoveryUpstreamDataSubscriber.class);
        DiscoveryUpstreamDataSubscriber secondSubscriber = mock(DiscoveryUpstreamDataSubscriber.class);
        DiscoveryUpstreamDataHandler handler = new DiscoveryUpstreamDataHandler(Arrays.asList(firstSubscriber, secondSubscriber));
        DiscoverySyncData firstSelector = new DiscoverySyncData();
        firstSelector.setSelectorId("first");
        DiscoverySyncData secondSelector = new DiscoverySyncData();
        secondSelector.setSelectorId("second");

        handler.doRefresh(Collections.singletonList(firstSelector));
        handler.doRefresh(Collections.singletonList(secondSelector));

        InOrder inOrder = inOrder(firstSubscriber, secondSubscriber);
        inOrder.verify(firstSubscriber).refresh();
        inOrder.verify(secondSubscriber).refresh();
        inOrder.verify(firstSubscriber).onSubscribe(firstSelector);
        inOrder.verify(secondSubscriber).onSubscribe(firstSelector);
        inOrder.verify(firstSubscriber).refresh();
        inOrder.verify(secondSubscriber).refresh();
        inOrder.verify(firstSubscriber).onSubscribe(secondSelector);
        inOrder.verify(secondSubscriber).onSubscribe(secondSelector);
        verifyNoMoreInteractions(firstSubscriber, secondSubscriber);
    }

    @Test
    public void testDoDeleteUsesSelectorIdentity() {
        DiscoveryUpstreamDataSubscriber subscriber = mock(DiscoveryUpstreamDataSubscriber.class);
        DiscoverySyncData data = new DiscoverySyncData();
        data.setPluginName("tcp");
        data.setSelectorId("selector-id");
        data.setSelectorName("selector-name");
        DiscoveryUpstreamDataHandler handler = new DiscoveryUpstreamDataHandler(Collections.singletonList(subscriber));

        handler.doDelete(Collections.singletonList(data));

        verify(subscriber).unSubscribe(new DiscoveryUpstreamKey("tcp", "selector-id", "selector-name"));
    }

    @Test
    public void testConvert() {
        DiscoveryUpstreamDataHandler handler = new DiscoveryUpstreamDataHandler(Collections.emptyList());
        DiscoverySyncData data = discoveryData("divide", "sel-1", "selector-one");
        List<DiscoverySyncData> converted = handler.convert(new Gson().toJson(Collections.singletonList(data)));
        assertEquals(1, converted.size());
        assertEquals("divide", converted.get(0).getPluginName());
        assertEquals("sel-1", converted.get(0).getSelectorId());
        assertEquals("selector-one", converted.get(0).getSelectorName());

        assertTrue(handler.convert("[]").isEmpty());
        assertNull(handler.convert("null"));
    }

    @Test
    public void testDoUpdate() {
        DiscoveryUpstreamDataSubscriber first = mock(DiscoveryUpstreamDataSubscriber.class);
        DiscoveryUpstreamDataSubscriber second = mock(DiscoveryUpstreamDataSubscriber.class);
        DiscoveryUpstreamDataHandler handler = new DiscoveryUpstreamDataHandler(Arrays.asList(first, second));
        DiscoverySyncData data = discoveryData("http", "sel-2", "selector-two");

        handler.doUpdate(Collections.singletonList(data));

        verify(first).onSubscribe(data);
        verify(second).onSubscribe(data);
        verifyNoMoreInteractions(first, second);
    }

    @ParameterizedTest
    @ValueSource(strings = {"MYSELF", "REFRESH"})
    void testHandleRefreshEventsWithEmptyAndNonEmptyPayloads(final String eventType) {
        DiscoveryUpstreamDataSubscriber subscriber = mock(DiscoveryUpstreamDataSubscriber.class);
        DiscoveryUpstreamDataHandler handler = new DiscoveryUpstreamDataHandler(Collections.singletonList(subscriber));
        DiscoverySyncData data = discoveryData("tcp", "sel-1", "sel-name");

        handler.handle(new Gson().toJson(Collections.singletonList(data)), eventType);
        handler.handle("[]", eventType);

        InOrder order = inOrder(subscriber);
        order.verify(subscriber).refresh();
        order.verify(subscriber).onSubscribe(argThat(item -> "tcp".equals(item.getPluginName())
                && "sel-1".equals(item.getSelectorId()) && "sel-name".equals(item.getSelectorName())));
        order.verify(subscriber).refresh();
        verifyNoMoreInteractions(subscriber);
    }

    @ParameterizedTest
    @ValueSource(strings = {"UPDATE", "CREATE"})
    void testHandleUpdateAndCreateEvents(final String eventType) {
        DiscoveryUpstreamDataSubscriber subscriber = mock(DiscoveryUpstreamDataSubscriber.class);
        DiscoveryUpstreamDataHandler handler = new DiscoveryUpstreamDataHandler(Collections.singletonList(subscriber));
        DiscoverySyncData data = discoveryData("divide", "sel-1", "sel-name");

        handler.handle(new Gson().toJson(Collections.singletonList(data)), eventType);

        verify(subscriber).onSubscribe(argThat(item -> "divide".equals(item.getPluginName())
                && "sel-1".equals(item.getSelectorId()) && "sel-name".equals(item.getSelectorName())));
        verifyNoMoreInteractions(subscriber);
    }

    @Test
    void testHandleDeleteEvent() {
        DiscoveryUpstreamDataSubscriber subscriber = mock(DiscoveryUpstreamDataSubscriber.class);
        DiscoveryUpstreamDataHandler handler = new DiscoveryUpstreamDataHandler(Collections.singletonList(subscriber));
        DiscoverySyncData data = discoveryData("tcp", "sel-9", "sel-nine");

        handler.handle(new Gson().toJson(Collections.singletonList(data)), "DELETE");

        verify(subscriber).unSubscribe(new DiscoveryUpstreamKey("tcp", "sel-9", "sel-nine"));
        verifyNoMoreInteractions(subscriber);
    }

    @ParameterizedTest
    @ValueSource(strings = {"UPDATE", "CREATE", "DELETE"})
    void testHandleEmptyMutationEventsDoNotTouchSubscriber(final String eventType) {
        DiscoveryUpstreamDataSubscriber subscriber = mock(DiscoveryUpstreamDataSubscriber.class);
        DiscoveryUpstreamDataHandler handler = new DiscoveryUpstreamDataHandler(Collections.singletonList(subscriber));

        handler.handle("[]", eventType);

        verifyNoInteractions(subscriber);
    }

    @Test
    void testHandleRunningModeUnknownEventAndSnapshotRejection() {
        DiscoveryUpstreamDataSubscriber subscriber = mock(DiscoveryUpstreamDataSubscriber.class);
        DiscoveryUpstreamDataHandler handler = new DiscoveryUpstreamDataHandler(Collections.singletonList(subscriber));

        handler.handle(new Gson().toJson(Collections.singletonList(discoveryData("tcp", "s", "n"))), "RUNNING_MODE");
        verifyNoInteractions(subscriber);

        assertThrows(ShenyuException.class, () -> handler.handle("[]", "UNKNOWN"));
        IllegalArgumentException unsupportedEx = assertThrows(IllegalArgumentException.class,
                () -> handler.handleSnapshot("[]", "ns-1"));
        assertEquals("Namespace snapshots are supported only for plugins, selectors and rules", unsupportedEx.getMessage());
        IllegalArgumentException nullPayloadEx = assertThrows(IllegalArgumentException.class,
                () -> handler.handleSnapshot("null", "ns-1"));
        assertEquals("A snapshot must contain a data array", nullPayloadEx.getMessage());
        verifyNoInteractions(subscriber);
    }

    private DiscoverySyncData discoveryData(final String pluginName, final String selectorId, final String selectorName) {
        DiscoverySyncData data = new DiscoverySyncData();
        data.setPluginName(pluginName);
        data.setSelectorId(selectorId);
        data.setSelectorName(selectorName);
        return data;
    }
}
