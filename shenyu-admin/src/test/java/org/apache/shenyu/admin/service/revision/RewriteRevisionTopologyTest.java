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

package org.apache.shenyu.admin.service.revision;

import org.apache.shenyu.admin.listener.AiProxySelectorResolverInvalidator;
import org.apache.shenyu.admin.listener.DataChangedListener;
import org.apache.shenyu.admin.listener.RecordLogDataChangedAdapterListener;
import org.apache.shenyu.admin.listener.http.HttpLongPollingDataChangedListener;
import org.apache.shenyu.admin.listener.websocket.WebsocketDataChangedListener;
import org.apache.shenyu.admin.listener.zookeeper.ZookeeperDataChangedListener;
import org.apache.shenyu.admin.mapper.NamespaceRevisionMapper;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.beans.factory.ObjectProvider;

import java.util.Arrays;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

@ExtendWith(MockitoExtension.class)
class RewriteRevisionTopologyTest {

    @Mock
    private ObjectProvider<DataChangedListener> listeners;

    @Mock
    private NamespaceRevisionMapper revisions;

    @Test
    void shouldAllowWebSocketAndLocalListeners() {
        RewriteRevisionTopology topology = topology(mock(WebsocketDataChangedListener.class),
                mock(AiProxySelectorResolverInvalidator.class), mock(RecordLogDataChangedAdapterListener.class));
        assertDoesNotThrow(topology::requireWebsocketOnly);
        assertDoesNotThrow(topology::afterSingletonsInstantiated);
    }

    @Test
    void shouldRejectOtherTransportsAndLocalOnlyContexts() {
        for (DataChangedListener transport : Arrays.asList(mock(HttpLongPollingDataChangedListener.class), mock(ZookeeperDataChangedListener.class))) {
            RewriteRevisionTopology topology = topology(mock(WebsocketDataChangedListener.class), transport);
            assertThrows(IllegalStateException.class, topology::requireWebsocketOnly);
        }
        RewriteRevisionTopology topology = topology(mock(RecordLogDataChangedAdapterListener.class));
        assertThrows(IllegalStateException.class, topology::requireWebsocketOnly);
        when(revisions.scopeCount()).thenReturn(0, 1);
        assertDoesNotThrow(topology::afterSingletonsInstantiated);
        assertThrows(IllegalStateException.class, topology::afterSingletonsInstantiated);
    }

    private RewriteRevisionTopology topology(final DataChangedListener... configuredListeners) {
        when(listeners.stream()).thenAnswer(ignored -> Arrays.stream(configuredListeners));
        return new RewriteRevisionTopology(listeners, revisions);
    }
}
