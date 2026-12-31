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

import com.google.gson.JsonSyntaxException;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.InOrder;

import java.util.Collections;

import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verifyNoInteractions;

class AbstractDataHandlerTest {

    private final PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);

    private final AbstractDataHandler<PluginData> handler = new PluginDataHandler(subscriber);

    @ParameterizedTest
    @ValueSource(strings = {"MYSELF", "REFRESH"})
    void testJsonNullRefreshClearsBeforeDeliveringEmptyBatch(final String event) {
        handler.handle("null", event);
        InOrder order = inOrder(subscriber);
        order.verify(subscriber).refreshPluginDataAll(Collections.emptyList());
        order.verify(subscriber).onPluginRefresh(Collections.emptyList());
        order.verifyNoMoreInteractions();
    }

    @ParameterizedTest
    @ValueSource(strings = {"CREATE", "UPDATE", "DELETE"})
    void testJsonNullMutationLeavesCacheUntouched(final String event) {
        handler.handle("null", event);
        verifyNoInteractions(subscriber);
    }

    @Test
    void testMalformedRefreshCannotClearExistingCache() {
        assertThrows(JsonSyntaxException.class, () -> handler.handle("[{}", "MYSELF"));
        verifyNoInteractions(subscriber);
    }
}
