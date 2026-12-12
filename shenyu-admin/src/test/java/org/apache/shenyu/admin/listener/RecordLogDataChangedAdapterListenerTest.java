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

package org.apache.shenyu.admin.listener;

import org.apache.shenyu.admin.mapper.OperationRecordLogMapper;
import org.apache.shenyu.admin.model.entity.OperationRecordLog;
import org.apache.shenyu.admin.model.enums.EventTypeEnum;
import org.apache.shenyu.admin.model.event.AdminDataModelChangedEvent;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;

/**
 * Unit tests for {@link RecordLogDataChangedAdapterListener}.
 */
@ExtendWith(MockitoExtension.class)
public final class RecordLogDataChangedAdapterListenerTest {

    @Mock
    private OperationRecordLogMapper logMapper;

    @Test
    public void testInsertsRecordLogAndMarksEventConsumed() {
        RecordLogDataChangedAdapterListener listener = new RecordLogDataChangedAdapterListener(logMapper);
        AdminDataModelChangedEvent event = new AdminDataModelChangedEvent("after-state", "before-state",
                EventTypeEnum.SELECTOR_CREATE, "admin");

        listener.onApplicationEvent(event);

        ArgumentCaptor<OperationRecordLog> captor = ArgumentCaptor.forClass(OperationRecordLog.class);
        verify(logMapper).insert(captor.capture());
        OperationRecordLog saved = captor.getValue();
        assertEquals(EventTypeEnum.SELECTOR_CREATE.getColor(), saved.getColor());
        assertEquals("CREATE:Selector", saved.getOperationType());
        assertEquals("admin", saved.getOperator());
        assertEquals(event.getDate(), saved.getOperationTime());
        assertEquals("data changed(CREATE:Selector)[before-state = > after-state]", saved.getContext());
        assertTrue(event.isConsumed());
    }

    @Test
    public void testSkipsAlreadyConsumedEvent() {
        RecordLogDataChangedAdapterListener listener = new RecordLogDataChangedAdapterListener(logMapper);
        AdminDataModelChangedEvent event = new AdminDataModelChangedEvent("after", null, EventTypeEnum.CREATE, "admin");
        event.consumed();

        listener.onApplicationEvent(event);

        verify(logMapper, never()).insert(any());
    }
}
