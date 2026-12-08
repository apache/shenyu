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

package org.apache.shenyu.plugin.base.alert;

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.AlarmContent;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.context.ApplicationContext;
import org.springframework.context.support.GenericApplicationContext;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.Collections;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.Mockito.timeout;
import static org.mockito.Mockito.verify;

/**
 * Tests for {@link AlarmSender}.
 */
@ExtendWith(MockitoExtension.class)
public final class AlarmSenderTest {

    private static final String GATEWAY_NAMESPACE = "gateway-namespace";

    private static final String CALLER_NAMESPACE = "caller-namespace";

    private static final long SEND_TIMEOUT_MILLIS = 5000L;

    @Mock
    private AlarmService alarmService;

    private ApplicationContext previousContext;

    private GenericApplicationContext applicationContext;

    @BeforeEach
    public void setUp() {
        previousContext = SpringBeanUtils.getInstance().getApplicationContext();
        ShenyuConfig shenyuConfig = new ShenyuConfig();
        shenyuConfig.setNamespace(GATEWAY_NAMESPACE);
        applicationContext = new GenericApplicationContext();
        applicationContext.registerBean(ShenyuConfig.class, () -> shenyuConfig);
        applicationContext.registerBean(AlarmService.class, () -> alarmService);
        applicationContext.refresh();
        SpringBeanUtils.getInstance().setApplicationContext(applicationContext);
        resetSenderState();
    }

    @AfterEach
    public void tearDown() {
        resetSenderState();
        SpringBeanUtils.getInstance().setApplicationContext(previousContext);
        applicationContext.close();
    }

    @Test
    public void testAlarmWithoutNamespaceCarriesTheGatewayNamespace() {
        AlarmSender.alarmMediumCritical("title", "content", Collections.emptyMap());

        assertEquals(GATEWAY_NAMESPACE, sentContent().getNamespaceId());
    }

    @Test
    public void testAlarmKeepsTheNamespaceOfTheContent() {
        AlarmContent content = new AlarmContent.Builder().namespaceId(CALLER_NAMESPACE).build();

        AlarmSender.alarm(content);

        assertEquals(CALLER_NAMESPACE, sentContent().getNamespaceId());
    }

    private AlarmContent sentContent() {
        ArgumentCaptor<AlarmContent> captor = ArgumentCaptor.forClass(AlarmContent.class);
        verify(alarmService, timeout(SEND_TIMEOUT_MILLIS)).alarm(captor.capture());
        return captor.getValue();
    }

    // AlarmSender keeps its collaborators and the namespace in static fields across alarms.
    private static void resetSenderState() {
        ReflectionTestUtils.setField(AlarmSender.class, "alarmService", null);
        ReflectionTestUtils.setField(AlarmSender.class, "enabled", null);
        ReflectionTestUtils.setField(AlarmSender.class, "namespaceId", null);
    }
}
