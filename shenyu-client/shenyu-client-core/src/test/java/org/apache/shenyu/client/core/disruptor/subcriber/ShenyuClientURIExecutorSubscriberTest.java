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

package org.apache.shenyu.client.core.disruptor.subcriber;

import org.apache.shenyu.client.core.shutdown.ShenyuClientShutdownHook;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.timer.TaskEntity;
import org.apache.shenyu.common.timer.Timer;
import org.apache.shenyu.common.timer.TimerTask;
import org.apache.shenyu.common.timer.WheelTimerFactory;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.SystemInfoUtils;
import org.apache.shenyu.register.client.api.ShenyuClientRegisterRepository;
import org.apache.shenyu.register.client.http.HttpClientRegisterRepository;
import org.apache.shenyu.register.client.http.utils.RuntimeUtils;
import org.apache.shenyu.register.common.config.ShenyuRegisterCenterConfig;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;
import org.apache.shenyu.register.common.enums.EventType;
import org.apache.shenyu.register.common.type.DataType;
import org.apache.shenyu.register.common.utils.RegisterUtils;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedStatic;
import org.springframework.test.util.ReflectionTestUtils;

import java.io.IOException;
import java.lang.reflect.Field;
import java.net.ServerSocket;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.List;
import java.util.Optional;
import java.util.Properties;
import java.util.concurrent.RunnableScheduledFuture;
import java.util.concurrent.ScheduledThreadPoolExecutor;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test for {@link ShenyuClientURIExecutorSubscriber}.
 */
public class ShenyuClientURIExecutorSubscriberTest {

    private ShenyuClientRegisterRepository shenyuClientRegisterRepository;

    private ShenyuClientURIExecutorSubscriber executorSubscriber;

    @BeforeEach
    public void setUp() {
        shenyuClientRegisterRepository = mock(ShenyuClientRegisterRepository.class);
        executorSubscriber = new ShenyuClientURIExecutorSubscriber(shenyuClientRegisterRepository);

        // set properties to avoid NullPointerException
        Properties properties = new Properties();
        ShenyuClientShutdownHook.set(shenyuClientRegisterRepository, properties);
    }

    @Test
    public void testGetType() {
        DataType expected = DataType.URI;
        DataType actual = executorSubscriber.getType();
        assertEquals(expected, actual);
    }

    @Test
    public void testExecutorWithEmptyData() {
        Collection<URIRegisterDTO> dataList = new ArrayList<>();
        executorSubscriber.executor(dataList);

        verify(shenyuClientRegisterRepository, never()).persistApiDoc(any());
    }

    @Test
    public void testExecutorValidData() throws IOException {
        try (ServerSocket socket = new ServerSocket(0)) {
            Collection<URIRegisterDTO> uriRegisterDTOList = new ArrayList<>();
            URIRegisterDTO uriRegisterDTO = URIRegisterDTO.builder()
                    .protocol("http")
                    .contextPath("/test")
                    .rpcType("http")
                    .host("localhost")
                    .eventType(EventType.REGISTER)
                    .port(socket.getLocalPort())
                    .build();
            uriRegisterDTOList.add(uriRegisterDTO);

            executorSubscriber.executor(uriRegisterDTOList);
            verify(shenyuClientRegisterRepository, times(1)).persistURI(uriRegisterDTO);
        }
    }

    @Test
    public void testOfflineFailureStillShutsDownHeartbeatExecutor() throws Exception {
        URIRegisterDTO uriRegisterDTO = URIRegisterDTO.builder().host("localhost").port(9527).build();
        doThrow(new RuntimeException("offline failed")).when(shenyuClientRegisterRepository).offline(any());

        assertThrows(RuntimeException.class, () -> executorSubscriber.offlineAndShutdown(uriRegisterDTO));

        Field executorField = ShenyuClientURIExecutorSubscriber.class.getDeclaredField("executor");
        executorField.setAccessible(true);
        ScheduledThreadPoolExecutor executor = (ScheduledThreadPoolExecutor) executorField.get(executorSubscriber);
        assertTrue(executor.isShutdown());
    }

    @Test
    public void testExecutorDeduplicatesSameUri() throws Exception {
        try (ServerSocket socket = new ServerSocket(0)) {
            int port = socket.getLocalPort();
            URIRegisterDTO first = buildUriRegisterDTO(port);
            URIRegisterDTO second = buildUriRegisterDTO(port);

            executorSubscriber.executor(Collections.singletonList(first));
            executorSubscriber.executor(Collections.singletonList(second));

            // registration is always persisted, but the heartbeat list must not duplicate
            verify(shenyuClientRegisterRepository, times(2)).persistURI(any(URIRegisterDTO.class));
            assertEquals(1, registeredUris(executorSubscriber).size());
        }
    }

    @Test
    public void testExecutorKeepsDifferentUris() throws Exception {
        try (ServerSocket firstSocket = new ServerSocket(0);
             ServerSocket secondSocket = new ServerSocket(0)) {
            executorSubscriber.executor(Collections.singletonList(buildUriRegisterDTO(firstSocket.getLocalPort())));
            executorSubscriber.executor(Collections.singletonList(buildUriRegisterDTO(secondSocket.getLocalPort())));

            assertEquals(2, registeredUris(executorSubscriber).size());
        }
    }

    @Test
    public void testUriListIsInstanceScoped() throws Exception {
        ShenyuClientURIExecutorSubscriber otherSubscriber = new ShenyuClientURIExecutorSubscriber(mock(ShenyuClientRegisterRepository.class));
        try (ServerSocket socket = new ServerSocket(0)) {
            executorSubscriber.executor(Collections.singletonList(buildUriRegisterDTO(socket.getLocalPort())));

            // URIs registered through one subscriber instance must not leak into another instance
            assertEquals(1, registeredUris(executorSubscriber).size());
            assertTrue(registeredUris(otherSubscriber).isEmpty());
        }
    }

    @Test
    public void testHeartbeatDoesNotTurnPendingRegistrationRetryIntoHeartbeat() throws Exception {
        final Timer timer = mock(Timer.class);
        try (ServerSocket socket = new ServerSocket(0);
             MockedStatic<WheelTimerFactory> timers = mockStatic(WheelTimerFactory.class);
             MockedStatic<RegisterUtils> registerUtils = mockStatic(RegisterUtils.class);
             MockedStatic<RuntimeUtils> runtimeUtils = mockStatic(RuntimeUtils.class);
             MockedStatic<SystemInfoUtils> systemInfo = mockStatic(SystemInfoUtils.class)) {
            timers.when(WheelTimerFactory::getSharedTimer).thenReturn(timer);
            runtimeUtils.when(() -> RuntimeUtils.listenByOther(anyInt())).thenReturn(false);
            registerUtils.when(() -> RegisterUtils.doLogin(anyString(), anyString(), anyString())).thenReturn(Optional.of("token"));
            systemInfo.when(SystemInfoUtils::getSystemInfo).thenReturn("{\"bootTime\":1}");
            // Admin is unreachable for the first registration and the first heartbeat, then reachable again
            registerUtils.when(() -> RegisterUtils.doRegister(anyString(), anyString(), anyString(), anyString()))
                    .thenThrow(new IOException("admin unavailable"))
                    .thenAnswer(invocation -> null);
            registerUtils.when(() -> RegisterUtils.doHeartBeat(anyString(), anyString(), anyString(), anyString()))
                    .thenThrow(new IOException("admin unavailable"));
            // offline is stubbed only so that the JVM shutdown hook added by executor() sends nothing after this test
            final HttpClientRegisterRepository repository = spy(new HttpClientRegisterRepository(registerCenterConfig()));
            doNothing().when(repository).offline(any());
            final ShenyuClientURIExecutorSubscriber subscriber = new ShenyuClientURIExecutorSubscriber(repository);
            final ScheduledThreadPoolExecutor heartbeatExecutor = (ScheduledThreadPoolExecutor) ReflectionTestUtils.getField(subscriber, "executor");
            final URIRegisterDTO uri = buildUriRegisterDTO(socket.getLocalPort());
            try {
                subscriber.executor(Collections.singletonList(uri));
                subscriber.start();
                // start() schedules exactly one task, the heartbeat, like in HeartbeatFailureIsolationTest
                final RunnableScheduledFuture<?> heartbeat = (RunnableScheduledFuture<?>) heartbeatExecutor.getQueue().iterator().next();
                heartbeatExecutor.getQueue().remove(heartbeat);
                heartbeat.run();

                assertEquals(EventType.REGISTER, uri.getEventType(), "a heartbeat must not change the URI the subscriber keeps");
                assertNull(uri.getInstanceInfo(), "the instance info belongs to the heartbeat copy, not to the URI the subscriber keeps");
                final ArgumentCaptor<TimerTask> retry = ArgumentCaptor.forClass(TimerTask.class);
                verify(timer).add(retry.capture());
                final TaskEntity entity = mock(TaskEntity.class);
                when(entity.getTimerTask()).thenReturn(retry.getValue());
                retry.getValue().run(entity);
                final ArgumentCaptor<String> registrations = ArgumentCaptor.forClass(String.class);
                registerUtils.verify(() -> RegisterUtils.doRegister(registrations.capture(), anyString(), anyString(), anyString()), times(2));
                assertEquals(EventType.REGISTER, GsonUtils.getInstance().fromJson(registrations.getValue(), URIRegisterDTO.class).getEventType());
            } finally {
                heartbeatExecutor.shutdownNow();
            }
        }
    }

    private ShenyuRegisterCenterConfig registerCenterConfig() {
        Properties properties = new Properties();
        properties.setProperty(Constants.USER_NAME, "admin");
        properties.setProperty(Constants.PASS_WORD, "123456");
        return new ShenyuRegisterCenterConfig("http", "http://localhost:9095", properties);
    }

    private URIRegisterDTO buildUriRegisterDTO(final int port) {
        return URIRegisterDTO.builder().protocol("http").contextPath("/test").rpcType("http")
                .host("localhost").eventType(EventType.REGISTER).namespaceId("test-namespace").port(port).build();
    }

    @SuppressWarnings("unchecked")
    private List<URIRegisterDTO> registeredUris(final ShenyuClientURIExecutorSubscriber subscriber) throws Exception {
        Field field = ShenyuClientURIExecutorSubscriber.class.getDeclaredField("uris");
        field.setAccessible(true);
        return (List<URIRegisterDTO>) field.get(subscriber);
    }
}
