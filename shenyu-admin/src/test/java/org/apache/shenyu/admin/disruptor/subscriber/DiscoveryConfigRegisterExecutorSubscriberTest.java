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

package org.apache.shenyu.admin.disruptor.subscriber;

import org.apache.shenyu.admin.service.DiscoveryService;
import org.apache.shenyu.register.common.dto.DiscoveryConfigRegisterDTO;
import org.apache.shenyu.register.common.type.DataType;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;

import java.lang.reflect.Field;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;

/**
 * Test cases for {@link DiscoveryConfigRegisterExecutorSubscriber}.
 */
@ExtendWith(MockitoExtension.class)
class DiscoveryConfigRegisterExecutorSubscriberTest {

    @Mock
    private DiscoveryService discoveryService;

    private DiscoveryConfigRegisterExecutorSubscriber subscriber;

    @BeforeEach
    void setUp() {
        subscriber = new DiscoveryConfigRegisterExecutorSubscriber(discoveryService);
    }

    @AfterEach
    void tearDown() {
        subscriber.close();
    }

    @Test
    void testGetType() {
        assertEquals(DataType.DISCOVERY_CONFIG, subscriber.getType());
    }

    @Test
    void testExecutorWithEmptyList() {
        List<DiscoveryConfigRegisterDTO> list = new ArrayList<>();
        subscriber.executor(list);

        await().atMost(Duration.ofSeconds(5))
                .untilAsserted(() -> verify(discoveryService, times(0)).registerDiscoveryConfig(any()));
    }

    @Test
    void testExecutorWithSingleData() {
        List<DiscoveryConfigRegisterDTO> list = new ArrayList<>();
        DiscoveryConfigRegisterDTO dto = new DiscoveryConfigRegisterDTO();
        dto.setName("test-discovery");
        dto.setDiscoveryType("eureka");
        list.add(dto);

        subscriber.executor(list);

        await().atMost(Duration.ofSeconds(5))
                .untilAsserted(() -> verify(discoveryService, times(1)).registerDiscoveryConfig(any(DiscoveryConfigRegisterDTO.class)));
    }

    @Test
    void testExecutorWithMultipleData() {
        List<DiscoveryConfigRegisterDTO> list = new ArrayList<>();
        DiscoveryConfigRegisterDTO dto1 = new DiscoveryConfigRegisterDTO();
        dto1.setName("test-discovery-1");
        dto1.setDiscoveryType("eureka");
        list.add(dto1);

        DiscoveryConfigRegisterDTO dto2 = new DiscoveryConfigRegisterDTO();
        dto2.setName("test-discovery-2");
        dto2.setDiscoveryType("nacos");
        list.add(dto2);

        subscriber.executor(list);

        await().atMost(Duration.ofSeconds(5))
                .untilAsserted(() -> verify(discoveryService, times(2)).registerDiscoveryConfig(any(DiscoveryConfigRegisterDTO.class)));
    }

    @Test
    void testExecutorWithException() {
        List<DiscoveryConfigRegisterDTO> list = new ArrayList<>();
        DiscoveryConfigRegisterDTO dto = new DiscoveryConfigRegisterDTO();
        dto.setName("test-discovery");
        dto.setDiscoveryType("eureka");
        list.add(dto);

        doThrow(new RuntimeException("Test exception")).when(discoveryService).registerDiscoveryConfig(any());

        subscriber.executor(list);

        await().atMost(Duration.ofSeconds(5))
                .untilAsserted(() -> verify(discoveryService, times(1)).registerDiscoveryConfig(any(DiscoveryConfigRegisterDTO.class)));
    }

    @Test
    void testCloseCancelsPendingDelayedTask() throws Exception {
        final ScheduledExecutorService executorService = getExecutorService(subscriber);
        DiscoveryConfigRegisterDTO dto = new DiscoveryConfigRegisterDTO();
        dto.setName("test-discovery-pending");
        dto.setDiscoveryType("eureka");
        subscriber.executor(Collections.singletonList(dto));

        subscriber.close();

        assertTrue(executorService.isShutdown());
        assertTrue(executorService.isTerminated());
        verify(discoveryService, times(0)).registerDiscoveryConfig(any(DiscoveryConfigRegisterDTO.class));
    }

    @Test
    void testCloseAllowsInFlightTaskToFinishAndIgnoresSubsequentSubmissions() throws Exception {
        final DiscoveryConfigRegisterExecutorSubscriber immediateSubscriber =
                new DiscoveryConfigRegisterExecutorSubscriber(discoveryService, 0L, 5000L);
        final ScheduledExecutorService executorService = getExecutorService(immediateSubscriber);
        final CountDownLatch taskStarted = new CountDownLatch(1);
        final CountDownLatch allowFinish = new CountDownLatch(1);
        final AtomicBoolean interrupted = new AtomicBoolean(false);
        final AtomicBoolean completed = new AtomicBoolean(false);
        doAnswer(invocation -> {
            taskStarted.countDown();
            try {
                assertTrue(allowFinish.await(5, TimeUnit.SECONDS));
                completed.set(true);
            } catch (InterruptedException ex) {
                interrupted.set(true);
                Thread.currentThread().interrupt();
            }
            return null;
        }).when(discoveryService).registerDiscoveryConfig(any(DiscoveryConfigRegisterDTO.class));

        ExecutorService closeExecutor = Executors.newSingleThreadExecutor();
        try {
            DiscoveryConfigRegisterDTO inFlightDto = new DiscoveryConfigRegisterDTO();
            inFlightDto.setName("in-flight");
            inFlightDto.setDiscoveryType("eureka");
            immediateSubscriber.executor(Collections.singletonList(inFlightDto));
            assertTrue(taskStarted.await(5, TimeUnit.SECONDS));

            final Future<?> closeFuture = closeExecutor.submit(immediateSubscriber::close);
            await().atMost(Duration.ofSeconds(5)).until(executorService::isShutdown);
            assertFalse(executorService.isTerminated());

            DiscoveryConfigRegisterDTO postShutdownDto = new DiscoveryConfigRegisterDTO();
            postShutdownDto.setName("post-shutdown");
            postShutdownDto.setDiscoveryType("eureka");
            assertDoesNotThrow(() -> immediateSubscriber.executor(Collections.singletonList(postShutdownDto)));

            allowFinish.countDown();
            closeFuture.get(5, TimeUnit.SECONDS);

            assertFalse(interrupted.get());
            assertTrue(completed.get());
            assertTrue(executorService.isTerminated());
            verify(discoveryService, times(1)).registerDiscoveryConfig(any(DiscoveryConfigRegisterDTO.class));
        } finally {
            allowFinish.countDown();
            immediateSubscriber.close();
            closeExecutor.shutdownNow();
            assertTrue(closeExecutor.awaitTermination(5, TimeUnit.SECONDS));
        }
    }

    @Test
    void testCloseForcesShutdownWhenInFlightTaskExceedsGracePeriod() throws Exception {
        final DiscoveryConfigRegisterExecutorSubscriber shortGraceSubscriber =
                new DiscoveryConfigRegisterExecutorSubscriber(discoveryService, 0L, 100L);
        final ScheduledExecutorService executorService = getExecutorService(shortGraceSubscriber);
        final CountDownLatch taskStarted = new CountDownLatch(1);
        final CountDownLatch interruptedLatch = new CountDownLatch(1);
        doAnswer(invocation -> {
            taskStarted.countDown();
            try {
                new CountDownLatch(1).await();
            } catch (InterruptedException ex) {
                interruptedLatch.countDown();
                Thread.currentThread().interrupt();
            }
            return null;
        }).when(discoveryService).registerDiscoveryConfig(any(DiscoveryConfigRegisterDTO.class));

        try {
            DiscoveryConfigRegisterDTO stuckDto = new DiscoveryConfigRegisterDTO();
            stuckDto.setName("stuck");
            stuckDto.setDiscoveryType("eureka");
            shortGraceSubscriber.executor(Collections.singletonList(stuckDto));
            assertTrue(taskStarted.await(5, TimeUnit.SECONDS));

            shortGraceSubscriber.close();

            assertTrue(interruptedLatch.await(5, TimeUnit.SECONDS));
            assertTrue(executorService.isShutdown());
        } finally {
            shortGraceSubscriber.close();
        }
    }

    private ScheduledExecutorService getExecutorService(final DiscoveryConfigRegisterExecutorSubscriber target) throws Exception {
        Field executorField = DiscoveryConfigRegisterExecutorSubscriber.class.getDeclaredField("executorService");
        executorField.setAccessible(true);
        return (ScheduledExecutorService) executorField.get(target);
    }
}
