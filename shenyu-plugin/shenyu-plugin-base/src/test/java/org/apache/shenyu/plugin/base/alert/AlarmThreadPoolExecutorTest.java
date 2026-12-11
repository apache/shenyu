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

import org.apache.shenyu.common.concurrent.MemorySafeTaskQueue;
import org.apache.shenyu.common.concurrent.ShenyuThreadFactory;
import org.apache.shenyu.common.concurrent.ShenyuThreadPoolExecutor;
import org.apache.shenyu.common.constant.Constants;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import java.lang.reflect.Field;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests the shared alarm executor lifecycle and task dispatch.
 */
class AlarmThreadPoolExecutorTest {

    private static final int THREAD_POOL_SIZE = 3;

    private static final long KEEP_ALIVE_SECONDS = 10L;

    private static final long AWAIT_SECONDS = 5L;

    private static ShenyuThreadPoolExecutor productionExecutor;

    private static ShenyuThreadPoolExecutor testExecutor;

    private static Field executorField;

    @BeforeAll
    static void setUp() throws ReflectiveOperationException {
        AlarmThreadPoolExecutor.getInstance();
        executorField = AlarmThreadPoolExecutor.class.getDeclaredField("threadPoolExecutor");
        executorField.setAccessible(true);
        productionExecutor = (ShenyuThreadPoolExecutor) executorField.get(null);
        testExecutor = new ShenyuThreadPoolExecutor(THREAD_POOL_SIZE, THREAD_POOL_SIZE, KEEP_ALIVE_SECONDS,
                TimeUnit.SECONDS, new MemorySafeTaskQueue<>(Constants.THE_256_MB),
                ShenyuThreadFactory.create("alarm-sender", true), new ThreadPoolExecutor.CallerRunsPolicy());
        executorField.set(null, testExecutor);
    }

    @AfterAll
    static void tearDown() throws ReflectiveOperationException, InterruptedException {
        executorField.set(null, productionExecutor);
        testExecutor.shutdownNow();
        assertTrue(testExecutor.awaitTermination(AWAIT_SECONDS, TimeUnit.SECONDS));
    }

    @Test
    void testReturnsSameSingletonInstance() {
        assertSame(AlarmThreadPoolExecutor.getInstance(), AlarmThreadPoolExecutor.getInstance());
    }

    @Test
    void testCreatesConfiguredMemorySafeExecutor() {
        assertEquals(THREAD_POOL_SIZE, productionExecutor.getCorePoolSize());
        assertEquals(THREAD_POOL_SIZE, productionExecutor.getMaximumPoolSize());
        assertEquals(KEEP_ALIVE_SECONDS, productionExecutor.getKeepAliveTime(TimeUnit.SECONDS));
        assertTrue(productionExecutor.getRejectedExecutionHandler() instanceof ThreadPoolExecutor.CallerRunsPolicy);
        assertTrue(productionExecutor.getQueue() instanceof MemorySafeTaskQueue<?>);
        MemorySafeTaskQueue<?> queue = (MemorySafeTaskQueue<?>) productionExecutor.getQueue();
        assertEquals(Constants.THE_256_MB, queue.getMaxFreeMemory());
    }

    @Test
    void testExecutesTaskOnDaemonAlarmThread() throws InterruptedException {
        CountDownLatch completed = new CountDownLatch(1);
        AtomicReference<Thread> worker = new AtomicReference<>();

        AlarmThreadPoolExecutor.getInstance().execute(() -> {
            worker.set(Thread.currentThread());
            completed.countDown();
        });

        assertTrue(completed.await(AWAIT_SECONDS, TimeUnit.SECONDS));
        assertNotNull(worker.get());
        assertTrue(worker.get().isDaemon());
        assertTrue(worker.get().getName().startsWith("shenyu-alarm-sender-"));
    }

    @Test
    void testRejectsNullTask() {
        assertThrows(NullPointerException.class, () -> AlarmThreadPoolExecutor.getInstance().execute(null));
    }
}
