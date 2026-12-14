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

package org.apache.shenyu.plugin.base.utils;

import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Supplier;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests lazy bean initialization and publication.
 */
class BeanHolderTest {

    private static final int THREAD_COUNT = 8;

    private static final long AWAIT_SECONDS = 5L;

    @Test
    void testInitializesBeanOnceAndPublishesSameInstance() {
        AtomicInteger invocations = new AtomicInteger();
        Object expected = new Object();
        Supplier<Object> supplier = () -> {
            invocations.incrementAndGet();
            return expected;
        };
        BeanHolder<Object> holder = new BeanHolder<>(supplier);

        assertTrue(holder.isNull());
        assertSame(expected, holder.get());
        assertSame(expected, holder.get());
        assertFalse(holder.isNull());
        assertEquals(1, invocations.get());
    }

    @Test
    void testRetriesSupplierWhileResultIsNull() {
        AtomicInteger invocations = new AtomicInteger();
        BeanHolder<Object> holder = new BeanHolder<>(() -> {
            invocations.incrementAndGet();
            return null;
        });

        assertTrue(holder.isNull());
        assertNull(holder.get());
        assertNull(holder.get());
        assertTrue(holder.isNull());
        assertEquals(2, invocations.get());
    }

    @Test
    void testConcurrentGetsInitializeOnlyOnce() throws Exception {
        AtomicInteger invocations = new AtomicInteger();
        Object expected = new Object();
        BeanHolder<Object> holder = new BeanHolder<>(() -> {
            invocations.incrementAndGet();
            return expected;
        });
        ExecutorService executor = Executors.newFixedThreadPool(THREAD_COUNT);
        CountDownLatch ready = new CountDownLatch(THREAD_COUNT);
        CountDownLatch start = new CountDownLatch(1);
        List<Future<Object>> futures = new ArrayList<>(THREAD_COUNT);
        try {
            for (int index = 0; index < THREAD_COUNT; index++) {
                futures.add(executor.submit(() -> {
                    ready.countDown();
                    start.await();
                    return holder.get();
                }));
            }
            assertTrue(ready.await(AWAIT_SECONDS, TimeUnit.SECONDS));
            start.countDown();
            for (Future<Object> future : futures) {
                assertSame(expected, future.get(AWAIT_SECONDS, TimeUnit.SECONDS));
            }
            assertEquals(1, invocations.get());
        } finally {
            start.countDown();
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(AWAIT_SECONDS, TimeUnit.SECONDS));
        }
    }
}
