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

package org.apache.shenyu.common.concurrent;

import org.junit.jupiter.api.Test;

import java.util.ArrayDeque;
import java.util.Collections;
import java.util.Queue;
import java.util.concurrent.RejectedExecutionException;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link MemorySafeTaskQueue} and {@link DiscardPolicy}.
 */
final class MemorySafeTaskQueueTest {

    @Test
    void testOfferDelegatesAccordingToExecutorWorkerCapacity() {
        Runnable noop = () -> { };
        MemorySafeTaskQueue<Runnable> queue = new MemorySafeTaskQueue<>(1);
        assertThrows(RejectedExecutionException.class, () -> queue.offer(noop));

        EagerExecutorService executor = mock(EagerExecutorService.class);
        queue.setExecutor(executor);
        assertSame(executor, queue.getExecutor());

        // Idle worker available -> enqueue directly
        when(executor.getPoolSize()).thenReturn(2);
        when(executor.getActiveCount()).thenReturn(1);
        when(executor.getMaximumPoolSize()).thenReturn(4);
        assertTrue(queue.offer(noop));
        assertEquals(1, queue.size());
        queue.clear();

        // All current workers busy, room below maximumPoolSize -> return false to spawn new worker
        when(executor.getPoolSize()).thenReturn(2);
        when(executor.getActiveCount()).thenReturn(2);
        when(executor.getMaximumPoolSize()).thenReturn(4);
        assertFalse(queue.offer(noop));
        assertTrue(queue.isEmpty());

        // Pool already at maximumPoolSize -> enqueue via doOffer
        when(executor.getPoolSize()).thenReturn(4);
        when(executor.getActiveCount()).thenReturn(4);
        when(executor.getMaximumPoolSize()).thenReturn(4);
        assertTrue(queue.offer(noop));
        assertEquals(1, queue.size());
    }

    @Test
    void testCollectionConstructorRetryOfferAndDiscardPolicy() throws InterruptedException {
        Runnable initial = () -> { };
        MemorySafeTaskQueue<Runnable> queue = new MemorySafeTaskQueue<>(Collections.singletonList(initial), 1);
        assertEquals(1, queue.size());

        EagerExecutorService executor = mock(EagerExecutorService.class);
        queue.setExecutor(executor);
        when(executor.isShutdown()).thenReturn(false);
        assertTrue(queue.retryOffer(() -> { }, 50L, TimeUnit.MILLISECONDS));
        assertEquals(2, queue.size());

        when(executor.isShutdown()).thenReturn(true);
        assertThrows(RejectedExecutionException.class, () -> queue.retryOffer(() -> { }, 50L, TimeUnit.MILLISECONDS));

        Queue<String> targetQueue = new ArrayDeque<>();
        targetQueue.offer("existing");
        DiscardPolicy<String> discardPolicy = new DiscardPolicy<>();
        discardPolicy.reject("dropped", targetQueue);
        assertEquals(1, targetQueue.size());
        assertEquals("existing", targetQueue.peek());
    }
}
