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

package org.apache.shenyu.common.timer;

import org.junit.jupiter.api.Test;

import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link AbstractRoundTask}.
 */
final class AbstractRoundTaskTest {

    @Test
    void testRunReschedulesOnSuccessAndSwallowsExceptions() {
        Timer timer = mock(Timer.class);
        TaskEntity taskEntity = mock(TaskEntity.class);
        AtomicInteger invocations = new AtomicInteger();

        AbstractRoundTask task = new AbstractRoundTask("health-check", 20L) {
            @Override
            public void doRun(final String key, final TimerTask timerTask) {
                assertEquals("health-check", key);
                if (invocations.incrementAndGet() == 2) {
                    throw new IllegalStateException("transient failure");
                }
            }
        };

        when(taskEntity.getTimer()).thenReturn(timer);
        when(taskEntity.getTimerTask()).thenReturn(task);
        when(taskEntity.cancelled()).thenReturn(false);

        task.run(taskEntity);
        task.run(taskEntity);
        task.run(taskEntity);

        assertEquals(3, invocations.get());
        verify(timer, times(3)).add(task);
    }

    @Test
    void testSkipsExecutionAndRescheduleWhenCancelledOrDetached() {
        Timer timer = mock(Timer.class);
        TaskEntity cancelledEntity = mock(TaskEntity.class);
        AtomicInteger invocations = new AtomicInteger();

        AbstractRoundTask task = new AbstractRoundTask("cancelled-round", 10L) {
            @Override
            public void doRun(final String key, final TimerTask timerTask) {
                invocations.incrementAndGet();
            }
        };

        when(cancelledEntity.getTimer()).thenReturn(timer);
        when(cancelledEntity.getTimerTask()).thenReturn(task);
        when(cancelledEntity.cancelled()).thenReturn(true);
        task.run(cancelledEntity);

        TaskEntity missingTimerEntity = mock(TaskEntity.class);
        when(missingTimerEntity.cancelled()).thenReturn(false);
        when(missingTimerEntity.getTimer()).thenReturn(null);
        when(missingTimerEntity.getTimerTask()).thenReturn(task);
        task.run(missingTimerEntity);

        TaskEntity missingTaskEntity = mock(TaskEntity.class);
        when(missingTaskEntity.cancelled()).thenReturn(false);
        when(missingTaskEntity.getTimer()).thenReturn(timer);
        when(missingTaskEntity.getTimerTask()).thenReturn(null);
        task.run(missingTaskEntity);

        assertEquals(2, invocations.get());
        verify(timer, never()).add(task);
    }

    @Test
    void testExecutesPeriodicallyOnHierarchicalWheelTimerUntilCancelled() throws InterruptedException {
        HierarchicalWheelTimer wheelTimer = new HierarchicalWheelTimer("round-task-test", 5L, 8, 1L);
        CountDownLatch threeRounds = new CountDownLatch(3);
        try {
            AbstractRoundTask roundTask = new AbstractRoundTask("periodic", 10L) {
                @Override
                public void doRun(final String key, final TimerTask timerTask) {
                    threeRounds.countDown();
                    if (threeRounds.getCount() == 0L) {
                        timerTask.cancel();
                    }
                }
            };
            wheelTimer.add(roundTask);
            assertTrue(threeRounds.await(5L, TimeUnit.SECONDS));
        } finally {
            wheelTimer.shutdown();
        }
    }
}
