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

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.DelayQueue;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link TimingWheel}.
 */
final class TimingWheelTest {

    private static final long TICK_MS = 10L;

    private static final int WHEEL_SIZE = 4;

    private static final long START_MS = 107L;

    private AtomicInteger taskCounter;

    private DelayQueue<TimerTaskList> delayQueue;

    private TimingWheel timingWheel;

    @BeforeEach
    void setUp() {
        taskCounter = new AtomicInteger(0);
        delayQueue = new DelayQueue<>();
        // startMs 107 aligns currentTime to 100, interval = 40 -> current wheel covers [110, 140)
        timingWheel = new TimingWheel(TICK_MS, WHEEL_SIZE, START_MS, taskCounter, delayQueue);
    }

    @Test
    void testRejectsCancelledTaskEntry() {
        NoopTimerTask task = new NoopTimerTask(20L);
        TimerTaskList.TimerTaskEntry entry = new TimerTaskList.TimerTaskEntry(null, task, 120L);
        task.cancel();

        assertTrue(entry.cancelled());
        assertFalse(timingWheel.add(entry));
        assertEquals(0, taskCounter.get());
        assertTrue(delayQueue.isEmpty());
    }

    @Test
    void testReturnsFalseForAlreadyExpiredEntries() {
        // currentTime is aligned to 100, so anything < 110 is expired for this wheel
        TimerTaskList.TimerTaskEntry beforeCurrent = entryAt(99L);
        TimerTaskList.TimerTaskEntry withinCurrentTick = entryAt(109L);

        assertFalse(timingWheel.add(beforeCurrent));
        assertFalse(timingWheel.add(withinCurrentTick));
        assertEquals(0, taskCounter.get());
        assertTrue(delayQueue.isEmpty());
    }

    @Test
    void testSharesBucketWithinSameVirtualSlotAndQueuesOnce() {
        TimerTaskList.TimerTaskEntry first = entryAt(112L);
        TimerTaskList.TimerTaskEntry second = entryAt(118L);
        TimerTaskList.TimerTaskEntry nextSlot = entryAt(125L);

        assertTrue(timingWheel.add(first));
        assertTrue(timingWheel.add(second));
        assertTrue(timingWheel.add(nextSlot));

        assertEquals(3, taskCounter.get());
        // 112 and 118 both map to virtualId 11 (expiration 110), 125 maps to virtualId 12 (expiration 120)
        assertEquals(2, delayQueue.size());
    }

    @Test
    void testCascadesIntoMultiLevelOverflowWheelsAndDemotesOnAdvance() {
        // Level 0 covers [110, 140), Level 1 covers [140, 260), Level 2 covers [260, 740)
        TimerTaskList.TimerTaskEntry levelOneEntry = entryAt(155L);
        TimerTaskList.TimerTaskEntry levelTwoEntry = entryAt(335L);

        assertTrue(timingWheel.add(levelOneEntry));
        assertTrue(timingWheel.add(levelTwoEntry));
        assertEquals(2, taskCounter.get());
        assertEquals(2, delayQueue.size());

        // Sub-tick advance (< 110) must not move currentTime
        timingWheel.advanceClock(109L);
        assertFalse(timingWheel.add(entryAt(109L)));

        // Advance past Level 1 bucket expiration (140L -> aligned to 140L)
        timingWheel.advanceClock(145L);
        TimerTaskList earliestBucket = delayQueue.peek();
        assertNotNull(earliestBucket);
        assertEquals(120L, earliestBucket.getExpiration());

        // Flush expired/demoted buckets and re-insert into the base wheel
        List<TimerTaskList> drained = new ArrayList<>();
        while (Objects.nonNull(delayQueue.peek()) && delayQueue.peek().getExpiration() <= 140L) {
            drained.add(delayQueue.poll());
        }
        assertEquals(1, drained.size());

        List<TimerTaskList.TimerTaskEntry> reinserted = new ArrayList<>();
        drained.get(0).flush(entry -> {
            reinserted.add(entry);
            assertTrue(timingWheel.add(entry));
        });
        assertEquals(1, reinserted.size());
        assertEquals(155L, reinserted.get(0).getExpirationMs());
        assertEquals(2, taskCounter.get());

        // Advance to 155L so the demoted task at 155L is now expired (< 150 + 10 = 160)
        timingWheel.advanceClock(155L);
        TimerTaskList demotedBucket = delayQueue.poll();
        assertNotNull(demotedBucket);
        assertEquals(150L, demotedBucket.getExpiration());
        demotedBucket.flush(entry -> assertFalse(timingWheel.add(entry)));
    }

    private TimerTaskList.TimerTaskEntry entryAt(final long expirationMs) {
        return new TimerTaskList.TimerTaskEntry(null, new NoopTimerTask(expirationMs), expirationMs);
    }

    private static final class NoopTimerTask extends TimerTask {

        private NoopTimerTask(final long delayMs) {
            super(delayMs);
        }

        @Override
        public void run(final TaskEntity taskEntity) {
        }
    }
}
