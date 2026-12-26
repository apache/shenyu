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

import org.springframework.test.util.ReflectionTestUtils;

import java.util.concurrent.RunnableScheduledFuture;
import java.util.concurrent.ScheduledThreadPoolExecutor;

import static org.junit.jupiter.api.Assertions.assertTrue;

/** Runs the subscriber's scheduled task without waiting for the initial delay. */
final class HeartbeatTestSupport {

    private HeartbeatTestSupport() {
    }

    static ScheduledThreadPoolExecutor executor(final ShenyuClientURIExecutorSubscriber subscriber) {
        return (ScheduledThreadPoolExecutor) ReflectionTestUtils.getField(subscriber, "executor");
    }

    static RunnableScheduledFuture<?> runHeartbeat(final ShenyuClientURIExecutorSubscriber subscriber) {
        ScheduledThreadPoolExecutor executor = executor(subscriber);
        RunnableScheduledFuture<?> heartbeat = (RunnableScheduledFuture<?>) executor.getQueue().iterator().next();
        assertTrue(executor.getQueue().remove(heartbeat));
        heartbeat.run();
        return heartbeat;
    }
}
