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

package org.apache.shenyu.sync.data.http.refresh;

import org.apache.shenyu.common.dto.ConfigData;
import org.apache.shenyu.common.utils.InitialSyncApplication;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Signal;
import org.slf4j.Logger;

import java.util.List;
import java.util.Objects;
import java.util.concurrent.CompletableFuture;
import java.util.function.Consumer;

/**
 * Coordinates application confirmation and bounded retry backoff for HTTP snapshots.
 * Polls during deferred work advertise the group as unapplied until completion confirms the digest.
 * Subscriber runtime exceptions join the tracked failure. Errors propagate to the caller.
 *
 * @param <T> the snapshot row type
 */
final class ConfirmedSnapshotTracker<T> {

    private static final int INITIAL_RETRY_SECONDS = 5;

    private static final int MAX_RETRY_SECONDS = 60;

    private final Logger log;

    private final String groupLabel;

    // Deferred completion and the next delivery must agree on which snapshot is in flight.
    private final Object applicationLock = new Object();

    private volatile ConfigData<T> appliedConfig;

    // Zero once applied. Polls during an in-flight attempt share the same delay.
    private volatile int recoveryDelaySeconds;

    private String attemptedDigest;

    private boolean applying;

    ConfirmedSnapshotTracker(final Logger log, final String groupLabel) {
        this.log = log;
        this.groupLabel = groupLabel;
    }

    boolean apply(final ConfigData<T> result, final Consumer<List<T>> applier) {
        synchronized (applicationLock) {
            if (applying) {
                DataRefreshFactory.observe(Signal.IN_FLIGHT, 0);
                return false;
            }
            if (!shouldApply(result)) {
                DataRefreshFactory.observe(Signal.UNCHANGED, 0);
                return false;
            }
            // Even a rejected snapshot can already have changed some rows in the subscriber.
            applying = true;
            recoveryDelaySeconds = recoveryDelaySeconds > 0 && Objects.equals(attemptedDigest, result.getMd5())
                    ? Math.min(MAX_RETRY_SECONDS, recoveryDelaySeconds * 2) : INITIAL_RETRY_SECONDS;
            attemptedDigest = result.getMd5();
            CompletableFuture<Void> completion = InitialSyncApplication.observe(() -> applySnapshot(result.getData(), applier))
                    .whenComplete((ignored, failure) -> completeSnapshot(result, failure));
            DataRefreshFactory.snapshotApplication(completion);
            return recoveryDelaySeconds == 0;
        }
    }

    private boolean shouldApply(final ConfigData<T> result) {
        // Replay the last good digest too if a partial update needs repair. Admin clocks can differ.
        return recoveryDelaySeconds > 0 || Objects.isNull(appliedConfig) || !Objects.equals(appliedConfig.getMd5(), result.getMd5());
    }

    private void applySnapshot(final List<T> data, final Consumer<List<T>> applier) {
        try {
            applier.accept(data);
        } catch (RuntimeException ex) {
            // Keep any work registered before the throw in the same completion.
            InitialSyncApplication.reportFailure(ex);
        }
    }

    private void completeSnapshot(final ConfigData<T> result, final Throwable failure) {
        synchronized (applicationLock) {
            applying = false;
            if (Objects.nonNull(failure)) {
                log.warn("HTTP {} snapshot application failed, retry delay is {} seconds", groupLabel, recoveryDelaySeconds, failure);
                return;
            }
            appliedConfig = result;
            recoveryDelaySeconds = 0;
            attemptedDigest = null;
        }
    }

    int recoveryDelaySeconds() {
        return recoveryDelaySeconds;
    }

    ConfigData<T> appliedConfig() {
        return appliedConfig;
    }
}
