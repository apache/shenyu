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

package org.apache.shenyu.plugin.sync.data.websocket.client;

import com.google.gson.JsonElement;
import org.apache.shenyu.common.dto.WebsocketSyncFrame;
import org.apache.shenyu.common.dto.WebsocketSyncFrameV2;
import org.apache.shenyu.common.utils.InitialSyncApplication;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Channel;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Signal;

import java.util.Objects;
import java.util.UUID;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.function.Consumer;

/**
 * Tracks one connection's initial synchronization without revoking a successful startup.
 */
public final class InitialSyncState {

    private static final long TIMEOUT_NANOS = TimeUnit.SECONDS.toNanos(60);

    private final Channel channel;

    private final AtomicBoolean ready;

    private final Runnable onComplete;

    private String requestId;

    private int sequence;

    private boolean failed;

    private long startedAt;

    private int pending;

    private boolean ended;

    /**
     * Create connection state.
     * @param ready shared startup latch
     */
    public InitialSyncState(final AtomicBoolean ready) {
        this(ready, () -> { });
    }

    /**
     * Create connection state with a full-attempt completion callback.
     * @param ready shared startup latch
     * @param onComplete callback after the end frame and all application work succeed
     */
    public InitialSyncState(final AtomicBoolean ready, final Runnable onComplete) {
        this(ready, onComplete, Channel.NONE);
    }

    InitialSyncState(final AtomicBoolean ready, final Runnable onComplete, final Channel channel) {
        this.channel = channel;
        this.ready = ready;
        this.onComplete = Objects.requireNonNull(onComplete);
    }

    /**
     * Start an independent attempt.
     * @return request identifier
     */
    public synchronized String begin() {
        requestId = UUID.randomUUID().toString();
        sequence = 0;
        failed = false;
        pending = 0;
        ended = false;
        startedAt = System.nanoTime();
        channel.signal(Signal.PENDING, 0);
        return requestId;
    }

    /**
     * Whether an incomplete attempt should be retried on a fresh connection.
     * @return timeout or failed application before startup succeeded
     */
    public synchronized boolean needsReconnect() {
        return !ready.get() && (failed || System.nanoTime() - startedAt >= TIMEOUT_NANOS);
    }

    /**
     * Apply a frame before acknowledging it.
     * @param frame frame
     * @param apply synchronous configuration application
     */
    public void accept(final WebsocketSyncFrame frame, final Consumer<String> apply) {
        accept(frame.getRequestId(), frame.getSequence(), frame.getPayload(), apply, Signal.FRAMED);
    }

    /**
     * Apply a structured frame before acknowledging it.
     * @param frame frame
     * @param apply synchronous configuration application over the parsed payload
     */
    public void accept(final WebsocketSyncFrameV2 frame, final Consumer<JsonElement> apply) {
        accept(frame.getRequestId(), frame.getSequence(), frame.getPayload(), apply, Signal.STRUCTURED);
    }

    private synchronized <T> void accept(final String frameRequestId, final int frameSequence,
                                         final T payload, final Consumer<T> apply, final Signal protocol) {
        if (failed || ended || Objects.isNull(requestId) || !Objects.equals(requestId, frameRequestId)) {
            return;
        }
        boolean expired = System.nanoTime() - startedAt >= TIMEOUT_NANOS;
        if (expired || frameSequence != sequence) {
            channel.signal(expired ? Signal.INITIAL_SYNC_TIMEOUT : Signal.OUT_OF_SEQUENCE, frameSequence);
            failed = true;
            return;
        }
        channel.signal(protocol, frameSequence);
        if (Objects.isNull(payload)) {
            ended = true;
            completeIfApplied();
            return;
        }
        try {
            pending++;
            sequence++;
            String attempt = requestId;
            InitialSyncApplication.run(() -> apply.accept(payload)).whenComplete((ignored, error) -> applied(attempt, error));
        } catch (RuntimeException ex) {
            channel.signal(Signal.APPLICATION_FAILED, 0);
            failed = true;
            throw ex;
        }
    }

    /**
     * Include incremental application received before the end frame in the current attempt.
     * Failures in this window invalidate the attempt because increments can modify the same caches.
     * Later increments retain legacy behavior and cannot extend the initial completion boundary.
     * @param action incremental callback
     */
    public synchronized void applyIncremental(final Runnable action) {
        if (Objects.isNull(requestId) || failed || ended) {
            action.run();
            return;
        }
        pending++;
        String attempt = requestId;
        try {
            InitialSyncApplication.run(action).whenComplete((ignored, error) -> applied(attempt, error));
        } catch (RuntimeException ex) {
            channel.signal(Signal.APPLICATION_FAILED, 0);
            failed = true;
            throw ex;
        }
    }

    private synchronized void applied(final String attempt, final Throwable error) {
        if (!Objects.equals(requestId, attempt)) {
            return;
        }
        pending--;
        if (Objects.nonNull(error)) {
            channel.signal(Signal.APPLICATION_FAILED, 0);
            failed = true;
        }
        completeIfApplied();
    }

    private void completeIfApplied() {
        if (ended && pending == 0 && !failed && System.nanoTime() - startedAt < TIMEOUT_NANOS) {
            ready.set(true);
            requestId = null;
            channel.signal(Signal.COMPLETE, 0);
            onComplete.run();
        }
    }

    /**
     * Whether the latest attempt completed successfully, independent of the startup latch.
     * @return complete attempt
     */
    public synchronized boolean isComplete() {
        return ended && !failed && Objects.isNull(requestId);
    }

    /**
     * Invalidate the current attempt without revoking an earlier success.
     */
    public synchronized void invalidate() {
        requestId = null;
        failed = true;
        channel.signal(Signal.INVALIDATED, 0);
    }

    /**
     * Whether the initial attempt has timed out before completing.
     *
     * @return true if timed out
     */
    public synchronized boolean isTimedOut() {
        return !ready.get() && startedAt > 0 && (System.nanoTime() - startedAt >= TimeUnit.SECONDS.toNanos(60));
    }

    /**
     * Whether the initial attempt has failed or timed out.
     *
     * @return true if failed or timed out
     */
    public synchronized boolean isFailed() {
        return !ready.get() && (failed || isTimedOut());
    }
}
