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

package org.apache.shenyu.sync.data.api;

import org.apache.shenyu.common.dto.BaseData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;

import java.util.concurrent.CompletableFuture;

/** Optional diagnostics. Implementations must never wait for application work. */
public interface ConfigLifecycleRecorder {

    ConfigLifecycleRecorder NONE = new ConfigLifecycleRecorder() { };

    static ConfigLifecycleRecorder isolated(final ConfigLifecycleRecorder recorder) {
        if (java.util.Objects.isNull(recorder) || recorder == NONE) {
            return NONE;
        }
        return recorder instanceof IsolatedRecorder ? recorder : new IsolatedRecorder(recorder);
    }

    static ConfigLifecycleRecorder of(final PluginDataSubscriber subscriber) {
        try {
            return subscriber instanceof Provider provider ? isolated(provider.recorder()) : NONE;
        } catch (RuntimeException ignored) {
            return NONE;
        }
    }

    default void writing(final boolean started) {
    }

    default void row(final BaseData data, final boolean delete, final Mutation mutation, final Outcome outcome) {
    }

    default void invalid(final ConfigGroupEnum kind) {
    }

    default void cleared(final ConfigGroupEnum kind) {
    }

    default void batchRemoved(final ConfigGroupEnum kind, final int count) {
    }

    default void batchCacheFailed(final ConfigGroupEnum kind) {
    }

    default Channel channel(final boolean websocket) {
        return Channel.NONE;
    }

    /** Source of the recorder shared by a subscriber and its transports. */
    interface Provider {

        ConfigLifecycleRecorder recorder();
    }

    enum Outcome {
        RETURNED, FAILED, INVALID, NO_HANDLER, CACHE_ERROR
    }

    enum Mutation {
        UNKNOWN, WRITTEN, REMOVED, CLEARED, UNCHANGED
    }

    enum Signal {
        OPEN, DISCONNECTED, LEGACY, PENDING, FRAMED, STRUCTURED, COMPLETE,
        INITIAL_SYNC_TIMEOUT, OUT_OF_SEQUENCE, APPLICATION_FAILED, PARSE_ERROR,
        UNKNOWN_GROUP_OR_EVENT, TRANSPORT_ERROR, NAMESPACE_MISMATCH, INVALID_SNAPSHOT,
        SNAPSHOT_EVENT_MISMATCH, UNSUPPORTED_SNAPSHOT, STALE, UPDATED, UNCHANGED, FAILED,
        DECODE, REFRESH, FILTERED, ADVANCED, SOURCE_TIME, CONSECUTIVE_FAILURES,
        INVALIDATED, RETRY, RETRIED_ROW, RETRY_REJECTED, IN_FLIGHT
    }

    /** One client or poller, identified independently of its URL. */
    interface Channel {

        Channel NONE = new Channel() { };

        default void signal(final Signal signal, final long value) {
        }

        default Delivery begin(final ConfigGroupEnum group, final DataEventTypeEnum event, final boolean snapshot) {
            return Delivery.NONE;
        }
    }

    /** Scoped attribution for synchronous callbacks. Deferred results retain no payload. */
    interface Delivery extends AutoCloseable {

        Delivery NONE = new Delivery() { };

        default void signal(final Signal signal, final long value) {
        }

        default void application(final CompletableFuture<Boolean> result, final boolean duplicate) {
        }

        @Override
        default void close() {
        }
    }
}
