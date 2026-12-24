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

import java.util.Objects;
import java.util.concurrent.CompletableFuture;

/** Keep optional observation failures outside the sync error and replay paths. */
final class IsolatedRecorder implements ConfigLifecycleRecorder {

    private final ConfigLifecycleRecorder delegate;

    IsolatedRecorder(final ConfigLifecycleRecorder delegate) {
        this.delegate = delegate;
    }

    @Override
    public void writing(final boolean started) {
        observe(() -> delegate.writing(started));
    }

    @Override
    public void row(final BaseData data, final boolean delete, final Mutation mutation, final Outcome outcome) {
        observe(() -> delegate.row(data, delete, mutation, outcome));
    }

    @Override
    public void invalid(final ConfigGroupEnum kind) {
        observe(() -> delegate.invalid(kind));
    }

    @Override
    public void cleared(final ConfigGroupEnum kind) {
        observe(() -> delegate.cleared(kind));
    }

    @Override
    public void batchRemoved(final ConfigGroupEnum kind, final int count) {
        observe(() -> delegate.batchRemoved(kind, count));
    }

    @Override
    public void batchCacheFailed(final ConfigGroupEnum kind) {
        observe(() -> delegate.batchCacheFailed(kind));
    }

    @Override
    public Channel channel(final boolean websocket) {
        try {
            Channel source = delegate.channel(websocket);
            return Objects.isNull(source) || source == Channel.NONE ? Channel.NONE : new Source(source);
        } catch (RuntimeException ignored) {
            return Channel.NONE;
        }
    }

    private static void observe(final Runnable action) {
        try {
            action.run();
        } catch (RuntimeException ignored) {
            // No logging here. A recorder failure can contain sensitive configuration.
        }
    }

    private record Source(Channel source) implements Channel {

        @Override
        public void signal(final Signal signal, final long value) {
            observe(() -> source.signal(signal, value));
        }

        @Override
        public Delivery begin(final ConfigGroupEnum group, final DataEventTypeEnum event, final boolean snapshot) {
            try {
                Delivery delivery = source.begin(group, event, snapshot);
                return Objects.isNull(delivery) || delivery == Delivery.NONE ? Delivery.NONE : new Observation(delivery);
            } catch (RuntimeException ignored) {
                return Delivery.NONE;
            }
        }
    }

    private record Observation(Delivery delivery) implements Delivery {

        @Override
        public void signal(final Signal signal, final long value) {
            observe(() -> delivery.signal(signal, value));
        }

        @Override
        public void application(final CompletableFuture<Boolean> result, final boolean duplicate) {
            observe(() -> delivery.application(result, duplicate));
        }

        @Override
        public void close() {
            observe(delivery::close);
        }
    }
}
