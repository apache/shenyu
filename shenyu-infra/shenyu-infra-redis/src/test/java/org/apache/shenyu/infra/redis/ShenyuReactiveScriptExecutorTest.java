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

package org.apache.shenyu.infra.redis;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.data.redis.connection.ReactiveRedisConnection;
import org.springframework.data.redis.connection.ReactiveRedisConnectionFactory;
import org.springframework.data.redis.connection.ReactiveScriptingCommands;
import org.springframework.data.redis.connection.ReturnType;
import org.springframework.data.redis.core.script.RedisScript;
import org.springframework.data.redis.serializer.RedisSerializationContext;
import reactor.core.Disposable;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;

import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CompletionException;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

class ShenyuReactiveScriptExecutorTest {

    private final ReactiveRedisConnectionFactory factory = mock(ReactiveRedisConnectionFactory.class);

    private final ReactiveRedisConnection connection = mock(ReactiveRedisConnection.class);

    private final ReactiveScriptingCommands commands = mock(ReactiveScriptingCommands.class);

    private final RedisScript<String> script = RedisScript.of("return ARGV[1]", String.class);

    private final ShenyuReactiveScriptExecutor<String> executor = new ShenyuReactiveScriptExecutor<>(factory, RedisSerializationContext.string());

    @BeforeEach
    void setUp() {
        when(factory.getReactiveConnection()).thenReturn(connection);
        when(connection.scriptingCommands()).thenReturn(commands);
    }

    @Test
    void waitsForCloseBeforeCompletingWithDecodedResult() {
        Sinks.Empty<Void> close = Sinks.empty();
        when(connection.closeLater()).thenReturn(close.asMono());
        stubExecution(Flux.just(encode("result")));
        Flux<String> result = execute();
        verifyNoInteractions(factory);

        CompletableFuture<List<String>> values = result.collectList().toFuture();
        verify(connection).closeLater();
        assertFalse(values.isDone());
        assertEquals(Sinks.EmitResult.OK, close.tryEmitEmpty());
        assertEquals(List.of("result"), values.getNow(null));
    }

    @Test
    void closesConnectionBeforePropagatingScriptFailure() {
        IllegalStateException failure = new IllegalStateException("script failed");
        Sinks.Empty<Void> close = Sinks.empty();
        when(connection.closeLater()).thenReturn(close.asMono());
        stubExecution(Flux.error(failure));

        CompletableFuture<List<String>> values = execute().collectList().toFuture();
        verify(connection).closeLater();
        assertFalse(values.isDone());
        assertEquals(Sinks.EmitResult.OK, close.tryEmitEmpty());
        assertSame(failure, assertThrows(CompletionException.class, () -> values.getNow(null)).getCause());
    }

    @Test
    void cancellationStopsRedisCommandAndSubscribesToClose() {
        AtomicBoolean cancelled = new AtomicBoolean();
        AtomicBoolean closed = new AtomicBoolean();
        stubExecution(Flux.<ByteBuffer>never().doOnCancel(() -> cancelled.set(true)));
        when(connection.closeLater()).thenReturn(Mono.fromRunnable(() -> closed.set(true)));

        Disposable subscription = execute().subscribe();
        assertFalse(closed.get());
        subscription.dispose();

        assertTrue(cancelled.get());
        assertTrue(closed.get());
        verify(connection).closeLater();
    }

    private void stubExecution(final Flux<ByteBuffer> result) {
        when(commands.<ByteBuffer>evalSha(script.getSha1(), ReturnType.VALUE, 1, encode("key"), encode("arg:value"))).thenReturn(result);
    }

    private Flux<String> execute() {
        return executor.execute(script, List.of("key"), List.of("value"), value -> encode("arg:" + value), bytes -> StandardCharsets.UTF_8.decode(bytes).toString());
    }

    private ByteBuffer encode(final String value) {
        return StandardCharsets.UTF_8.encode(value);
    }
}
