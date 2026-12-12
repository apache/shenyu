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

package org.apache.shenyu.plugin.shadow.dispatch;

import io.netty.buffer.PooledByteBufAllocator;
import org.apache.shenyu.plugin.shadow.capture.ShadowBodyCapture;
import org.junit.jupiter.api.Test;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.core.io.buffer.NettyDataBufferFactory;
import org.springframework.core.io.buffer.PooledDataBuffer;
import org.springframework.web.reactive.function.client.ClientResponse;
import reactor.core.publisher.Flux;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * test case for {@link ShadowDispatcher#consume(ClientResponse, ShadowBodyCapture)}.
 */
public final class ShadowResponseConsumeTest {

    @Test
    public void testCopiesAndReleasesEveryBuffer() {
        NettyDataBufferFactory factory = new NettyDataBufferFactory(PooledByteBufAllocator.DEFAULT);
        DataBuffer first = factory.wrap("pay".getBytes(StandardCharsets.UTF_8));
        DataBuffer second = factory.wrap("load".getBytes(StandardCharsets.UTF_8));
        ClientResponse response = mock(ClientResponse.class);
        when(response.bodyToFlux(DataBuffer.class)).thenReturn(Flux.just(first, second));
        ShadowBodyCapture capture = new ShadowBodyCapture(64);

        StepVerifier.create(ShadowDispatcher.consume(response, capture)).verifyComplete();

        assertEquals("payload", new String(capture.bytes(), StandardCharsets.UTF_8));
        assertFalse(((PooledDataBuffer) first).isAllocated());
        assertFalse(((PooledDataBuffer) second).isAllocated());
    }

    @Test
    public void testStopsConsumingAfterBound() {
        NettyDataBufferFactory factory = new NettyDataBufferFactory(PooledByteBufAllocator.DEFAULT);
        DataBuffer first = factory.wrap("pay".getBytes(StandardCharsets.UTF_8));
        DataBuffer second = factory.wrap("load".getBytes(StandardCharsets.UTF_8));
        DataBuffer third = factory.wrap("more".getBytes(StandardCharsets.UTF_8));
        AtomicBoolean cancelled = new AtomicBoolean();
        ClientResponse response = mock(ClientResponse.class);
        when(response.bodyToFlux(DataBuffer.class)).thenReturn(
                Flux.just(first, second, third).doOnCancel(() -> cancelled.set(true)));
        ShadowBodyCapture capture = new ShadowBodyCapture(4);

        StepVerifier.create(ShadowDispatcher.consume(response, capture)).verifyComplete();

        assertEquals("payl", new String(capture.bytes(), StandardCharsets.UTF_8));
        assertTrue(capture.isTruncated());
        assertTrue(cancelled.get());
        assertFalse(((PooledDataBuffer) first).isAllocated());
        assertFalse(((PooledDataBuffer) second).isAllocated());
        // The buffer after the bound is never emitted; releasing it keeps the test leak-free.
        assertTrue(((PooledDataBuffer) third).isAllocated());
        DataBufferUtils.release(third);
    }

    @Test
    public void testExactBoundIsNotTruncated() {
        NettyDataBufferFactory factory = new NettyDataBufferFactory(PooledByteBufAllocator.DEFAULT);
        DataBuffer buffer = factory.wrap("abcd".getBytes(StandardCharsets.UTF_8));
        ClientResponse response = mock(ClientResponse.class);
        when(response.bodyToFlux(DataBuffer.class)).thenReturn(Flux.just(buffer));
        ShadowBodyCapture capture = new ShadowBodyCapture(4);

        StepVerifier.create(ShadowDispatcher.consume(response, capture)).verifyComplete();

        assertEquals("abcd", new String(capture.bytes(), StandardCharsets.UTF_8));
        assertFalse(capture.isTruncated());
        assertFalse(((PooledDataBuffer) buffer).isAllocated());
    }
}
