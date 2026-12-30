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

package org.apache.shenyu.springboot.starter.plugin.httpclient;

import io.netty.channel.ChannelInboundHandlerAdapter;
import io.netty.channel.ChannelPipeline;
import io.netty.channel.embedded.EmbeddedChannel;
import io.netty.handler.codec.http2.Http2StreamChannel;
import io.netty.handler.timeout.ReadTimeoutException;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Sinks;
import reactor.netty.Connection;
import reactor.netty.NettyPipeline;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class Http2ReadTimeoutHandlerTest {

    private final EmbeddedChannel parent = new EmbeddedChannel();

    @AfterEach
    void closeParent() {
        parent.finishAndReleaseAll();
    }

    @Test
    void protectionWithoutParentTimeoutLeavesPipelineUnchanged() {
        final List<String> original = parent.pipeline().names();
        Runnable restore = Http2ReadTimeoutHandler.protectStream(parent);
        assertEquals(original, parent.pipeline().names());
        restore.run();
        assertEquals(original, parent.pipeline().names());
    }

    @Test
    void onlyLastBodyRestoresParentExpiry() throws Exception {
        Http2ReadTimeoutHandler handler = installHandler();
        final List<String> original = parent.pipeline().names();
        Runnable first = Http2ReadTimeoutHandler.protectStream(parent);
        final Runnable second = Http2ReadTimeoutHandler.protectStream(parent);
        first.run();
        assertEquals(original, parent.pipeline().names());
        handler.readTimedOut(parent.pipeline().context(handler));
        assertTrue(parent.isActive());
        Object frame = new Object();
        parent.writeInbound(frame);
        assertSame(frame, parent.readInbound());

        second.run();
        assertEquals(original, parent.pipeline().names());
        handler.readTimedOut(parent.pipeline().context(handler));
        assertThrows(ReadTimeoutException.class, parent::checkException);
        assertFalse(parent.isActive());
    }

    @Test
    void timeoutSkipsTerminatedAndProtectedStreamsEvenWhenRegisteredBeforeHandler() throws Exception {
        Sinks.Empty<Void> terminated = Sinks.empty();
        Http2StreamChannel finished = register(terminated);
        Http2StreamChannel protectedStream = register(Sinks.empty());
        when(protectedStream.pipeline().get(ResponseBodyIdleTimeoutHandler.class)).thenReturn(mock(ResponseBodyIdleTimeoutHandler.class));
        Http2StreamChannel first = register(Sinks.empty());
        Http2StreamChannel second = register(Sinks.empty());
        terminated.tryEmitEmpty();
        Http2ReadTimeoutHandler handler = installHandler();
        Runnable restore = Http2ReadTimeoutHandler.protectStream(parent);
        try {
            handler.readTimedOut(parent.pipeline().context(handler));
            handler.readTimedOut(parent.pipeline().context(handler));
            for (Http2StreamChannel stream : List.of(first, second)) {
                verify(stream.pipeline()).fireExceptionCaught(ReadTimeoutException.INSTANCE);
                verify(stream).close();
            }
            verify(finished, never()).close();
            verify(protectedStream, never()).close();
            assertTrue(parent.isActive());
        } finally {
            restore.run();
            protectedStream.close();
        }
    }

    @Test
    void reusingTheSameParentKeepsItsReadTimer() {
        Http2ReadTimeoutHandler handler = installHandler();
        ResponseBodyIdleTimeoutHandler.addReadTimeout(Connection.from(parent), 60000);
        assertSame(handler, parent.pipeline().get(Http2ReadTimeoutHandler.class));
    }

    private Http2ReadTimeoutHandler installHandler() {
        parent.pipeline().addLast(NettyPipeline.HttpCodec, new ChannelInboundHandlerAdapter());
        parent.pipeline().addLast(NettyPipeline.H2MultiplexHandler, new ChannelInboundHandlerAdapter());
        ResponseBodyIdleTimeoutHandler.addReadTimeout(Connection.from(parent), 60000);
        return parent.pipeline().get(Http2ReadTimeoutHandler.class);
    }

    private Http2StreamChannel register(final Sinks.Empty<Void> termination) {
        Connection connection = mock(Connection.class);
        Http2StreamChannel stream = mock(Http2StreamChannel.class);
        when(connection.channel()).thenReturn(stream);
        when(connection.onTerminate()).thenReturn(termination.asMono());
        when(stream.parent()).thenReturn(parent);
        when(stream.pipeline()).thenReturn(mock(ChannelPipeline.class));
        when(stream.close()).thenAnswer(invocation -> {
            termination.tryEmitEmpty();
            return parent.newSucceededFuture();
        });
        Http2ReadTimeoutHandler.registerStream(connection);
        return stream;
    }
}
