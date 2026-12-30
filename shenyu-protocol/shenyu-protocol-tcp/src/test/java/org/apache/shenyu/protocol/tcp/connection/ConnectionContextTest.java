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

package org.apache.shenyu.protocol.tcp.connection;

import org.apache.shenyu.common.exception.ShenyuException;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Mono;
import reactor.netty.Connection;

import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Test cases for {@link ConnectionContext}.
 */
public final class ConnectionContextTest {

    @Test
    public void failureToChooseAnUpstreamShouldReachTheSubscriber() {
        ShenyuException failure = new ShenyuException("no upstream");
        ConnectionContext context = new ConnectionContext(ip -> {
            throw failure;
        });

        Mono<Connection> connection = context.getTcpClientConnection("127.0.0.1", new ActivityConnectionObserver("test"));

        assertSame(failure, assertThrows(ShenyuException.class, connection::block));
    }

    @Test
    public void everySubscriptionShouldChooseAnUpstreamAgain() {
        AtomicInteger choices = new AtomicInteger();
        ConnectionContext context = new ConnectionContext(ip -> {
            throw new ShenyuException("no upstream, choice " + choices.incrementAndGet());
        });

        Mono<Connection> connection = context.getTcpClientConnection("127.0.0.1", new ActivityConnectionObserver("test"));

        assertEquals(0, choices.get());
        assertEquals("no upstream, choice 1", assertThrows(ShenyuException.class, connection::block).getMessage());
        assertEquals("no upstream, choice 2", assertThrows(ShenyuException.class, connection::block).getMessage());
        assertEquals(2, choices.get());
    }
}
