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

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import reactor.netty.Connection;

/**
 * TcpConnectionBridge.
 */
public class TcpConnectionBridge implements Bridge {

    private static final Logger LOG = LoggerFactory.getLogger(TcpConnectionBridge.class);

    @Override
    public void bridge(final Connection server, final Connection client) {
        relay(server, client);
        relay(client, server);
    }

    /**
     * Relays everything {@code source} receives to {@code target}, then closes {@code target}.
     *
     * <p>The inbound of a closed connection completes only after its queued data was consumed, so {@code target}
     * must stay open until the last write is flushed: closing it together with {@code source} drops that data.</p>
     *
     * @param source the connection to read from
     * @param target the connection to write to
     */
    private void relay(final Connection source, final Connection target) {
        target.outbound().send(source.inbound().receive().retain()).then()
                .doFinally(signal -> target.channel().close())
                .subscribe(null, error -> LOG.debug("tcp relay from {} to {} ended early", source, target, error));
    }

}
