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

package org.apache.shenyu.common.config.ssl;

import io.netty.buffer.UnpooledByteBufAllocator;
import io.netty.channel.embedded.EmbeddedChannel;
import io.netty.handler.ssl.SslContext;
import io.netty.handler.ssl.SslContextBuilder;
import io.netty.handler.ssl.SslHandler;
import io.netty.handler.ssl.util.InsecureTrustManagerFactory;
import io.netty.util.ReferenceCountUtil;

import java.io.ByteArrayInputStream;
import java.util.Objects;

/**
 * Proves that a private key belongs to a certificate chain by completing an in-memory handshake.
 *
 * <p>The server context is built from the submitted bytes with Netty's own parser, so the check
 * accepts exactly the key formats the gateway can serve and rejects a key that does not match the
 * leaf. The client context trusts anything because only key possession is under test, not the trust
 * chain.</p>
 */
final class CertificateKeyProver {

    private static final int MAX_HANDSHAKE_ROUNDS = 32;

    private CertificateKeyProver() {
    }

    static void prove(final byte[] certificateChain, final byte[] privateKey) {
        SslContext serverContext;
        SslContext clientContext;
        try {
            serverContext = SslContextBuilder.forServer(new ByteArrayInputStream(certificateChain),
                    new ByteArrayInputStream(privateKey)).build();
            clientContext = SslContextBuilder.forClient().trustManager(InsecureTrustManagerFactory.INSTANCE).build();
        } catch (Exception e) {
            throw new CertificateValidationException("The certificate chain or private key cannot be parsed", e);
        }
        SslHandler serverHandler = serverContext.newHandler(UnpooledByteBufAllocator.DEFAULT);
        SslHandler clientHandler = clientContext.newHandler(UnpooledByteBufAllocator.DEFAULT);
        EmbeddedChannel server = new EmbeddedChannel(serverHandler);
        EmbeddedChannel client = new EmbeddedChannel(clientHandler);
        try {
            completeHandshake(server, client, serverHandler, clientHandler);
        } catch (CertificateValidationException e) {
            throw e;
        } catch (RuntimeException e) {
            // A decoder exception during the pump is the handshake rejecting the mismatched key.
            throw new CertificateValidationException("The private key does not match the certificate chain", e);
        } finally {
            server.finishAndReleaseAll();
            client.finishAndReleaseAll();
            ReferenceCountUtil.release(serverContext);
            ReferenceCountUtil.release(clientContext);
        }
    }

    private static void completeHandshake(final EmbeddedChannel server, final EmbeddedChannel client,
                                          final SslHandler serverHandler, final SslHandler clientHandler) {
        for (int round = 0; round < MAX_HANDSHAKE_ROUNDS; round++) {
            if (failed(serverHandler) || failed(clientHandler)) {
                break;
            }
            if (serverHandler.handshakeFuture().isSuccess() && clientHandler.handshakeFuture().isSuccess()) {
                return;
            }
            transfer(server, client);
            transfer(client, server);
        }
        if (serverHandler.handshakeFuture().isSuccess() && clientHandler.handshakeFuture().isSuccess()) {
            return;
        }
        throw new CertificateValidationException("The private key does not match the certificate chain");
    }

    private static boolean failed(final SslHandler handler) {
        return handler.handshakeFuture().isDone() && !handler.handshakeFuture().isSuccess();
    }

    private static void transfer(final EmbeddedChannel from, final EmbeddedChannel to) {
        for (Object message = from.readOutbound(); Objects.nonNull(message); message = from.readOutbound()) {
            to.writeInbound(message);
        }
    }
}
