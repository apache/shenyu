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

package org.apache.shenyu.protocol.tcp;

import com.google.common.eventbus.EventBus;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.Timeout;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import java.io.IOException;
import java.io.InputStream;
import java.net.InetAddress;
import java.net.ServerSocket;
import java.net.Socket;
import java.net.SocketException;
import java.sql.Timestamp;
import java.util.Collections;
import java.util.Properties;
import java.util.concurrent.BlockingQueue;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.LinkedBlockingQueue;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Relays real connections through {@link TcpBootstrapServer} and closes one side right after its last byte.
 */
@Timeout(60)
public final class TcpProxyCloseTest {

    private static final String SELECTOR = "tcp-proxy-close";

    private static final String HOST = "127.0.0.1";

    private static final int PAYLOAD_SIZE = 512 * 1024;

    private static final long SLOW_READER_DELAY_MILLIS = 500L;

    private static final long SEND_INTERVAL_MILLIS = 20L;

    private static final int SOCKET_TIMEOUT_MILLIS = 10_000;

    private static final long WAIT_SECONDS = 20L;

    private final BlockingQueue<String> unregistrations = new LinkedBlockingQueue<>();

    private ServerSocket upstream;

    private TcpBootstrapServer proxy;

    private int proxyPort;

    @BeforeEach
    public void setUp() throws IOException {
        upstream = new ServerSocket(0, 50, InetAddress.getByName(HOST));
        upstream.setSoTimeout(SOCKET_TIMEOUT_MILLIS);
        DiscoveryUpstreamData upstreamData = new DiscoveryUpstreamData();
        upstreamData.setProtocol("tcp");
        upstreamData.setUrl(HOST + ":" + upstream.getLocalPort());
        upstreamData.setStatus(0);
        upstreamData.setWeight(1);
        upstreamData.setProps("{}");
        upstreamData.setDateCreated(new Timestamp(System.currentTimeMillis()));
        UpstreamProvider.getSingleton().createUpstreams(SELECTOR, Collections.singletonList(upstreamData));
        try (ServerSocket free = new ServerSocket(0)) {
            proxyPort = free.getLocalPort();
        }
        TcpServerConfiguration configuration = new TcpServerConfiguration();
        configuration.setPluginSelectorName(SELECTOR);
        configuration.setPort(proxyPort);
        configuration.setProps(new Properties());
        proxy = new TcpBootstrapServer(new EventBus() {
            @Override
            public void unregister(final Object observer) {
                try {
                    super.unregister(observer);
                    unregistrations.add("done");
                } catch (IllegalArgumentException ex) {
                    unregistrations.add("not registered");
                    throw ex;
                }
            }
        });
        proxy.start(configuration);
    }

    @AfterEach
    public void tearDown() throws IOException {
        proxy.shutdown();
        UpstreamProvider.getSingleton().removeUpstreams(SELECTOR);
        upstream.close();
    }

    @ParameterizedTest
    @ValueSource(ints = {64 * 1024, PAYLOAD_SIZE})
    public void clientReceivesEverythingTheUpstreamSentBeforeClosing(final int size) throws Exception {
        CompletableFuture<Void> sent = CompletableFuture.runAsync(() -> acceptAndSend(size));
        try (Socket client = connect()) {
            assertEquals(size, count(client.getInputStream()));
        }
        sent.get(WAIT_SECONDS, TimeUnit.SECONDS);
    }

    @Test
    public void upstreamReceivesEverythingTheClientSentBeforeClosing() throws Exception {
        CompletableFuture<Long> received = CompletableFuture.supplyAsync(this::acceptAndCount);
        try (Socket client = connect()) {
            client.getOutputStream().write(new byte[PAYLOAD_SIZE]);
        }
        assertEquals(PAYLOAD_SIZE, received.get(WAIT_SECONDS, TimeUnit.SECONDS));
    }

    @Test
    public void idleUpstreamConnectionClosesWithTheClient() throws Exception {
        CompletableFuture<Long> received = CompletableFuture.supplyAsync(this::acceptAndCount);
        connect().close();
        assertEquals(0L, received.get(WAIT_SECONDS, TimeUnit.SECONDS));
    }

    @Test
    public void sendingUpstreamIsDisconnectedWhenTheClientResets() throws Exception {
        CompletableFuture<Boolean> disconnected = CompletableFuture.supplyAsync(this::acceptAndSendUntilDisconnected);
        try (Socket client = connect()) {
            assertEquals(0, client.getInputStream().read());
            client.setSoLinger(true, 0);
        }
        assertTrue(disconnected.get(WAIT_SECONDS, TimeUnit.SECONDS));
    }

    @Test
    public void clientIsDisconnectedWhenItsUpstreamIsRemoved() throws Exception {
        try (Socket client = connect(); Socket accepted = upstream.accept()) {
            accepted.getOutputStream().write(0);
            assertEquals(0, client.getInputStream().read());
            proxy.removeCommonUpstream(UpstreamProvider.getSingleton().removeUpstreams(SELECTOR));
            assertEquals(0L, count(client.getInputStream()));
        }
    }

    @Test
    public void rejectedClientUnregistersItsObserverOnce() throws Exception {
        UpstreamProvider.getSingleton().removeUpstreams(SELECTOR);
        try (Socket client = connect()) {
            assertEquals(0L, count(client.getInputStream()));
        }
        assertEquals("done", unregistrations.poll(WAIT_SECONDS, TimeUnit.SECONDS));
        assertNull(unregistrations.poll(1, TimeUnit.SECONDS));
    }

    private Socket connect() throws IOException {
        Socket client = new Socket(HOST, proxyPort);
        client.setSoTimeout(SOCKET_TIMEOUT_MILLIS);
        return client;
    }

    private boolean acceptAndSendUntilDisconnected() {
        try (Socket accepted = upstream.accept()) {
            while (true) {
                accepted.getOutputStream().write(0);
                TimeUnit.MILLISECONDS.sleep(SEND_INTERVAL_MILLIS);
            }
        } catch (IOException ex) {
            return true;
        } catch (InterruptedException ex) {
            Thread.currentThread().interrupt();
            return false;
        }
    }

    private void acceptAndSend(final int size) {
        try (Socket accepted = upstream.accept()) {
            accepted.getOutputStream().write(new byte[size]);
        } catch (IOException ex) {
            throw new IllegalStateException(ex);
        }
    }

    private long acceptAndCount() {
        try (Socket accepted = upstream.accept()) {
            TimeUnit.MILLISECONDS.sleep(SLOW_READER_DELAY_MILLIS);
            return count(accepted.getInputStream());
        } catch (IOException ex) {
            throw new IllegalStateException(ex);
        } catch (InterruptedException ex) {
            Thread.currentThread().interrupt();
            throw new IllegalStateException(ex);
        }
    }

    private static long count(final InputStream input) throws IOException {
        long total = 0;
        byte[] buffer = new byte[64 * 1024];
        try {
            for (int read = input.read(buffer); read >= 0; read = input.read(buffer)) {
                total += read;
            }
        } catch (SocketException ex) {
            // A reset also ends the stream; the caller compares the bytes that arrived.
            return total;
        }
        return total;
    }
}
