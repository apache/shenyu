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

package org.apache.shenyu.plugin.httpclient;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Mono;
import reactor.netty.DisposableServer;
import reactor.netty.http.client.HttpClient;
import reactor.netty.http.server.HttpServer;

import java.io.EOFException;
import java.io.IOException;
import java.net.Socket;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;

/**
 * Guards the Reactor Netty version: 1.2.18 can stop reading a keep-alive connection after a response that was written on
 * another event loop. This depends on thread timing, so the test sends enough requests to hit it.
 */
final class KeepAliveConnectionTest {

    private static final String HOST = "127.0.0.1";

    private static final int CONNECTIONS = 4;

    private static final int ROUNDS = 500;

    private static final int READ_TIMEOUT_MILLIS = 10000;

    private static final int RUN_TIMEOUT_SECONDS = 60;

    private static final String BODY = "done";

    private static final List<String> REQUESTS = List.of(
            "POST /proxy HTTP/1.1\r\nHost: gateway\r\nContent-Length: 4\r\n\r\n" + BODY,
            "GET /immediate HTTP/1.1\r\nHost: gateway\r\n\r\n",
            "POST /echo HTTP/1.1\r\nHost: gateway\r\nContent-Length: 4\r\n\r\n" + BODY);

    private DisposableServer upstream;

    private DisposableServer gateway;

    @BeforeEach
    void setUp() {
        upstream = HttpServer.create().host(HOST).port(0)
                .handle((request, response) -> response.send(request.receive().retain()))
                .bindNow();
        HttpClient client = HttpClient.create().baseUrl("http://" + HOST + ":" + upstream.port());
        gateway = HttpServer.create().host(HOST).port(0)
                .route(routes -> routes
                        .post("/proxy", (request, response) -> client.post().uri("/").send(request.receive().retain())
                                .responseSingle((upstreamResponse, body) -> body.asByteArray())
                                .flatMap(body -> response.sendObject(response.alloc().buffer().writeBytes(body)).then()))
                        .get("/immediate", (request, response) -> response.sendString(Mono.just(BODY)))
                        .post("/echo", (request, response) -> response.sendString(request.receive().aggregate().asString())))
                .bindNow();
    }

    @AfterEach
    void tearDown() {
        gateway.disposeNow();
        upstream.disposeNow();
    }

    @Test
    void testEveryRequestOnAKeepAliveConnectionIsAnswered() throws Exception {
        ExecutorService executor = Executors.newFixedThreadPool(CONNECTIONS);
        try {
            List<Future<?>> connections = new ArrayList<>();
            for (int i = 0; i < CONNECTIONS; i++) {
                connections.add(executor.submit(() -> {
                    sendRequests();
                    return null;
                }));
            }
            for (Future<?> connection : connections) {
                // A connection that is no longer read ends in a SocketTimeoutException.
                connection.get(RUN_TIMEOUT_SECONDS, TimeUnit.SECONDS);
            }
        } finally {
            executor.shutdownNow();
        }
    }

    private void sendRequests() throws IOException {
        try (Socket socket = new Socket(HOST, gateway.port())) {
            socket.setTcpNoDelay(true);
            socket.setSoTimeout(READ_TIMEOUT_MILLIS);
            for (int round = 0; round < ROUNDS; round++) {
                for (String request : REQUESTS) {
                    try {
                        socket.getOutputStream().write(request.getBytes(StandardCharsets.US_ASCII));
                        readResponse(socket);
                    } catch (IOException e) {
                        throw new IOException("No response to " + request.substring(0, request.indexOf(" HTTP")) + " in round " + round, e);
                    }
                }
            }
        }
    }

    private void readResponse(final Socket socket) throws IOException {
        StringBuilder response = new StringBuilder();
        byte[] buffer = new byte[1024];
        while (response.indexOf(BODY) < 0) {
            int length = socket.getInputStream().read(buffer);
            if (length < 0) {
                throw new EOFException("connection closed after: " + response);
            }
            response.append(new String(buffer, 0, length, StandardCharsets.US_ASCII));
        }
    }
}
