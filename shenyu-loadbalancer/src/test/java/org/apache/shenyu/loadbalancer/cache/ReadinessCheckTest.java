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

package org.apache.shenyu.loadbalancer.cache;

import com.sun.net.httpserver.HttpServer;
import org.apache.shenyu.common.dto.convert.rule.impl.ReadinessProbePolicy;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.net.ServerSocket;
import java.net.Socket;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.Set;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTimeoutPreemptively;
import static org.junit.jupiter.api.Assertions.assertTrue;

class ReadinessCheckTest {

    @Test
    void useOnlyTheApprovedMethodAndPathAndNeverFollowRedirects() throws Exception {
        AtomicBoolean redirected = new AtomicBoolean();
        HttpServer service = HttpServer.create(new InetSocketAddress(InetAddress.getByName("127.0.0.1"), 0), 0);
        service.createContext("/ready", exchange -> {
            try (exchange) {
                assertEquals("GET", exchange.getRequestMethod());
                assertNull(exchange.getRequestHeaders().getFirst("Authorization"));
                assertNull(exchange.getRequestHeaders().getFirst("Cookie"));
                exchange.getResponseHeaders().add("Location", "/elsewhere");
                exchange.sendResponseHeaders(302, -1);
            }
        });
        service.createContext("/elsewhere", exchange -> {
            try (exchange) {
                redirected.set(true);
                exchange.sendResponseHeaders(200, -1);
            }
        });
        service.start();
        try (ReadinessCheck check = new ReadinessCheck()) {
            assertFalse(check.execute(service.getAddress(), policy(service.getAddress(), "GET /ready 200")));
            assertFalse(redirected.get());
        } finally {
            service.stop(0);
        }
    }

    @Test
    void tcpChecksOnlyEstablishAConnection() throws Exception {
        try (ServerSocket listener = new ServerSocket(0, 1, InetAddress.getByName("127.0.0.1"));
             ReadinessCheck check = new ReadinessCheck()) {
            InetSocketAddress endpoint = (InetSocketAddress) listener.getLocalSocketAddress();
            assertTrue(check.execute(endpoint, policy(endpoint, "TCP")));
            try (Socket inbound = listener.accept()) {
                inbound.setSoTimeout(500);
                assertEquals(-1, inbound.getInputStream().read());
            }
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"HTTP/1.1 200 OK", "HTTP/1.1 200 OK\r\n", "HTTP/1.1 200 OK\r\nMissing-colon\r\n\r\n", "HTTP/1.1 200 OK\n\n"})
    void requiresACompleteHttpResponseHeaderBeforeAdmittingTheMember(final String response) throws Exception {
        try (ServerSocket listener = new ServerSocket(0, 1, InetAddress.getByName("127.0.0.1"));
             ReadinessCheck check = new ReadinessCheck()) {
            InetSocketAddress endpoint = (InetSocketAddress) listener.getLocalSocketAddress();
            CompletableFuture<Boolean> result = CompletableFuture.supplyAsync(() -> check.execute(endpoint, policy(endpoint, "GET /ready 200")));
            listener.setSoTimeout(5000);
            try (Socket upstream = listener.accept()) {
                upstream.getOutputStream().write(response.getBytes(StandardCharsets.US_ASCII));
                upstream.shutdownOutput();
                assertFalse(result.get(5, TimeUnit.SECONDS));
            }
        }
    }

    @Test
    void cancellationClosesAnOutstandingSocketBeforeTheDeadline() throws Exception {
        try (ServerSocket listener = new ServerSocket(0, 1, InetAddress.getByName("127.0.0.1"));
             ReadinessCheck check = new ReadinessCheck()) {
            InetSocketAddress endpoint = (InetSocketAddress) listener.getLocalSocketAddress();
            CompletableFuture<Boolean> result = CompletableFuture.supplyAsync(() -> check.execute(endpoint, policy(endpoint, "HEAD /ready 200")));
            listener.setSoTimeout(2000);
            try (Socket inbound = listener.accept()) {
                check.close();
                assertTimeoutPreemptively(Duration.ofSeconds(2), () -> assertFalse(result.get(2, TimeUnit.SECONDS)));
                inbound.setSoTimeout(2000);
                assertTrue(inbound.getInputStream().readAllBytes().length < 1024);
            }
        }
    }

    private static ReadinessProbePolicy policy(final InetSocketAddress target, final String descriptor) {
        return new ReadinessProbePolicy(Set.of(target), descriptor, 5000, 5000, 1, 1, 1, 10000, 15000);
    }
}
