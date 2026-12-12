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
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.junit.jupiter.api.Test;

import java.io.BufferedReader;
import java.io.IOException;
import java.io.InputStreamReader;
import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.net.ServerSocket;
import java.net.Socket;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.function.BooleanSupplier;
import java.util.stream.IntStream;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

class RegisteredReadinessTest {

    @Test
    void keepIndependentResultsForTwoGatewaysProbingTheSameLiveMember() throws Exception {
        AtomicLong clock = new AtomicLong();
        try (ServerSocket service = new ServerSocket(0, 2, InetAddress.getByName("127.0.0.1"));
             RegisteredReadiness west = new RegisteredReadiness(clock::get);
             RegisteredReadiness east = new RegisteredReadiness(clock::get)) {
            service.setSoTimeout(5000);
            InetSocketAddress address = (InetSocketAddress) service.getLocalSocketAddress();
            Map<String, ReadinessProbePolicy> policies = Map.of("selector", policy(address, 500));
            Upstream member = member(address);
            west.configure("ns", policies);
            west.members("selector", Stream.of(member));
            try (Socket stalled = service.accept()) {
                final BufferedReader westRequest = consumeRequest(stalled);
                east.configure("ns", policies);
                east.members("selector", Stream.of(member));
                respondHealthy(service);
                await(() -> east.allowsDomain("selector", member.buildDomain()));
                // The west gateway actually hit its deadline and closed its connection while east was admitted.
                assertEquals(-1, westRequest.read());
            }
            assertTrue(west.filter("selector", List.of(member)).isEmpty());
            assertEquals(List.of(member), east.filter("selector", List.of(member)));
            west.members("selector", Stream.of(member));
            east.members("selector", Stream.of(member));
            assertFalse(west.allowsDomain("selector", member.buildDomain()));
            assertEquals(List.of(member), east.filter("selector", List.of(member)));
            clock.addAndGet(15000);
            assertFalse(east.allowsDomain("selector", member.buildDomain()));
        }
    }

    private static void respondHealthy(final ServerSocket service) throws IOException {
        try (Socket healthy = service.accept()) {
            consumeRequest(healthy);
            healthy.getOutputStream().write("HTTP/1.1 204 No Content\r\nConnection: close\r\n\r\n".getBytes(StandardCharsets.US_ASCII));
        }
    }

    private static BufferedReader consumeRequest(final Socket inbound) throws IOException {
        inbound.setSoTimeout(5000);
        BufferedReader input = new BufferedReader(new InputStreamReader(inbound.getInputStream(), StandardCharsets.US_ASCII));
        assertEquals("HEAD /ready HTTP/1.1", input.readLine());
        for (String line = input.readLine(); !line.isEmpty(); line = input.readLine()) {
            assertTrue(line.contains(":"));
        }
        return input;
    }

    @Test
    void removedMembershipCancelsAttemptAndReadditionStartsCold() throws Exception {
        CountDownLatch received = new CountDownLatch(1);
        CountDownLatch release = new CountDownLatch(1);
        HttpServer server = HttpServer.create(new InetSocketAddress(InetAddress.getByName("127.0.0.1"), 0), 0);
        server.createContext("/ready", exchange -> {
            try (exchange) {
                received.countDown();
                waitFor(release);
                exchange.sendResponseHeaders(204, -1);
            }
        });
        server.start();
        try (RegisteredReadiness gate = new RegisteredReadiness(() -> 0L)) {
            Upstream up = member(server.getAddress());
            gate.configure("ns", Map.of("selector", policy(server.getAddress(), 2000)));
            gate.members("selector", Stream.of(up));
            assertTrue(received.await(5, TimeUnit.SECONDS));
            gate.members("selector", Stream.empty());
            release.countDown();
            assertTrue(gate.filter("selector", List.of(up)).isEmpty());
            up.setReadinessMembership(new Upstream.ReadinessMembership("other", "provider", "row"));
            gate.members("selector", Stream.of(up));
            assertFalse(gate.allowsDomain("selector", up.buildDomain()));
            up.setReadinessMembership(new Upstream.ReadinessMembership("ns", "provider", "row"));
            gate.members("selector", Stream.of(up));
            assertFalse(gate.allowsDomain("selector", up.buildDomain()));
            await(() -> gate.allowsDomain("selector", up.buildDomain()));
            up.setDraining(true);
            gate.members("selector", Stream.of(up));
            assertFalse(gate.allowsDomain("selector", up.buildDomain()));
        } finally {
            release.countDown();
            server.stop(0);
        }
    }

    @Test
    void boundConcurrentNetworkChecksAcrossSelectors() throws Exception {
        int maximum = 8;
        CountDownLatch full = new CountDownLatch(maximum);
        CountDownLatch release = new CountDownLatch(1);
        AtomicInteger calls = new AtomicInteger();
        HttpServer server = HttpServer.create(new InetSocketAddress(InetAddress.getByName("127.0.0.1"), 0), 0);
        server.createContext("/ready", exchange -> {
            try (exchange) {
                calls.incrementAndGet();
                full.countDown();
                waitFor(release);
                exchange.sendResponseHeaders(204, -1);
            }
        });
        ExecutorService serverWorkers = Executors.newCachedThreadPool();
        server.setExecutor(serverWorkers);
        server.start();
        try (RegisteredReadiness gate = new RegisteredReadiness(() -> 0L)) {
            ReadinessProbePolicy policy = policy(server.getAddress(), 5000);
            Map<String, ReadinessProbePolicy> policies = IntStream.range(0, maximum + 2).boxed()
                    .collect(java.util.stream.Collectors.toMap(i -> "s" + i, i -> policy));
            gate.configure("ns", policies);
            policies.keySet().forEach(id -> gate.members(id, Stream.of(member(server.getAddress()))));
            assertTrue(full.await(5, TimeUnit.SECONDS));
            assertEquals(maximum, calls.get());
            release.countDown();
            await(() -> calls.get() == policies.size());
        } finally {
            release.countDown();
            server.stop(0);
            serverWorkers.shutdownNow();
        }
    }

    private static ReadinessProbePolicy policy(final InetSocketAddress address, final int timeout) {
        return new ReadinessProbePolicy(Set.of(address), "HEAD /ready 204", 5000, timeout, 1, 1, 1, 5000, 15000);
    }

    private static Upstream member(final InetSocketAddress address) {
        Upstream up = Upstream.builder().url("127.0.0.1:" + address.getPort()).protocol("http://").status(true).build();
        up.setReadinessMembership(new Upstream.ReadinessMembership("ns", "provider", "row"));
        up.setMetadata(Map.of(ReadinessProbePolicy.CAPABILITY, "HEAD /ready 204"));
        return up;
    }

    private static void waitFor(final CountDownLatch release) throws IOException {
        try {
            if (!release.await(5, TimeUnit.SECONDS)) {
                throw new IOException("Test fixture timed out");
            }
        } catch (InterruptedException interrupted) {
            Thread.currentThread().interrupt();
            throw new IOException(interrupted);
        }
    }

    private static void await(final BooleanSupplier condition) throws InterruptedException {
        long deadline = System.nanoTime() + Duration.ofSeconds(5).toNanos();
        while (!condition.getAsBoolean() && System.nanoTime() < deadline) {
            Thread.sleep(10);
        }
        assertTrue(condition.getAsBoolean());
    }
}
