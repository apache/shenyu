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

package org.apache.shenyu.admin.listener.websocket;

import com.google.gson.JsonParser;
import jakarta.websocket.RemoteEndpoint;
import jakarta.websocket.SendHandler;
import jakarta.websocket.SendResult;
import jakarta.websocket.Session;
import org.apache.shenyu.benchmark.DivideGatewayBenchmark;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.plugin.base.cache.CommonDiscoveryUpstreamDataSubscriber;
import org.apache.shenyu.plugin.divide.handler.DivideUpstreamDataHandler;
import org.apache.shenyu.plugin.sync.data.websocket.client.ShenyuWebsocketClient;
import org.java_websocket.WebSocket;
import org.java_websocket.handshake.ClientHandshake;
import org.java_websocket.server.WebSocketServer;
import reactor.core.publisher.Mono;
import reactor.netty.DisposableServer;
import reactor.netty.http.server.HttpServer;

import java.net.InetSocketAddress;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.withSettings;

/** Opt-in loopback measurement. Run in a dedicated JVM via run-discovery.py. */
public final class DiscoveryConvergenceBenchmark {
    private static final int WORKERS = 4;
    private static final String HOST = "127.0.0.1";
    private static final String NAMESPACE = "ns-orders";
    private static final HttpClient CLIENT = HttpClient.newBuilder().version(HttpClient.Version.HTTP_1_1).build();
    private static final WebsocketDataChangedListener LISTENER = new WebsocketDataChangedListener(true);

    private DiscoveryConvergenceBenchmark() { }

    public static void main(final String[] args) {
        try {
            run(Integer.parseInt(args[0]), Integer.parseInt(args[1]), args[2], Integer.parseInt(args[3]), Path.of(args[4]));
            System.exit(0);
        } catch (Throwable error) {
            error.printStackTrace();
            System.exit(1);
        }
    }

    private static void run(final int size, final int padding, final String mode, final int rounds, final Path output) throws Exception {
        boolean compact = mode.equals("compact");
        DiscoverySyncData bulk = snapshot(size, padding, "A");
        DisposableServer a = backend("A");
        DisposableServer b = backend("B");
        DisposableServer gateway = DivideGatewayBenchmark.startGateway(new int[0], 0, false);
        HttpRequest request = HttpRequest.newBuilder(URI.create("http://" + HOST + ":" + gateway.port() + "/test"))
                .timeout(Duration.ofSeconds(10)).build();
        List<DiscoverySyncData> first = List.of(bulk, marker(a.port()));
        List<DiscoverySyncData> second = List.of(snapshot(size, padding, "B"), marker(b.port()));
        Bridge bridge = new Bridge();
        bridge.start();
        URI address = URI.create("ws://" + HOST + ":" + bridge.port.get(10, TimeUnit.SECONDS) + "/websocket");
        Map<String, String> headers = compact
                ? Map.of(Constants.X_SHENYU_DISCOVERY_PAYLOAD, Constants.COMPACT_DISCOVERY_PAYLOAD_V1) : Map.of();
        var subscriber = new CommonDiscoveryUpstreamDataSubscriber(List.of(new DivideUpstreamDataHandler()));
        ShenyuWebsocketClient client = new ShenyuWebsocketClient(address, headers, null, List.of(), List.of(),
                List.of(), List.of(subscriber), List.of(), NAMESPACE, gateway.port());
        try {
            if (!client.isOpen() || bridge.capable.get(10, TimeUnit.SECONDS) != compact) {
                throw new IllegalStateException("Unexpected Discovery handshake");
            }
            publish(first);
            if (bridge.full.get(10, TimeUnit.SECONDS) == compact) {
                throw new IllegalStateException("Unexpected Discovery representation");
            }
            awaitCache(bulk.getSelectorId(), size / 2);
            awaitCache(DivideGatewayBenchmark.SELECTOR, 1);
            checkBulk(bulk, "A");
            if (!get(request).equals("A")) {
                throw new IllegalStateException("Initial routing failed");
            }
            List<String> rows = new ArrayList<>();
            rows.add("upstreams,padding,mode,phase,round,observed_ns,requests,p99_ns,overlap_requests,overlap_p99_ns");
            for (String row : measure(request, first, second, rounds)) {
                rows.add(size + "," + padding + "," + mode + "," + row);
            }
            Files.write(output, rows);
        } finally {
            client.nowClose();
            bridge.stop(3000);
            gateway.disposeNow();
            b.disposeNow();
            a.disposeNow();
        }
    }

    private static DisposableServer backend(final String value) {
        return HttpServer.create().host(HOST).port(0).handle((req, res) -> res.sendString(Mono.just(value))).bindNow();
    }

    private static DiscoverySyncData snapshot(final int size, final int padding, final String revision) {
        DiscoverySyncData data = DiscoveryPayloadBenchmark.snapshot(size, padding);
        var first = data.getUpstreamDataList().get(0);
        var props = JsonParser.parseString(first.getProps()).getAsJsonObject();
        props.addProperty("revision", revision);
        first.setProps(props.toString());
        return data;
    }

    private static DiscoverySyncData marker(final int port) {
        DiscoverySyncData marker = DiscoveryPayloadBenchmark.snapshot(1, 0);
        marker.setSelectorId(DivideGatewayBenchmark.SELECTOR);
        marker.setSelectorName(DivideGatewayBenchmark.SELECTOR);
        marker.getUpstreamDataList().get(0).setUrl(HOST + ":" + port);
        return marker;
    }

    private static void publish(final List<DiscoverySyncData> items) {
        LISTENER.onDiscoveryUpstreamChanged(items, DataEventTypeEnum.REFRESH);
    }

    private static void awaitCache(final String selector, final int count) throws Exception {
        long start = System.nanoTime();
        while (true) {
            var cached = UpstreamCacheManager.getInstance().findAllUpstreamListBySelectorId(selector);
            if (cached != null && cached.size() == count) {
                return;
            }
            if (System.nanoTime() - start > TimeUnit.SECONDS.toNanos(20)) {
                throw new IllegalStateException("Discovery cache did not converge for " + selector);
            }
            Thread.sleep(5);
        }
    }

    private static String get(final HttpRequest request) throws Exception {
        HttpResponse<String> response = CLIENT.send(request, HttpResponse.BodyHandlers.ofString());
        if (response.statusCode() != 200 || !List.of("A", "B").contains(response.body())) {
            throw new IllegalStateException("Unexpected response " + response.statusCode() + " " + response.body());
        }
        return response.body();
    }

    private record Sample(long start, long nanos) { }

    private static final class Window {
        private final CountDownLatch ready = new CountDownLatch(WORKERS);
        private final CompletableFuture<Long> hit = new CompletableFuture<>();
        private final String expected;
        private volatile boolean stop;

        Window(final String expected) {
            this.expected = expected;
        }

        private List<Sample> traffic(final HttpRequest request) throws Exception {
            List<Sample> samples = new ArrayList<>();
            get(request);
            ready.countDown();
            while (!stop && !Thread.currentThread().isInterrupted()) {
                long before = System.nanoTime();
                String body = get(request);
                long after = System.nanoTime();
                if (body.equals(expected)) {
                    hit.complete(after);
                }
                samples.add(new Sample(before, after - before));
            }
            return samples;
        }

        String measure(final ExecutorService pool, final HttpRequest request,
                       final List<DiscoverySyncData> items, final boolean refresh) throws Exception {
            List<Future<List<Sample>>> workers = new ArrayList<>();
            for (int i = 0; i < WORKERS; i++) {
                workers.add(pool.submit(() -> traffic(request)));
            }
            if (!ready.await(15, TimeUnit.SECONDS)) {
                throw new IllegalStateException("HTTP workers not ready");
            }
            long start = System.nanoTime();
            if (refresh) {
                publish(items);
            }
            long observed = hit.get(30, TimeUnit.SECONDS);
            // Keep traffic running for at least one second and through slow refreshes.
            TimeUnit.NANOSECONDS.sleep(TimeUnit.SECONDS.toNanos(1) - (System.nanoTime() - start));
            stop = true;
            List<Sample> all = new ArrayList<>();
            for (var worker : workers) {
                all.addAll(worker.get());
            }
            all.removeIf(s -> s.start < start);
            if (!get(request).equals(expected) || all.isEmpty() || (refresh && observed <= start)) {
                throw new IllegalStateException("Unstable route or empty sample");
            }
            checkBulk(items.get(0), expected);
            List<Sample> overlap = all.stream().filter(s -> refresh && s.start < observed).toList();
            return (refresh ? observed - start : "") + "," + all.size() + "," + p99(all)
                    + "," + overlap.size() + "," + p99(overlap);
        }
    }

    private static List<String> measure(final HttpRequest request, final List<DiscoverySyncData> first,
                                        final List<DiscoverySyncData> second, final int rounds) throws Exception {
        var pool = Executors.newFixedThreadPool(WORKERS);
        List<String> rows = new ArrayList<>();
        try {
            // Two unrecorded switches warm both targets. Each control stays on the preceding target.
            for (int i = -2; i < rounds; i++) {
                boolean toB = i % 2 == 0;
                if (i >= 0) {
                    var control = new Window(toB ? "A" : "B");
                    rows.add("control," + i + "," + control.measure(pool, request, toB ? first : second, false));
                }
                var refresh = new Window(toB ? "B" : "A");
                String result = refresh.measure(pool, request, toB ? second : first, true);
                if (i >= 0) {
                    rows.add("refresh," + i + "," + result);
                }
            }
        } finally {
            pool.shutdownNow();
        }
        return rows;
    }

    private static void checkBulk(final DiscoverySyncData bulk, final String expected) {
        var cached = UpstreamCacheManager.getInstance().findAllUpstreamListBySelectorId(bulk.getSelectorId());
        if (cached == null || cached.size() != bulk.getUpstreamDataList().size() / 2
                || cached.stream().noneMatch(u -> expected.equals(u.getMetadata().get("revision")))) {
            throw new IllegalStateException("Bulk selector did not apply revision " + expected);
        }
    }

    private static String p99(final List<Sample> samples) {
        if (samples.size() < 100) {
            return "";
        }
        long[] values = samples.stream().mapToLong(Sample::nanos).sorted().toArray();
        return Long.toString(values[(int) Math.ceil(values.length * 0.99) - 1]);
    }

    // Adapt the real loopback WebSocket to the Jakarta async send interface used by the Admin collector.
    private static final class Bridge extends WebSocketServer {
        private final CompletableFuture<Integer> port = new CompletableFuture<>();
        private final CompletableFuture<Boolean> capable = new CompletableFuture<>();
        private final CompletableFuture<Boolean> full = new CompletableFuture<>();
        private final WebsocketCollector collector = new WebsocketCollector();
        private final Session session = mock(Session.class, withSettings().stubOnly());

        Bridge() {
            super(new InetSocketAddress(HOST, 0), 1);
        }

        @Override
        public void onStart() {
            port.complete(getPort());
        }

        @Override
        public void onOpen(final WebSocket socket, final ClientHandshake handshake) {
            boolean compact = Constants.COMPACT_DISCOVERY_PAYLOAD_V1.equals(handshake.getFieldValue(Constants.X_SHENYU_DISCOVERY_PAYLOAD));
            Map<String, Object> properties = new HashMap<>();
            properties.put(Constants.SHENYU_NAMESPACE_ID, handshake.getFieldValue(Constants.SHENYU_NAMESPACE_ID));
            properties.put(Constants.X_SHENYU_DISCOVERY_PAYLOAD, compact);
            RemoteEndpoint.Async remote = mock(RemoteEndpoint.Async.class, withSettings().stubOnly());
            when(session.getUserProperties()).thenReturn(properties);
            when(session.isOpen()).thenReturn(true);
            when(session.getAsyncRemote()).thenReturn(remote);
            doAnswer(invocation -> {
                String message = invocation.getArgument(0);
                if (!full.isDone()) {
                    full.complete(message.contains("\"discoveryHandlerId\""));
                }
                socket.send(message);
                invocation.<SendHandler>getArgument(1).onResult(new SendResult());
                return null;
            }).when(remote).sendText(anyString(), any(SendHandler.class));
            collector.onOpen(session);
            capable.complete(compact);
        }

        @Override
        public void onMessage(final WebSocket socket, final String message) {
            // The driver controls refresh timing. Ignore startup sync requests and heartbeats.
        }

        @Override
        public void onClose(final WebSocket socket, final int code, final String reason, final boolean remote) {
            collector.onClose(session);
        }

        @Override
        public void onError(final WebSocket socket, final Exception error) {
            error.printStackTrace();
            capable.completeExceptionally(error);
            full.completeExceptionally(error);
        }
    }
}
