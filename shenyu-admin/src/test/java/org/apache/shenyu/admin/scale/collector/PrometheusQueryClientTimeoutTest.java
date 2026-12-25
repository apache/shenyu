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

package org.apache.shenyu.admin.scale.collector;

import com.fasterxml.jackson.databind.JsonNode;
import com.sun.net.httpserver.HttpHandler;
import com.sun.net.httpserver.HttpServer;
import io.kubernetes.client.openapi.models.V1Deployment;
import org.apache.shenyu.admin.config.properties.DeploymentProperties;
import org.apache.shenyu.admin.scale.config.PrometheusProperties;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery.LookupStatus;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery.OwnedPod;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery.OwnedPodsSnapshot;
import org.apache.shenyu.admin.scale.scaler.ActiveStreamsScaleDownGuard;
import org.apache.shenyu.admin.scale.scaler.ActiveStreamsTelemetryClient;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;

import java.io.IOException;
import java.io.OutputStream;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.time.Clock;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Tests that Prometheus queries use bounded timeouts and timeouts fail closed for scale-down.
 */
class PrometheusQueryClientTimeoutTest {

    private HttpServer server;

    private ExecutorService executor;

    @AfterEach
    void tearDown() {
        if (Objects.nonNull(server)) {
            server.stop(0);
            server = null;
        }
        if (Objects.nonNull(executor)) {
            executor.shutdownNow();
            executor = null;
        }
    }

    @Test
    void testTimeoutDefaultsAndBounds() {
        PrometheusProperties properties = new PrometheusProperties();
        assertEquals(PrometheusProperties.DEFAULT_REQUEST_TIMEOUT_MS, properties.effectiveRequestTimeoutMs());
        assertEquals(PrometheusProperties.DEFAULT_CONNECT_TIMEOUT_MS, properties.effectiveConnectTimeoutMs());
        assertEquals(PrometheusProperties.DEFAULT_READ_TIMEOUT_MS, properties.effectiveReadTimeoutMs());
        assertEquals(PrometheusProperties.DEFAULT_CALL_TIMEOUT_MS, properties.effectiveCallTimeoutMs());

        properties.setRequestTimeoutMs(0L);
        assertEquals(PrometheusProperties.DEFAULT_REQUEST_TIMEOUT_MS, properties.effectiveRequestTimeoutMs());
        properties.setRequestTimeoutMs(Long.MAX_VALUE);
        assertEquals(PrometheusProperties.MAX_TIMEOUT_MS, properties.effectiveRequestTimeoutMs());

        properties.setRequestTimeoutMs(PrometheusProperties.MAX_TIMEOUT_MS);
        properties.setConnectTimeoutMs(0L);
        properties.setReadTimeoutMs(-1L);
        properties.setCallTimeoutMs(Long.MAX_VALUE);
        assertEquals(PrometheusProperties.DEFAULT_CONNECT_TIMEOUT_MS, properties.effectiveConnectTimeoutMs());
        assertEquals(PrometheusProperties.DEFAULT_READ_TIMEOUT_MS, properties.effectiveReadTimeoutMs());
        assertEquals(PrometheusProperties.MAX_TIMEOUT_MS, properties.effectiveCallTimeoutMs());

        // Per-phase timeouts are capped by the request ceiling.
        properties.setRequestTimeoutMs(1_000L);
        properties.setReadTimeoutMs(5_000L);
        assertEquals(1_000L, properties.effectiveReadTimeoutMs());
        assertEquals(1_000L, properties.effectiveConnectTimeoutMs());
    }

    @Test
    void testNonCompletingResponseTimesOutAsUnavailable() throws Exception {
        CountDownLatch release = new CountDownLatch(1);
        String url = start(exchange -> {
            try {
                release.await(4, TimeUnit.SECONDS);
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
            }
            byte[] body = "{\"status\":\"success\"}".getBytes(StandardCharsets.UTF_8);
            exchange.getResponseHeaders().add("Content-Type", "application/json");
            exchange.sendResponseHeaders(200, body.length);
            try (OutputStream out = exchange.getResponseBody()) {
                out.write(body);
            } catch (IOException ignored) {
                // the client already closed the timed-out connection
            }
        });
        try {
            PrometheusQueryClient client = new PrometheusQueryClient(properties(url, 500L, 250L, 600L));
            long start = System.nanoTime();
            JsonNode result = client.executeInstantQuery("active_streams", "up");
            long elapsedMs = TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - start);

            assertNull(result);
            assertTrue(elapsedMs < 3000L, "non-completing Prometheus response must be bounded, elapsed=" + elapsedMs);
        } finally {
            release.countDown();
        }
    }

    @Test
    void testDrippingResponseHitsWholeCallTimeout() throws Exception {
        String url = start(exchange -> {
            exchange.getResponseHeaders().add("Content-Type", "application/json");
            exchange.sendResponseHeaders(200, 0);
            try (OutputStream out = exchange.getResponseBody()) {
                for (int i = 0; i < 40; i++) {
                    out.write(' ');
                    out.flush();
                    try {
                        Thread.sleep(100L);
                    } catch (InterruptedException e) {
                        Thread.currentThread().interrupt();
                        return;
                    }
                }
            } catch (IOException ignored) {
                // the client already closed the timed-out connection
            }
        });
        PrometheusQueryClient client = new PrometheusQueryClient(properties(url, 500L, 1_000L, 400L));
        long start = System.nanoTime();
        JsonNode result = client.executeInstantQuery("active_streams", "up");
        long elapsedMs = TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - start);

        assertNull(result);
        assertTrue(elapsedMs < 3000L, "slow streaming Prometheus response must hit the call timeout, elapsed=" + elapsedMs);
    }

    @Test
    void testPrometheusTimeoutSkipsScaleDown() throws Exception {
        CountDownLatch release = new CountDownLatch(1);
        String url = start(exchange -> {
            try {
                release.await(4, TimeUnit.SECONDS);
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
            }
            byte[] body = "{\"status\":\"success\"}".getBytes(StandardCharsets.UTF_8);
            exchange.getResponseHeaders().add("Content-Type", "application/json");
            exchange.sendResponseHeaders(200, body.length);
            try (OutputStream out = exchange.getResponseBody()) {
                out.write(body);
            } catch (IOException ignored) {
                // the client already closed the timed-out connection
            }
        });
        try {
            final PrometheusProperties prometheusProperties = properties(url, 500L, 250L, 600L);
            DeploymentProperties deploymentProperties = new DeploymentProperties();
            deploymentProperties.setNamespace("shenyu");
            ScaleProperties scaleProperties = new ScaleProperties();
            scaleProperties.setBlockScaleDownWithActiveStreams(true);
            scaleProperties.setMaxMetricStalenessMs(60_000L);
            ActiveStreamsTelemetryClient telemetryClient = new ActiveStreamsTelemetryClient(
                    prometheusProperties, deploymentProperties, scaleProperties, Clock.systemUTC());
            DeploymentPodDiscovery podDiscovery = mock(DeploymentPodDiscovery.class);
            V1Deployment deployment = new V1Deployment();
            when(podDiscovery.listOwnedPodsFresh(deployment)).thenReturn(new OwnedPodsSnapshot(
                    LookupStatus.OK, List.of(new OwnedPod("pod-1", null), new OwnedPod("pod-2", null))));
            ActiveStreamsScaleDownGuard guard = new ActiveStreamsScaleDownGuard(
                    scaleProperties, podDiscovery, telemetryClient, Clock.systemUTC());

            long start = System.nanoTime();
            boolean allowed = guard.isScaleDownAllowed(deployment, 2);
            long elapsedMs = TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - start);

            assertFalse(allowed, "timed-out Prometheus telemetry must skip scale-down");
            assertTrue(elapsedMs < 3000L, "scale-down guard must not block on a stalled Prometheus call, elapsed=" + elapsedMs);
        } finally {
            release.countDown();
        }
    }

    private String start(final HttpHandler handler) throws IOException {
        server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        executor = Executors.newCachedThreadPool();
        server.setExecutor(executor);
        server.createContext("/api/v1/query", handler);
        server.start();
        return "http://127.0.0.1:" + server.getAddress().getPort();
    }

    private static PrometheusProperties properties(final String url,
                                                   final long connectTimeoutMs,
                                                   final long readTimeoutMs,
                                                   final long callTimeoutMs) {
        PrometheusProperties properties = new PrometheusProperties();
        properties.setUrl(url);
        properties.setConnectTimeoutMs(connectTimeoutMs);
        properties.setReadTimeoutMs(readTimeoutMs);
        properties.setCallTimeoutMs(callTimeoutMs);
        return properties;
    }
}
