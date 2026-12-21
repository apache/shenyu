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

package org.apache.shenyu.admin.scale.scaler;

import com.sun.net.httpserver.HttpServer;
import org.apache.shenyu.admin.config.properties.DeploymentProperties;
import org.apache.shenyu.admin.scale.collector.PrometheusQueryClient;
import org.apache.shenyu.admin.scale.collector.provider.MetricData;
import org.apache.shenyu.admin.scale.config.PrometheusProperties;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.junit.jupiter.api.Test;

import java.io.IOException;
import java.io.OutputStream;
import java.net.InetSocketAddress;
import java.net.URLDecoder;
import java.nio.charset.StandardCharsets;
import java.time.Instant;
import java.util.HashSet;
import java.util.Set;
import java.util.TreeSet;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests {@link ActiveStreamsTelemetryClient} exact-Pod PromQL construction, POST fallback,
 * deduplication, and fail-closed validation.
 */
public final class ActiveStreamsTelemetryClientTest {

    @Test
    public void testExactPodsPromQlDeduplicationAndFractionalStaleness() throws IOException {
        final AtomicReference<String> capturedQuery = new AtomicReference<>();
        final AtomicReference<String> capturedMethod = new AtomicReference<>();
        final AtomicReference<String> responseJson = new AtomicReference<>();
        final HttpServer server = startServer(capturedQuery, capturedMethod, responseJson);
        try {
            final PrometheusProperties prom = new PrometheusProperties();
            prom.setUrl("http://127.0.0.1:" + server.getAddress().getPort());
            final DeploymentProperties deploy = deployment("shenyu-prod");
            final ScaleProperties scale = new ScaleProperties();
            scale.setMaxMetricStalenessMs(45_500L);
            final ActiveStreamsTelemetryClient client = new ActiveStreamsTelemetryClient(prom, deploy, scale);
            final Set<String> expectedPods = Set.of("gw.pod-2", "gw-pod-1");

            responseJson.set("{\"status\":\"success\",\"warnings\":[\"partial scrape\"],"
                    + "\"data\":{\"resultType\":\"vector\",\"result\":["
                    + "{\"metric\":{\"pod\":\"gw-pod-1\",\"protocol\":\"sse\",\"job\":\"a\"},\"value\":[1700000100,\"2\"]},"
                    + "{\"metric\":{\"pod\":\"gw-pod-1\",\"protocol\":\"sse\",\"job\":\"b\"},\"value\":[1700000102,\"3\"]},"
                    + "{\"metric\":{\"pod\":\"gw-pod-1\",\"protocol\":\"websocket\"},\"value\":[1700000101,\"0\"]},"
                    + "{\"metric\":{\"pod\":\"gw.pod-2\",\"protocol\":\"sse\"},\"value\":[1700000103,\"0\"]},"
                    + "{\"metric\":{\"pod\":\"gw.pod-2\",\"protocol\":\"websocket\"},\"value\":[1700000104,\"1\"]},"
                    + "{\"metric\":{\"pod\":\"gateway-canary-1\",\"protocol\":\"sse\"},\"value\":[1700000104,\"99\"]}"
                    + "]}}");
            final MetricData complete = client.fetchCompleteActiveStreams(expectedPods);
            assertNotNull(complete);
            assertEquals("GET", capturedMethod.get());
            assertEquals(4.0D, complete.value());
            assertEquals(Instant.ofEpochSecond(1_700_000_100L), complete.sampleTime());
            assertTrue(complete.hasWarnings());

            final String expectedSelector =
                    "shenyu_gateway_streams_active{namespace='shenyu-prod', pod=~'gw-pod-1|gw\\\\.pod-2', protocol=~'sse|websocket'}";
            assertEquals(
                    "(" + expectedSelector + ") and ((time() - timestamp(" + expectedSelector + ")) <= 45.5)",
                    capturedQuery.get());

            assertPostFallbackForLargePodSet(client, capturedMethod, responseJson);
        } finally {
            server.stop(0);
        }
    }

    @Test
    public void testStalenessDisabledAndMalformedPayloadsFailClosed() throws IOException {
        final AtomicReference<String> capturedQuery = new AtomicReference<>();
        final AtomicReference<String> capturedMethod = new AtomicReference<>();
        final AtomicReference<String> responseJson = new AtomicReference<>();
        final HttpServer server = startServer(capturedQuery, capturedMethod, responseJson);
        try {
            final PrometheusProperties prom = new PrometheusProperties();
            prom.setUrl("http://127.0.0.1:" + server.getAddress().getPort());
            final DeploymentProperties deploy = deployment("shenyu");
            final ScaleProperties scale = new ScaleProperties();
            final ActiveStreamsTelemetryClient client = new ActiveStreamsTelemetryClient(prom, deploy, scale);
            final Set<String> expectedPods = Set.of("gw-pod-1", "gw-pod-2");

            assertDisabledStalenessStillRejectsMissingOrInvalidSamples(
                    client, expectedPods, scale, capturedQuery, responseJson);
            assertUnsupportedResultTypesFailClosed(client, expectedPods, responseJson);
            assertInvalidInputsShortCircuitWithoutCallingPrometheus(prom, deploy, scale, capturedQuery);
        } finally {
            server.stop(0);
        }
    }

    private void assertPostFallbackForLargePodSet(final ActiveStreamsTelemetryClient client,
                                                  final AtomicReference<String> capturedMethod,
                                                  final AtomicReference<String> responseJson) {
        final Set<String> manyPods = new TreeSet<>();
        final StringBuilder resultItems = new StringBuilder();
        for (int i = 0; i < 40; i++) {
            final String pod = "shenyu-gateway-edge-production-cluster-pod-" + String.format("%05d", i);
            manyPods.add(pod);
            if (i > 0) {
                resultItems.append(',');
            }
            resultItems.append("{\"metric\":{\"pod\":\"").append(pod)
                    .append("\",\"protocol\":\"sse\"},\"value\":[1700000100,\"0\"]},")
                    .append("{\"metric\":{\"pod\":\"").append(pod)
                    .append("\",\"protocol\":\"websocket\"},\"value\":[1700000100,\"0\"]}");
        }
        responseJson.set("{\"status\":\"success\",\"data\":{\"resultType\":\"vector\",\"result\":["
                + resultItems + "]}}");
        final MetricData result = client.fetchCompleteActiveStreams(manyPods);
        assertNotNull(result);
        assertEquals("POST", capturedMethod.get());
        assertEquals(0.0D, result.value());
    }

    private void assertDisabledStalenessStillRejectsMissingOrInvalidSamples(final ActiveStreamsTelemetryClient client,
                                                                            final Set<String> expectedPods,
                                                                            final ScaleProperties scale,
                                                                            final AtomicReference<String> capturedQuery,
                                                                            final AtomicReference<String> responseJson) {
        for (long disabledStaleness : new long[]{0L, -1L}) {
            scale.setMaxMetricStalenessMs(disabledStaleness);
            responseJson.set("{\"status\":\"success\",\"data\":{\"resultType\":\"vector\",\"result\":["
                    + "{\"metric\":{\"pod\":\"gw-pod-1\",\"protocol\":\"sse\"},\"value\":[1700000100,\"0\"]},"
                    + "{\"metric\":{\"pod\":\"gw-pod-1\",\"protocol\":\"websocket\"},\"value\":[1700000100,\"0\"]},"
                    + "{\"metric\":{\"pod\":\"gw-pod-2\",\"protocol\":\"sse\"},\"value\":[1700000100,\"0\"]}"
                    + "]}}");
            assertNull(client.fetchCompleteActiveStreams(expectedPods));
            assertEquals("shenyu_gateway_streams_active{namespace='shenyu', pod=~'gw-pod-1|gw-pod-2', protocol=~'sse|websocket'}",
                    capturedQuery.get());

            for (String invalidTimestamp : new String[]{"null", "\"NaN\"", "\"Infinity\"", "{\"bad\":1}"}) {
                responseJson.set("{\"status\":\"success\",\"data\":{\"resultType\":\"vector\",\"result\":["
                        + "{\"metric\":{\"pod\":\"gw-pod-1\",\"protocol\":\"sse\"},\"value\":[" + invalidTimestamp + ",\"0\"]},"
                        + "{\"metric\":{\"pod\":\"gw-pod-1\",\"protocol\":\"websocket\"},\"value\":[1700000100,\"0\"]},"
                        + "{\"metric\":{\"pod\":\"gw-pod-2\",\"protocol\":\"sse\"},\"value\":[1700000100,\"0\"]},"
                        + "{\"metric\":{\"pod\":\"gw-pod-2\",\"protocol\":\"websocket\"},\"value\":[1700000100,\"0\"]}"
                        + "]}}");
                assertNull(client.fetchCompleteActiveStreams(expectedPods));
            }
        }

        for (String invalidVal : new String[]{"{\"bad\":1}", "true", "\"NaN\"", "\"Infinity\"", "\"-1\""}) {
            responseJson.set("{\"status\":\"success\",\"data\":{\"resultType\":\"vector\",\"result\":["
                    + "{\"metric\":{\"pod\":\"gw-pod-1\",\"protocol\":\"sse\"},\"value\":[1700000100," + invalidVal + "]},"
                    + "{\"metric\":{\"pod\":\"gw-pod-1\",\"protocol\":\"websocket\"},\"value\":[1700000100,\"0\"]},"
                    + "{\"metric\":{\"pod\":\"gw-pod-2\",\"protocol\":\"sse\"},\"value\":[1700000100,\"0\"]},"
                    + "{\"metric\":{\"pod\":\"gw-pod-2\",\"protocol\":\"websocket\"},\"value\":[1700000100,\"0\"]}"
                    + "]}}");
            assertNull(client.fetchCompleteActiveStreams(expectedPods));
        }
    }

    private void assertUnsupportedResultTypesFailClosed(final ActiveStreamsTelemetryClient client,
                                                        final Set<String> expectedPods,
                                                        final AtomicReference<String> responseJson) {
        responseJson.set("{\"status\":\"success\",\"data\":{\"resultType\":\"matrix\",\"result\":[{\"values\":[]}]}}");
        assertNull(client.fetchCompleteActiveStreams(expectedPods));

        responseJson.set("{\"status\":\"success\",\"data\":{\"resultType\":\"scalar\",\"result\":[1700000100,\"0\"]}}");
        assertNull(client.fetchCompleteActiveStreams(expectedPods));

        responseJson.set("{\"status\":\"error\",\"data\":{\"resultType\":\"vector\",\"result\":[]}}");
        assertNull(client.fetchCompleteActiveStreams(expectedPods));
    }

    private void assertInvalidInputsShortCircuitWithoutCallingPrometheus(final PrometheusProperties prom,
                                                                         final DeploymentProperties deploy,
                                                                         final ScaleProperties scale,
                                                                         final AtomicReference<String> capturedQuery) {
        capturedQuery.set(null);
        final ActiveStreamsTelemetryClient client = new ActiveStreamsTelemetryClient(prom, deploy, scale);
        assertNull(client.fetchCompleteActiveStreams(null));
        assertNull(client.fetchCompleteActiveStreams(Set.of()));
        assertNull(client.fetchCompleteActiveStreams(Set.of(" ")));
        assertNull(client.fetchCompleteActiveStreams(Set.of("bad'pod")));
        Set<String> withNull = new HashSet<>();
        withNull.add("gw-pod-1");
        withNull.add(null);
        assertNull(PrometheusQueryClient.joinEscapedPodNames(withNull));
        assertNull(client.fetchCompleteActiveStreams(withNull));

        for (String unsafeNamespace : new String[]{" ", "ns'quote", "ns\"dquote", "ns`bt", "ns\\bs", "ns\nnl"}) {
            deploy.setNamespace(unsafeNamespace);
            assertNull(client.fetchCompleteActiveStreams(Set.of("gw-pod-1")));
        }
        assertNull(capturedQuery.get());
    }

    private HttpServer startServer(final AtomicReference<String> capturedQuery,
                                   final AtomicReference<String> capturedMethod,
                                   final AtomicReference<String> responseJson) throws IOException {
        final HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        server.createContext("/api/v1/query", exchange -> {
            capturedMethod.set(exchange.getRequestMethod());
            final String raw = "POST".equals(exchange.getRequestMethod())
                    ? new String(exchange.getRequestBody().readAllBytes(), StandardCharsets.UTF_8)
                    : exchange.getRequestURI().getRawQuery();
            capturedQuery.set(URLDecoder.decode(raw.substring(raw.indexOf("query=") + 6), StandardCharsets.UTF_8));
            final byte[] payload = responseJson.get().getBytes(StandardCharsets.UTF_8);
            exchange.sendResponseHeaders(200, payload.length);
            try (OutputStream out = exchange.getResponseBody()) {
                out.write(payload);
            }
        });
        server.start();
        return server;
    }

    private DeploymentProperties deployment(final String namespace) {
        final DeploymentProperties deploy = new DeploymentProperties();
        deploy.setNamespace(namespace);
        deploy.setName("shenyu-bootstrap");
        return deploy;
    }
}
