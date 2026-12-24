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

import com.sun.net.httpserver.HttpServer;
import org.apache.shenyu.admin.config.properties.DeploymentProperties;
import org.apache.shenyu.admin.scale.collector.provider.MetricData;
import org.apache.shenyu.admin.scale.config.PrometheusProperties;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery.LookupStatus;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery.PodSnapshot;
import org.junit.jupiter.api.Test;

import java.io.IOException;
import java.io.OutputStream;
import java.net.InetSocketAddress;
import java.net.URI;
import java.net.URLDecoder;
import java.nio.charset.StandardCharsets;
import java.time.Instant;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicReference;
import java.util.regex.Pattern;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Tests the Prometheus query request and response validation at the HTTP boundary.
 */
class PrometheusMetricsProviderTest {

    private static final String METRIC = "query_metric";

    @Test
    void shouldSendSimpleQuery() throws IOException {
        URI uri = executeQuery("", "up", 0L);
        assertEquals("/api/v1/query", uri.getRawPath());
        assertEquals("query=up", uri.getRawQuery());
    }

    @Test
    void shouldPreservePlusOperatorInQuery() throws IOException {
        URI uri = executeQuery("", "sum(up)+sum(up)", 0L);
        assertEquals("query=sum(up)+sum(up)",
                URLDecoder.decode(uri.getRawQuery(), StandardCharsets.UTF_8));
    }

    @Test
    void shouldKeepAmpersandInsideQueryParameter() throws IOException {
        URI uri = executeQuery("", "up{namespace=\"%s\",pod=\"%s\",job=\"a&b\"}", 0L);
        assertEquals(1, uri.getRawQuery().split("&").length);
        assertEquals("query=up{namespace=\"test-ns\",pod=\"test-pod\",job=\"a&b\"}",
                URLDecoder.decode(uri.getRawQuery(), StandardCharsets.UTF_8));
    }

    @Test
    void shouldKeepPrometheusBasePath() throws IOException {
        URI uri = executeQuery("/prometheus/", "up", 0L);
        assertEquals("/prometheus/api/v1/query", uri.getRawPath());
    }

    @Test
    void shouldParseScalarWarningsAndRejectInvalidResponses() throws IOException {
        String scalarJson = "{\"status\":\"success\",\"warnings\":[\"partial response\"],"
                + "\"data\":{\"resultType\":\"scalar\",\"result\":[1700000000.25,\"3.5\"]}}";
        MetricData scalar = fetchWithResponse(scalarJson, "up", 60_000L);
        assertNotNull(scalar);
        assertEquals(3.5D, scalar.value());
        assertEquals(Instant.ofEpochMilli(1700000000250L), scalar.sampleTime());
        assertTrue(scalar.hasWarnings());

        String objectValue = "{\"status\":\"success\",\"data\":{\"resultType\":\"vector\","
                + "\"result\":[{\"value\":{\"timestamp\":1700000000,\"sample\":\"1\"}}]}}";
        assertNull(fetchWithResponse(objectValue, "up", 0L));
        assertNull(fetchWithResponse(objectValue, "up", 60_000L));

        String multiSeries = "{\"status\":\"success\",\"data\":{\"resultType\":\"vector\","
                + "\"result\":[{\"value\":[1700000000,\"1\"]},{\"value\":[1700000000,\"2\"]}]}}";
        assertNull(fetchWithResponse(multiSeries, "up", 60_000L));

        String matrix = "{\"status\":\"success\",\"data\":{\"resultType\":\"matrix\",\"result\":[{\"values\":[]}]}}";
        assertNull(fetchWithResponse(matrix, "up", 60_000L));

        String nonFinite = "{\"status\":\"success\",\"data\":{\"resultType\":\"vector\","
                + "\"result\":[{\"value\":[1700000000,\"NaN\"]}]}}";
        assertNull(fetchWithResponse(nonFinite, "up", 60_000L));
    }

    @Test
    void shouldRequireSampleTimestampOnlyWhenStalenessWindowPositive() throws IOException {
        String missingTimestamp = "{\"status\":\"success\",\"data\":{\"resultType\":\"vector\","
                + "\"result\":[{\"value\":[null,\"4.0\"]}]}}";
        assertNull(fetchWithResponse(missingTimestamp, "up", 60_000L));

        MetricData allowedWithoutTimestamp = fetchWithResponse(missingTimestamp, "up", 0L);
        assertNotNull(allowedWithoutTimestamp);
        assertEquals(4.0D, allowedWithoutTimestamp.value());
        assertNull(allowedWithoutTimestamp.sampleTime());
    }

    @Test
    void shouldRejectInvalidTemplateOrUrl() {
        PrometheusProperties properties = new PrometheusProperties();
        properties.setUrl("not a url");
        properties.setQueries(Map.of(METRIC, "up{ns='%s'}"));
        ScaleProperties scaleProperties = new ScaleProperties();
        DeploymentPodDiscovery podDiscovery = mock(DeploymentPodDiscovery.class);
        PrometheusMetricsProvider invalidUrlProvider = new PrometheusMetricsProvider(
                properties, deployment(), scaleProperties, podDiscovery);
        assertNull(invalidUrlProvider.getMetricData(METRIC));

        properties.setUrl("http://127.0.0.1:9090");
        properties.setQueries(Map.of(METRIC, "up{%d}"));
        PrometheusMetricsProvider badFormatProvider = new PrometheusMetricsProvider(
                properties, deployment(), scaleProperties, podDiscovery);
        assertNull(badFormatProvider.getMetricData(METRIC));
    }

    @Test
    void shouldIsolateCanaryPrefixEscapeDotsResolveLongNamesAndPostLongQueries() throws IOException {
        AtomicReference<String> capturedQuery = new AtomicReference<>();
        AtomicReference<String> capturedMethod = new AtomicReference<>();
        HttpServer server = startEchoPromServer(capturedQuery, capturedMethod);
        try {
            DeploymentProperties deploy = deployment();
            deploy.setNamespace("shenyu");
            deploy.setName("gw.v1");
            PrometheusProperties prom = new PrometheusProperties();
            prom.setUrl("http://127.0.0.1:" + server.getAddress().getPort());
            prom.setQueries(Map.of(
                    "cpu_usage", "sum(rate(container_cpu_usage_seconds_total{namespace='%1$s', pod=~'%3$s'}[5m]))",
                    "double_quoted", "sum(up{namespace=\"%1$s\", pod=~\"%3$s\"})",
                    "custom_prefix", "sum(custom_metric{pod=~'%s.*'})",
                    "custom_positional", "sum(custom_metric{ns='%1$s', deploy='%2$s'})"));
            DeploymentPodDiscovery discovery = mock(DeploymentPodDiscovery.class);
            PrometheusMetricsProvider provider = new PrometheusMetricsProvider(
                    prom, deploy, new ScaleProperties(), discovery);

            assertDotEscapingAndCustomTemplates(provider, capturedQuery, capturedMethod);
            assertLongDeploymentPodResolutionAndPostFallback(provider, deploy, discovery, capturedQuery, capturedMethod);
        } finally {
            server.stop(0);
        }
    }

    private void assertDotEscapingAndCustomTemplates(final PrometheusMetricsProvider provider,
                                                     final AtomicReference<String> capturedQuery,
                                                     final AtomicReference<String> capturedMethod) {
        assertNotNull(provider.getMetricData("cpu_usage"));
        assertEquals("GET", capturedMethod.get());
        assertTrue(capturedQuery.get().contains("namespace='shenyu', pod=~'gw\\\\.v1-[a-z0-9]{1,10}-[a-z0-9]{5}'"));
        assertNotNull(provider.getMetricData("double_quoted"));
        assertEquals("sum(up{namespace=\"shenyu\", pod=~\"gw\\\\.v1-[a-z0-9]{1,10}-[a-z0-9]{5}\"})",
                capturedQuery.get());
        Pattern compiled = Pattern.compile("gw\\.v1-[a-z0-9]{1,10}-[a-z0-9]{5}");
        assertTrue(compiled.matcher("gw.v1-6b9f7b5c8d-abcde").matches());
        assertFalse(compiled.matcher("gwXv1-6b9f7b5c8d-abcde").matches());
        assertFalse(compiled.matcher("gateway-canary-6b9f7b5c8d-abcde").matches());
        assertFalse(compiled.matcher("gw.v1-foo-0").matches());

        assertNotNull(provider.getMetricData("custom_prefix"));
        assertEquals("sum(custom_metric{pod=~'shenyu.*'})", capturedQuery.get());
        assertNotNull(provider.getMetricData("custom_positional"));
        assertEquals("sum(custom_metric{ns='shenyu', deploy='gw.v1'})", capturedQuery.get());
    }

    private void assertLongDeploymentPodResolutionAndPostFallback(final PrometheusMetricsProvider provider,
                                                                  final DeploymentProperties deploy,
                                                                  final DeploymentPodDiscovery discovery,
                                                                  final AtomicReference<String> capturedQuery,
                                                                  final AtomicReference<String> capturedMethod) {
        String longDeploy = "shenyu-gateway-edge-production-canary-very-long-name-v1.0";
        deploy.setName(longDeploy);
        when(discovery.listActivePodsForQuery()).thenReturn(new PodSnapshot(
                LookupStatus.OK, Set.of("pod.a", "pod-b")));
        assertNotNull(provider.getMetricData("cpu_usage"));
        assertEquals("GET", capturedMethod.get());
        assertTrue(capturedQuery.get().contains("pod=~'pod-b|pod\\\\.a'")
                || capturedQuery.get().contains("pod=~'pod\\\\.a|pod-b'"));

        Set<String> manyPods = new TreeSet<>();
        for (int i = 0; i < 40; i++) {
            manyPods.add(longDeploy.substring(0, 50) + "-" + String.format("%05d", i));
        }
        when(discovery.listActivePodsForQuery()).thenReturn(new PodSnapshot(LookupStatus.OK, manyPods));
        assertNotNull(provider.getMetricData("cpu_usage"));
        assertEquals("POST", capturedMethod.get());

        capturedQuery.set(null);
        when(discovery.listActivePodsForQuery()).thenReturn(new PodSnapshot(LookupStatus.OK, Set.of()));
        assertNull(provider.getMetricData("cpu_usage"));
        assertNull(capturedQuery.get());

        when(discovery.listActivePodsForQuery()).thenReturn(new PodSnapshot(LookupStatus.UNAVAILABLE, Set.of()));
        assertNotNull(provider.getMetricData("cpu_usage"));
        assertTrue(capturedQuery.get().contains(
                "pod=~'shenyu-gateway-edge-production-canary-very-long-name-v1\\\\.0.*'"));

        deploy.setName("shenyu-gateway-edge.production-canary-very-long-deployment-name-01");
        assertNotNull(provider.getMetricData("cpu_usage"));
        assertTrue(capturedQuery.get().contains(
                "pod=~'shenyu-gateway-edge\\\\.production-canary-very-long-deployment.*'"));
        assertFalse(capturedQuery.get().contains("name-01"));
    }

    @Test
    void shouldSupportPositionalMultiMatcherAndEscapedThirdArg() throws IOException {
        AtomicReference<String> capturedQuery = new AtomicReference<>();
        AtomicReference<String> capturedMethod = new AtomicReference<>();
        HttpServer server = startEchoPromServer(capturedQuery, capturedMethod);
        try {
            DeploymentProperties deploy = deployment();
            deploy.setNamespace("shenyu");
            deploy.setName("gw.v1");
            PrometheusProperties prom = new PrometheusProperties();
            prom.setUrl("http://127.0.0.1:" + server.getAddress().getPort());
            prom.setQueries(Map.ofEntries(
                    Map.entry("escaped_third", "m{ns='%s',note='%%3$s',dep='%s'}"),
                    Map.entry("two_pods_ratio",
                            "sum(a{namespace='%1$s',pod=~'%3$s'}) / sum(b{namespace='%1$s',pod=~'%3$s'})"),
                    Map.entry("pod_first_with_raw_deploy",
                            "m{pod=~'%3$s',deploy='%2$s',ns='%1$s'}"),
                    Map.entry("get_bound", "%s"),
                    Map.entry("cpu_usage",
                            "sum(rate(container_cpu_usage_seconds_total{namespace='%1$s', pod=~'%3$s'}[5m]))")));
            DeploymentPodDiscovery discovery = mock(DeploymentPodDiscovery.class);
            PrometheusMetricsProvider provider = new PrometheusMetricsProvider(
                    prom, deploy, new ScaleProperties(), discovery);

            assertNotNull(provider.getMetricData("escaped_third"));
            assertEquals("m{ns='shenyu',note='%3$s',dep='gw.v1'}", capturedQuery.get());

            assertNotNull(provider.getMetricData("two_pods_ratio"));
            assertEquals("sum(a{namespace='shenyu',pod=~'gw\\\\.v1-[a-z0-9]{1,10}-[a-z0-9]{5}'})"
                    + " / sum(b{namespace='shenyu',pod=~'gw\\\\.v1-[a-z0-9]{1,10}-[a-z0-9]{5}'})",
                    capturedQuery.get());

            assertNotNull(provider.getMetricData("pod_first_with_raw_deploy"));
            assertEquals("m{pod=~'gw\\\\.v1-[a-z0-9]{1,10}-[a-z0-9]{5}',deploy='gw.v1',ns='shenyu'}",
                    capturedQuery.get());

            assertBoundariesAndUrlEncoding(provider, deploy, discovery, server, capturedQuery, capturedMethod);
        } finally {
            server.stop(0);
        }
    }

    private void assertBoundariesAndUrlEncoding(final PrometheusMetricsProvider provider,
                                                final DeploymentProperties deploy,
                                                final DeploymentPodDiscovery discovery,
                                                final HttpServer server,
                                                final AtomicReference<String> capturedQuery,
                                                final AtomicReference<String> capturedMethod) {
        // 46 chars stays on built-in regex without discovery; 47 chars invokes Pod discovery
        deploy.setName("a".repeat(46));
        assertNotNull(provider.getMetricData("cpu_usage"));
        assertTrue(capturedQuery.get().contains("pod=~'" + "a".repeat(46) + "-[a-z0-9]{1,10}-[a-z0-9]{5}'"));

        deploy.setName("b".repeat(47));
        when(discovery.listActivePodsForQuery()).thenReturn(new PodSnapshot(
                LookupStatus.OK, Set.of("b".repeat(47) + "-pod\\a")));
        assertNotNull(provider.getMetricData("cpu_usage"));
        assertTrue(capturedQuery.get().contains("pod=~'" + "b".repeat(47) + "-pod\\\\\\\\a'"));

        // Exact GET/POST boundary at 2048 encoded GET URL chars (including percent-encoding expansion)
        int prefixLength = ("http://127.0.0.1:" + server.getAddress().getPort() + "/api/v1/query?query=").length();
        deploy.setNamespace("x".repeat(2048 - prefixLength));
        assertNotNull(provider.getMetricData("get_bound"));
        assertEquals("GET", capturedMethod.get());
        deploy.setNamespace("x".repeat(2049 - prefixLength));
        assertNotNull(provider.getMetricData("get_bound"));
        assertEquals("POST", capturedMethod.get());
        deploy.setNamespace("{".repeat(700));
        assertNotNull(provider.getMetricData("get_bound"));
        assertEquals("POST", capturedMethod.get());
    }

    @Test
    void shouldFailClosedWhenThirdArgMixesSpecifiersOrResourceNameContainsQuotes() throws IOException {
        AtomicReference<String> capturedQuery = new AtomicReference<>();
        AtomicReference<String> capturedMethod = new AtomicReference<>();
        HttpServer server = startEchoPromServer(capturedQuery, capturedMethod);
        try {
            DeploymentProperties deploy = deployment();
            deploy.setNamespace("shenyu");
            deploy.setName("gw.v1");
            PrometheusProperties prom = new PrometheusProperties();
            prom.setUrl("http://127.0.0.1:" + server.getAddress().getPort());
            prom.setQueries(Map.ofEntries(
                    Map.entry("mixed_unindexed_ratio",
                            "sum(a{namespace='%s',pod=~'%3$s'}) / sum(b{namespace='%s',pod=~'%3$s'})"),
                    Map.entry("mixed_single_unindexed", "m{ns='%s',pod=~'%3$s'}"),
                    Map.entry("mixed_relative", "m{ns='%1$s',extra='%<s',pod=~'%3$s'}"),
                    Map.entry("out_of_range", "m{ns='%1$s',pod=~'%3$s',bad='%4$s'}"),
                    Map.entry("valid_pod", "m{namespace='%1$s',pod=~'%3$s'}")));
            DeploymentPodDiscovery discovery = mock(DeploymentPodDiscovery.class);
            PrometheusMetricsProvider provider = new PrometheusMetricsProvider(
                    prom, deploy, new ScaleProperties(), discovery);

            assertNull(provider.getMetricData("mixed_unindexed_ratio"));
            assertNull(provider.getMetricData("mixed_single_unindexed"));
            assertNull(provider.getMetricData("mixed_relative"));
            assertNull(provider.getMetricData("out_of_range"));

            deploy.setName("bad'name");
            assertNull(provider.getMetricData("valid_pod"));
            deploy.setName("bad\"name");
            assertNull(provider.getMetricData("valid_pod"));
            deploy.setName("bad`name");
            assertNull(provider.getMetricData("valid_pod"));
            deploy.setName("bad\nname");
            assertNull(provider.getMetricData("valid_pod"));
            deploy.setName(" ");
            assertNull(provider.getMetricData("valid_pod"));
            deploy.setName("a".repeat(47));
            when(discovery.listActivePodsForQuery()).thenReturn(new PodSnapshot(
                    LookupStatus.OK, Set.of("pod'bad")));
            assertNull(provider.getMetricData("valid_pod"));
            when(discovery.listActivePodsForQuery()).thenReturn(new PodSnapshot(
                    LookupStatus.OK, Set.of(" ")));
            assertNull(provider.getMetricData("valid_pod"));
            assertNull(capturedQuery.get(), "invalid templates or unsafe resource names must fail closed");
        } finally {
            server.stop(0);
        }
    }

    @Test
    void shouldFetchSourceFreshnessAgeSecondsAndRejectNegativeOrInvalidProbes() throws IOException {
        AtomicReference<String> capturedQuery = new AtomicReference<>();
        AtomicReference<String> responseJson = new AtomicReference<>(
                "{\"status\":\"success\",\"data\":{\"resultType\":\"vector\","
                        + "\"result\":[{\"metric\":{},\"value\":[1700000100,\"12.5\"]}]}}");
        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        server.createContext("/api/v1/query", exchange -> {
            String raw = "POST".equals(exchange.getRequestMethod())
                    ? new String(exchange.getRequestBody().readAllBytes(), StandardCharsets.UTF_8)
                    : exchange.getRequestURI().getRawQuery();
            capturedQuery.set(URLDecoder.decode(raw.substring(raw.indexOf("query=") + 6), StandardCharsets.UTF_8));
            byte[] payload = responseJson.get().getBytes(StandardCharsets.UTF_8);
            exchange.sendResponseHeaders(200, payload.length);
            try (OutputStream out = exchange.getResponseBody()) {
                out.write(payload);
            }
        });
        server.start();
        try {
            DeploymentProperties deploy = deployment();
            deploy.setNamespace("shenyu");
            deploy.setName("gw.v1");
            PrometheusProperties prom = new PrometheusProperties();
            prom.setUrl("http://127.0.0.1:" + server.getAddress().getPort());
            prom.setFreshnessQueries(Map.of(
                    "request_count", "max(time() - timestamp(http_requests_total{namespace='%1$s', pod=~'%3$s'}))"));
            ScaleProperties scale = new ScaleProperties();
            scale.setMaxMetricStalenessMs(60_000L);
            DeploymentPodDiscovery discovery = mock(DeploymentPodDiscovery.class);
            PrometheusMetricsProvider provider = new PrometheusMetricsProvider(prom, deploy, scale, discovery);

            // Unconfigured probe returns null without making an HTTP request
            assertNull(provider.getSourceFreshnessAgeSeconds("unconfigured"));
            assertNull(capturedQuery.get());

            // Short-name probe uses tightened regex matcher and parses age seconds
            MetricData ageSample = provider.getSourceFreshnessAgeSeconds("request_count");
            assertNotNull(ageSample);
            assertEquals(12.5D, ageSample.value());
            assertEquals(Instant.ofEpochSecond(1_700_000_100L), ageSample.sampleTime());
            assertTrue(capturedQuery.get().contains("pod=~'gw\\\\.v1-[a-z0-9]{1,10}-[a-z0-9]{5}'"));

            // Long deployment name reuses Pod discovery
            deploy.setName("a".repeat(47));
            when(discovery.listActivePodsForQuery()).thenReturn(new PodSnapshot(LookupStatus.OK, Set.of("pod-1", "pod-2")));
            assertNotNull(provider.getSourceFreshnessAgeSeconds("request_count"));
            assertTrue(capturedQuery.get().contains("pod=~'pod-1|pod-2'"));

            // Warnings are preserved on returned probe sample
            responseJson.set("{\"status\":\"success\",\"warnings\":[\"partial\"],"
                    + "\"data\":{\"resultType\":\"vector\",\"result\":[{\"metric\":{},\"value\":[1700000100,\"3.0\"]}]}}");
            MetricData warned = provider.getSourceFreshnessAgeSeconds("request_count");
            assertNotNull(warned);
            assertTrue(warned.hasWarnings());

            // Negative, NaN, empty, and multi-series probe responses are rejected
            responseJson.set("{\"status\":\"success\",\"data\":{\"resultType\":\"vector\","
                    + "\"result\":[{\"metric\":{},\"value\":[1700000100,\"-1.5\"]}]}}");
            assertNull(provider.getSourceFreshnessAgeSeconds("request_count"));

            responseJson.set("{\"status\":\"success\",\"data\":{\"resultType\":\"vector\","
                    + "\"result\":[{\"metric\":{},\"value\":[1700000100,\"NaN\"]}]}}");
            assertNull(provider.getSourceFreshnessAgeSeconds("request_count"));

            responseJson.set("{\"status\":\"success\",\"data\":{\"resultType\":\"vector\",\"result\":[]}}");
            assertNull(provider.getSourceFreshnessAgeSeconds("request_count"));

            responseJson.set("{\"status\":\"success\",\"data\":{\"resultType\":\"vector\","
                    + "\"result\":[{\"value\":[1700000100,\"1\"]},{\"value\":[1700000100,\"2\"]}]}}");
            assertNull(provider.getSourceFreshnessAgeSeconds("request_count"));
        } finally {
            server.stop(0);
        }
    }

    @Test
    void shouldRespectConfiguredRequestTimeoutMs() throws IOException {
        CountDownLatch releaseServer = new CountDownLatch(1);
        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        server.createContext("/api/v1/query", exchange -> {
            try {
                releaseServer.await();
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
            } finally {
                exchange.close();
            }
        });
        server.start();
        try {
            DeploymentProperties deploy = deployment();
            deploy.setNamespace("shenyu");
            deploy.setName("gw");
            PrometheusProperties prom = new PrometheusProperties();
            prom.setUrl("http://127.0.0.1:" + server.getAddress().getPort());
            prom.setRequestTimeoutMs(150L);
            prom.setFreshnessQueries(Map.of(
                    "request_count", "max(time() - timestamp(http_requests_total{namespace='%1$s', pod=~'%3$s'}))"));
            ScaleProperties scale = new ScaleProperties();
            scale.setMaxMetricStalenessMs(60_000L);
            PrometheusMetricsProvider provider = new PrometheusMetricsProvider(
                    prom, deploy, scale, mock(DeploymentPodDiscovery.class));

            long startNanos = System.nanoTime();
            assertNull(provider.getSourceFreshnessAgeSeconds("request_count"));
            long elapsedMs = (System.nanoTime() - startNanos) / 1_000_000L;
            assertTrue(elapsedMs < 3_000L, "Expected request to time out promptly, took " + elapsedMs + "ms");
        } finally {
            releaseServer.countDown();
            server.stop(0);
        }
    }

    private HttpServer startEchoPromServer(final AtomicReference<String> capturedQuery,
                                           final AtomicReference<String> capturedMethod) throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        byte[] body = "{\"status\":\"success\",\"data\":{\"result\":[{\"value\":[1700000100,\"2\"]}]}}"
                .getBytes(StandardCharsets.UTF_8);
        server.createContext("/api/v1/query", exchange -> {
            capturedMethod.set(exchange.getRequestMethod());
            String raw = "POST".equals(exchange.getRequestMethod())
                    ? new String(exchange.getRequestBody().readAllBytes(), StandardCharsets.UTF_8)
                    : exchange.getRequestURI().getRawQuery();
            capturedQuery.set(URLDecoder.decode(raw.substring(raw.indexOf("query=") + 6), StandardCharsets.UTF_8));
            exchange.sendResponseHeaders(200, body.length);
            try (OutputStream out = exchange.getResponseBody()) {
                out.write(body);
            }
        });
        server.start();
        return server;
    }

    private URI executeQuery(final String basePath, final String query, final long maxStalenessMs) throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        AtomicReference<URI> capturedUri = new AtomicReference<>();
        byte[] body = "{\"status\":\"success\",\"data\":{\"result\":[{\"value\":[1,\"2.5\"]}]}}"
                .getBytes(StandardCharsets.UTF_8);
        server.createContext("/", exchange -> {
            capturedUri.set(exchange.getRequestURI());
            exchange.sendResponseHeaders(200, body.length);
            try (OutputStream response = exchange.getResponseBody()) {
                response.write(body);
            }
        });
        server.start();
        try {
            PrometheusProperties properties = new PrometheusProperties();
            properties.setUrl("http://127.0.0.1:" + server.getAddress().getPort() + basePath);
            properties.setQueries(Map.of(METRIC, query));
            ScaleProperties scaleProperties = new ScaleProperties();
            scaleProperties.setMaxMetricStalenessMs(maxStalenessMs);
            PrometheusMetricsProvider provider = new PrometheusMetricsProvider(
                    properties, deployment(), scaleProperties, mock(DeploymentPodDiscovery.class));
            assertEquals(new MetricData(METRIC, 2.5D, Instant.ofEpochMilli(1000L), false),
                    provider.getMetricData(METRIC));
            return capturedUri.get();
        } finally {
            server.stop(0);
        }
    }

    private MetricData fetchWithResponse(final String responseJson,
                                         final String query,
                                         final long maxStalenessMs) throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        byte[] body = responseJson.getBytes(StandardCharsets.UTF_8);
        server.createContext("/", exchange -> {
            exchange.sendResponseHeaders(200, body.length);
            try (OutputStream response = exchange.getResponseBody()) {
                response.write(body);
            }
        });
        server.start();
        try {
            PrometheusProperties properties = new PrometheusProperties();
            properties.setUrl("http://127.0.0.1:" + server.getAddress().getPort());
            properties.setQueries(Map.of(METRIC, query));
            ScaleProperties scaleProperties = new ScaleProperties();
            scaleProperties.setMaxMetricStalenessMs(maxStalenessMs);
            PrometheusMetricsProvider provider = new PrometheusMetricsProvider(
                    properties, deployment(), scaleProperties, mock(DeploymentPodDiscovery.class));
            return provider.getMetricData(METRIC);
        } finally {
            server.stop(0);
        }
    }

    private DeploymentProperties deployment() {
        DeploymentProperties deployment = new DeploymentProperties();
        deployment.setNamespace("test-ns");
        deployment.setName("test-pod");
        return deployment;
    }
}
