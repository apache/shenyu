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
import org.apache.shenyu.admin.scale.config.SourceFreshnessMode;
import org.junit.jupiter.api.Test;

import java.io.IOException;
import java.io.OutputStream;
import java.net.InetSocketAddress;
import java.net.URI;
import java.net.URLDecoder;
import java.nio.charset.StandardCharsets;
import java.time.Instant;
import java.util.Map;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests the Prometheus query request at the HTTP boundary.
 */
class PrometheusMetricsProviderTest {

    private static final String METRIC = "query_metric";

    @Test
    void shouldSendSimpleQuery() throws IOException {
        URI uri = executeQuery("", "up");
        assertEquals("/api/v1/query", uri.getRawPath());
        assertEquals("query=up", uri.getRawQuery());
    }

    @Test
    void shouldPreservePlusOperatorInQuery() throws IOException {
        URI uri = executeQuery("", "sum(up)+sum(up)");
        assertEquals("query=sum(up)+sum(up)",
                URLDecoder.decode(uri.getRawQuery(), StandardCharsets.UTF_8));
    }

    @Test
    void shouldKeepAmpersandInsideQueryParameter() throws IOException {
        URI uri = executeQuery("", "up{namespace=\"%s\",pod=\"%s\",job=\"a&b\"}");
        assertEquals(1, uri.getRawQuery().split("&").length);
        assertEquals("query=up{namespace=\"test-ns\",pod=\"test-pod\",job=\"a&b\"}",
                URLDecoder.decode(uri.getRawQuery(), StandardCharsets.UTF_8));
    }

    @Test
    void shouldKeepPrometheusBasePath() throws IOException {
        URI uri = executeQuery("/prometheus/", "up");
        assertEquals("/prometheus/api/v1/query", uri.getRawPath());
    }

    @Test
    void shouldPreserveSampleTimestampAndFormatPlaceholders() throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        AtomicReference<byte[]> responseRef = new AtomicReference<>();
        server.createContext("/", exchange -> {
            byte[] payload = responseRef.get();
            exchange.sendResponseHeaders(200, payload.length);
            try (OutputStream response = exchange.getResponseBody()) {
                response.write(payload);
            }
        });
        server.start();
        try {
            PrometheusProperties prom = new PrometheusProperties();
            prom.setUrl("http://127.0.0.1:" + server.getAddress().getPort());
            DeploymentProperties deploy = new DeploymentProperties();
            deploy.setNamespace("shenyu");
            deploy.setName("shenyu-bootstrap");
            ScaleProperties scale = new ScaleProperties();
            scale.setMaxMetricStalenessMs(60_000L);
            PrometheusMetricsProvider provider = new PrometheusMetricsProvider(prom, deploy, scale);

            // Lagging sample preserves sampleTime so ScaleObserver can block SCALE_DOWN without blocking SCALE_UP
            responseRef.set("{\"status\":\"success\",\"data\":{\"result\":[{\"value\":[1700000000,\"95\"]}]}}"
                    .getBytes(StandardCharsets.UTF_8));
            MetricData skewed = provider.getMetricDataByQuery("cpu_usage", ScaleProperties.DEFAULT_ACTIVE_STREAMS_QUERY);
            assertNotNull(skewed);
            assertEquals(95.0D, skewed.value());
            assertEquals(Instant.ofEpochSecond(1_700_000_000L), skewed.sampleTime());

            // Fresh sample with 1-placeholder query
            responseRef.set("{\"status\":\"success\",\"data\":{\"result\":[{\"value\":[1700000090,\"3\"]}]}}"
                    .getBytes(StandardCharsets.UTF_8));
            MetricData fresh = provider.getMetricDataByQuery("active_streams",
                    "sum(shenyu_gateway_streams_active{namespace='%s'})");
            assertNotNull(fresh);
            assertEquals(3.0D, fresh.value());
            assertEquals(Instant.ofEpochSecond(1_700_000_090L), fresh.sampleTime());
        } finally {
            server.stop(0);
        }
    }

    @Test
    void shouldReturnNullOnErrorEmptyNonFiniteAndInvalidInputs() throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        AtomicReference<Integer> statusRef = new AtomicReference<>(200);
        AtomicReference<byte[]> responseRef = new AtomicReference<>("{}".getBytes(StandardCharsets.UTF_8));
        server.createContext("/", exchange -> {
            byte[] payload = responseRef.get();
            exchange.sendResponseHeaders(statusRef.get(), payload.length);
            try (OutputStream response = exchange.getResponseBody()) {
                response.write(payload);
            }
        });
        server.start();
        try {
            PrometheusProperties prom = new PrometheusProperties();
            prom.setUrl("http://127.0.0.1:" + server.getAddress().getPort());
            DeploymentProperties deploy = new DeploymentProperties();
            deploy.setNamespace("shenyu");
            deploy.setName("shenyu-bootstrap");
            ScaleProperties scale = new ScaleProperties();
            scale.setMaxMetricStalenessMs(60_000L);
            PrometheusMetricsProvider provider = new PrometheusMetricsProvider(prom, deploy, scale);

            // Missing query template, blank query, invalid format string, invalid URL
            assertNull(provider.getMetricData("missing_metric"));
            assertNull(provider.getMetricDataByQuery(METRIC, " "));
            assertNull(provider.getMetricDataByQuery(METRIC, "metric{%d}"));
            PrometheusProperties badUrl = new PrometheusProperties();
            badUrl.setUrl("not a url");
            assertNull(new PrometheusMetricsProvider(badUrl, deploy, scale)
                    .getMetricDataByQuery(METRIC, "up"));

            // Non-200 HTTP response
            statusRef.set(500);
            assertNull(provider.getMetricDataByQuery(METRIC, "up"));
            statusRef.set(200);

            // Error status, multi-series vector, empty/short/missing-timestamp/non-finite inputs
            for (String body : new String[]{
                    "{\"status\":\"error\"}",
                    "{\"status\":\"success\",\"data\":{\"resultType\":\"vector\",\"result\":[{\"value\":[1700000090,\"0\"]},{\"value\":[1700000090,\"8\"]}]}}",
                    "{\"status\":\"success\",\"data\":{\"resultType\":\"vector\",\"result\":[{\"value\":[1700000090,\"8\"]},{\"value\":[1700000090,\"0\"]}]}}",
                    "{\"status\":\"success\",\"data\":{\"result\":[]}}",
                    "{\"status\":\"success\",\"data\":{\"result\":[{\"value\":[1700000090]}]}}",
                    "{\"status\":\"success\",\"data\":{\"result\":[{\"value\":[null,\"1\"]}]}}",
                    "{\"status\":\"success\",\"data\":{\"result\":[{\"value\":[1700000090,\"NaN\"]}]}}",
                    "{\"status\":\"success\",\"data\":{\"result\":[{\"value\":[1700000090,\"bad\"]}]}}",
                    "{\"status\":\"success\",\"data\":{\"resultType\":\"scalar\",\"result\":[1700000090,\"Inf\"]}}"}) {
                responseRef.set(body.getBytes(StandardCharsets.UTF_8));
                assertNull(provider.getMetricDataByQuery(METRIC, "up"), "Expected null for payload: " + body);
            }

            // Response with Prometheus warnings retains parsed sample flagged with hasWarnings=true
            responseRef.set(("{\"status\":\"success\",\"warnings\":[\"partial result\"],"
                    + "\"data\":{\"resultType\":\"vector\",\"result\":[{\"value\":[1700000090,\"92\"]}]}}")
                    .getBytes(StandardCharsets.UTF_8));
            MetricData warned = provider.getMetricDataByQuery(METRIC, "up");
            assertNotNull(warned);
            assertEquals(92.0D, warned.value());
            assertEquals(Instant.ofEpochMilli(1_700_000_090_000L), warned.sampleTime());
            assertTrue(warned.hasWarnings());

            // Valid scalar result is accepted with its parsed sample timestamp
            responseRef.set("{\"status\":\"success\",\"data\":{\"resultType\":\"scalar\",\"result\":[1700000095.5,\"4\"]}}"
                    .getBytes(StandardCharsets.UTF_8));
            MetricData scalar = provider.getMetricDataByQuery(METRIC, "scalar(sum(up))");
            assertNotNull(scalar);
            assertEquals(4.0D, scalar.value());
            assertEquals(Instant.ofEpochMilli(1_700_000_095_500L), scalar.sampleTime());
        } finally {
            server.stop(0);
        }
    }

    @Test
    void shouldEnforceSourceFreshnessOnActiveStreamQueries() {
        String defaultFormatted = "sum(shenyu_gateway_streams_active{namespace='shenyu', pod=~'gw.*'})";
        assertEquals(defaultFormatted
                        + " and (max(time() - timestamp(shenyu_gateway_streams_active{namespace='shenyu', pod=~'gw.*'})) <= 60)"
                        + " and (max(timestamp(shenyu_gateway_streams_active{namespace='shenyu', pod=~'gw.*'}) - time()) <= 60)",
                PrometheusMetricsProvider.enforceSourceFreshness("active_streams", defaultFormatted, 60_000L));

        // Brackets inside quoted regex matchers (e.g. [a-z0-9]+) must NOT disable source-freshness injection
        String regexTightened = "sum(shenyu_gateway_streams_active{namespace='shenyu', pod=~'gw-[a-z0-9]+-[a-z0-9]+'})";
        assertEquals(regexTightened
                        + " and (max(time() - timestamp(shenyu_gateway_streams_active{namespace='shenyu', pod=~'gw-[a-z0-9]+-[a-z0-9]+'})) <= 30)"
                        + " and (max(timestamp(shenyu_gateway_streams_active{namespace='shenyu', pod=~'gw-[a-z0-9]+-[a-z0-9]+'}) - time()) <= 60)",
                PrometheusMetricsProvider.enforceSourceFreshness("active_streams", regexTightened, 30_000L));

        // Bare selector uses global on() guard so any stale pod vetoes the entire query instead of being filtered out
        String bare = "shenyu_gateway_streams_active{namespace='shenyu'}";
        assertEquals(bare
                        + " and on() (max(time() - timestamp(shenyu_gateway_streams_active{namespace='shenyu'})) <= 1.5)"
                        + " and on() (max(timestamp(shenyu_gateway_streams_active{namespace='shenyu'}) - time()) <= 60)",
                PrometheusMetricsProvider.enforceSourceFreshness("active_streams", bare, 1500L));

        // Queries that already bound source freshness or when staleness check is disabled (<= 0) are untouched
        String alreadyBounded = "sum(last_over_time(shenyu_gateway_streams_active{namespace='shenyu'}[30s]))";
        assertEquals(alreadyBounded,
                PrometheusMetricsProvider.enforceSourceFreshness("active_streams", alreadyBounded, 60_000L));
        assertEquals(defaultFormatted,
                PrometheusMetricsProvider.enforceSourceFreshness("active_streams", defaultFormatted, 0L));

        // Built-in compound inflight_requests query enforces freshness on BOTH LHS inflight and scoped RHS draining
        String inflightCompound = "sum(shenyu_gateway_requests_inflight{namespace='shenyu', pod=~'gw.*'} "
                + "and on(namespace, pod) (shenyu_gateway_draining == 0))";
        String rhsScoped = "(timestamp(shenyu_gateway_draining) and on(namespace, pod) "
                + "shenyu_gateway_requests_inflight{namespace='shenyu', pod=~'gw.*'})";
        assertEquals(inflightCompound
                        + " and (max(time() - timestamp(shenyu_gateway_requests_inflight{namespace='shenyu', pod=~'gw.*'})) <= 60)"
                        + " and (max(timestamp(shenyu_gateway_requests_inflight{namespace='shenyu', pod=~'gw.*'}) - time()) <= 60)"
                        + " and (max(time() - " + rhsScoped + ") <= 60)"
                        + " and (max(" + rhsScoped + " - time()) <= 60)",
                PrometheusMetricsProvider.enforceSourceFreshness("inflight_requests", inflightCompound, 60_000L));

        // Built-in rate()-wrapped rules (request_count, cpu_usage) enforce freshness on the counter selector
        String rateQuery = "sum(rate(http_requests_total{namespace='shenyu', pod=~'gw.*'}[1m]))";
        assertEquals(rateQuery
                        + " and (max(time() - timestamp(http_requests_total{namespace='shenyu', pod=~'gw.*'})) <= 60)"
                        + " and (max(timestamp(http_requests_total{namespace='shenyu', pod=~'gw.*'}) - time()) <= 60)",
                PrometheusMetricsProvider.enforceSourceFreshness("request_count", rateQuery, 60_000L));

        // Fail-closed (null) when source freshness cannot be proven (excess range, composite, unless, or chained binary ops)
        assertNull(PrometheusMetricsProvider.enforceSourceFreshness(
                "active_streams", "sum(last_over_time(shenyu_gateway_streams_active{namespace='shenyu'}[5m]))", 60_000L));
        assertNull(PrometheusMetricsProvider.enforceSourceFreshness(
                "custom_metric", "sum(a{x='1'} and b) + sum(c)", 60_000L));
        assertNull(PrometheusMetricsProvider.enforceSourceFreshness(
                "custom_metric", "sum(a{namespace='shenyu'} unless b{namespace='shenyu'})", 60_000L));
        assertNull(PrometheusMetricsProvider.enforceSourceFreshness(
                "custom_metric", "sum(a and b or c)", 60_000L));
    }

    @Test
    void shouldValidateExplicitTimestampGuardsStrictly() {
        String validExplicitGuard = "sum(shenyu_gateway_streams_active{namespace='shenyu'}) "
                + "and on() (max(time() - timestamp(shenyu_gateway_streams_active{namespace='shenyu'})) <= 60)";
        assertEquals(validExplicitGuard, PrometheusMetricsProvider.enforceSourceFreshness(
                "active_streams", validExplicitGuard, 60_000L));
        assertNull(PrometheusMetricsProvider.enforceSourceFreshness(
                "active_streams",
                "sum(shenyu_gateway_streams_active{namespace='shenyu'}) "
                        + "and on() (max(time() - timestamp(shenyu_gateway_streams_active{namespace='shenyu'})) <= 300)",
                60_000L));
        assertNull(PrometheusMetricsProvider.enforceSourceFreshness(
                "active_streams",
                "sum(shenyu_gateway_streams_active{namespace='shenyu'}) "
                        + "or (max(time() - timestamp(shenyu_gateway_streams_active{namespace='shenyu'})) <= 60)",
                60_000L));
        assertNull(PrometheusMetricsProvider.enforceSourceFreshness(
                "active_streams",
                "sum(shenyu_gateway_streams_active{namespace='shenyu'}) "
                        + "and (max(time() - timestamp(shenyu_gateway_streams_active{namespace='shenyu'})) <= 60) or vector(0)",
                60_000L));
        assertNull(PrometheusMetricsProvider.enforceSourceFreshness(
                "active_streams", "sum(x) + 0 * max(timestamp(x))", 60_000L));
        assertNull(PrometheusMetricsProvider.enforceSourceFreshness(
                "active_streams",
                "sum(shenyu_gateway_streams_active{namespace='shenyu'}) "
                        + "and on() (max(time() - timestamp(sum(shenyu_gateway_streams_active{namespace='shenyu'}))) <= 60)",
                60_000L));
        assertNull(PrometheusMetricsProvider.enforceSourceFreshness(
                "active_streams",
                "sum(shenyu_gateway_streams_active{namespace='shenyu'}) "
                        + "and on() (max(time() - timestamp(shenyu_gateway_streams_active{namespace='shenyu'} + 0)) <= 60)",
                60_000L));
        String labelOnlyGuard = "sum(shenyu_gateway_streams_active{namespace='shenyu'}) "
                + "and on() (max(time() - timestamp({__name__=\"shenyu_gateway_streams_active\",namespace=\"shenyu\"})) <= 60)";
        assertEquals(labelOnlyGuard, PrometheusMetricsProvider.enforceSourceFreshness(
                "active_streams", labelOnlyGuard, 60_000L));
        assertNull(PrometheusMetricsProvider.enforceSourceFreshness(
                "active_streams",
                "sum(shenyu_gateway_streams_active{namespace='shenyu'}) and on() (max(time() - timestamp({})) <= 60)",
                60_000L));
        assertNull(PrometheusMetricsProvider.enforceSourceFreshness(
                "active_streams",
                "sum(shenyu_gateway_streams_active{namespace='shenyu'}) "
                        + "and on() (max(time() - timestamp({__name__=\"shenyu_gateway_streams_active\"} + 0)) <= 60)",
                60_000L));
    }

    @Test
    void shouldFetchFreshMetricDataByLogicalName() throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        AtomicReference<String> capturedPromql = new AtomicReference<>();
        byte[] body = "{\"status\":\"success\",\"data\":{\"result\":[{\"value\":[1700000100,\"0\"]}]}}"
                .getBytes(StandardCharsets.UTF_8);
        server.createContext("/api/v1/query", exchange -> {
            String rawQuery = exchange.getRequestURI().getRawQuery();
            capturedPromql.set(URLDecoder.decode(rawQuery.substring(rawQuery.indexOf("query=") + 6), StandardCharsets.UTF_8));
            exchange.sendResponseHeaders(200, body.length);
            try (OutputStream response = exchange.getResponseBody()) {
                response.write(body);
            }
        });
        server.start();
        try {
            PrometheusProperties prom = new PrometheusProperties();
            prom.setUrl("http://127.0.0.1:" + server.getAddress().getPort());
            prom.setQueries(Map.of(
                    "pool_pending", "sum(shenyu_httpclient_pool_pending_acquires{namespace='%s', pod=~'%s.*'})",
                    "unbounded_last", "sum(last_over_time(metric_a[5m]))",
                    "custom_sum", "sum(a) + sum(b)"));
            DeploymentProperties deploy = new DeploymentProperties();
            deploy.setNamespace("shenyu");
            deploy.setName("shenyu-bootstrap");
            ScaleProperties scale = new ScaleProperties();
            scale.setMaxMetricStalenessMs(60_000L);
            scale.setSourceFreshnessMode(SourceFreshnessMode.STRICT);
            PrometheusMetricsProvider provider = new PrometheusMetricsProvider(prom, deploy, scale);

            assertNull(provider.getFreshMetricData("missing_metric"));
            assertNull(provider.getFreshMetricData("unbounded_last"));
            assertNull(provider.getFreshMetricData("custom_sum"));
            assertNull(capturedPromql.get());
            MetricData fresh = provider.getFreshMetricData("pool_pending");
            assertNotNull(fresh);
            assertEquals(0.0D, fresh.value());
            assertTrue(capturedPromql.get().contains("max(time() - timestamp(shenyu_httpclient_pool_pending_acquires{namespace='shenyu', pod=~'shenyu-bootstrap.*'})) <= 60"));
        } finally {
            server.stop(0);
        }
    }

    @Test
    void shouldRespectBestEffortAndOffModesAndPositionalFormatTemplates() throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        AtomicReference<String> capturedPromql = new AtomicReference<>();
        byte[] body = "{\"status\":\"success\",\"data\":{\"result\":[{\"value\":[1700000100,\"0\"]}]}}"
                .getBytes(StandardCharsets.UTF_8);
        server.createContext("/api/v1/query", exchange -> {
            String rawQuery = exchange.getRequestURI().getRawQuery();
            capturedPromql.set(URLDecoder.decode(rawQuery.substring(rawQuery.indexOf("query=") + 6), StandardCharsets.UTF_8));
            exchange.sendResponseHeaders(200, body.length);
            try (OutputStream response = exchange.getResponseBody()) {
                response.write(body);
            }
        });
        server.start();
        try {
            PrometheusProperties prom = new PrometheusProperties();
            prom.setUrl("http://127.0.0.1:" + server.getAddress().getPort());
            String boundedRatio = "(sum(rate(http_server_errors_total{namespace='%1$s', pod=~'%2$s.*'}[1m])) "
                    + "/ sum(rate(http_server_requests_total{namespace='%1$s', pod=~'%2$s.*'}[1m]))) "
                    + "and on() (max(time() - timestamp(http_server_requests_total{namespace='%1$s', pod=~'%2$s.*'})) <= 60)";
            String excessiveRatio = boundedRatio.replace("<= 60", "<= 300");
            prom.setQueries(Map.of(
                    "pool_pending", "sum(shenyu_httpclient_pool_pending_acquires{namespace='%s', pod=~'%s.*'})",
                    "custom_sum", "sum(a) + sum(b)",
                    "error_ratio", boundedRatio,
                    "stale_ratio", excessiveRatio));
            DeploymentProperties deploy = new DeploymentProperties();
            deploy.setNamespace("shenyu");
            deploy.setName("shenyu-bootstrap");

            // BEST_EFFORT (default): unproven custom_sum falls back to original query
            ScaleProperties scale = new ScaleProperties();
            scale.setMaxMetricStalenessMs(60_000L);
            PrometheusMetricsProvider bestEffortProvider = new PrometheusMetricsProvider(prom, deploy, scale);
            MetricData fallback = bestEffortProvider.getFreshMetricData("custom_sum");
            assertNotNull(fallback);
            assertEquals("sum(a) + sum(b)", capturedPromql.get());

            // Positional placeholders (%1$s / %2$s) format cleanly and pass STRICT mode when <= 60s, fail when <= 300s
            scale.setSourceFreshnessMode(SourceFreshnessMode.STRICT);
            assertNotNull(bestEffortProvider.getFreshMetricData("error_ratio"));
            assertTrue(capturedPromql.get().contains("namespace='shenyu', pod=~'shenyu-bootstrap.*'"));
            assertNull(bestEffortProvider.getFreshMetricData("stale_ratio"));

            // OFF: supported query is executed verbatim without timestamp(...) rewriting
            scale.setSourceFreshnessMode(SourceFreshnessMode.OFF);
            assertNotNull(bestEffortProvider.getFreshMetricData("pool_pending"));
            assertFalse(capturedPromql.get().contains("timestamp("));
        } finally {
            server.stop(0);
        }
    }

    private URI executeQuery(final String basePath, final String query) throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        AtomicReference<URI> capturedUri = new AtomicReference<>();
        byte[] body = "{\"status\":\"success\",\"data\":{\"result\":[{\"value\":[1,\"2.5\"]}]}}".getBytes(StandardCharsets.UTF_8);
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
            DeploymentProperties deployment = new DeploymentProperties();
            deployment.setNamespace("test-ns");
            deployment.setName("test-pod");
            PrometheusMetricsProvider provider = new PrometheusMetricsProvider(properties, deployment, new ScaleProperties());
            assertEquals(new MetricData(METRIC, 2.5D), provider.getMetricData(METRIC));
            return capturedUri.get();
        } finally {
            server.stop(0);
        }
    }
}
