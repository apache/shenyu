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
import org.junit.jupiter.api.Test;

import java.io.IOException;
import java.io.OutputStream;
import java.net.InetSocketAddress;
import java.net.URI;
import java.net.URLDecoder;
import java.nio.charset.StandardCharsets;
import java.time.Clock;
import java.time.Instant;
import java.time.ZoneOffset;
import java.util.Map;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;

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
    void shouldRejectStaleSampleAndAcceptFreshSampleWithPlaceholders() throws IOException {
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
            Clock fixedClock = Clock.fixed(Instant.ofEpochSecond(1_700_000_100L), ZoneOffset.UTC);
            PrometheusMetricsProvider provider = new PrometheusMetricsProvider(prom, deploy, scale, fixedClock);

            // Stale sample (100s old > 60s)
            responseRef.set("{\"status\":\"success\",\"data\":{\"result\":[{\"value\":[1700000000,\"0\"]}]}}"
                    .getBytes(StandardCharsets.UTF_8));
            assertNull(provider.getMetricDataByQuery("active_streams", ScaleProperties.DEFAULT_ACTIVE_STREAMS_QUERY));

            // Fresh sample (10s old <= 60s) with 1-placeholder query
            responseRef.set("{\"status\":\"success\",\"data\":{\"result\":[{\"value\":[1700000090,\"3\"]}]}}"
                    .getBytes(StandardCharsets.UTF_8));
            MetricData fresh = provider.getMetricDataByQuery("active_streams",
                    "sum(shenyu_gateway_streams_active{namespace='%s'})");
            assertNotNull(fresh);
            assertEquals(3.0D, fresh.value());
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
            Clock fixedClock = Clock.fixed(Instant.ofEpochSecond(1_700_000_100L), ZoneOffset.UTC);
            PrometheusMetricsProvider provider = new PrometheusMetricsProvider(prom, deploy, scale, fixedClock);

            // Missing query template, blank query, invalid format string, invalid URL
            assertNull(provider.getMetricData("missing_metric"));
            assertNull(provider.getMetricDataByQuery(METRIC, " "));
            assertNull(provider.getMetricDataByQuery(METRIC, "metric{%d}"));
            PrometheusProperties badUrl = new PrometheusProperties();
            badUrl.setUrl("not a url");
            assertNull(new PrometheusMetricsProvider(badUrl, deploy, scale, fixedClock)
                    .getMetricDataByQuery(METRIC, "up"));

            // Non-200 HTTP response
            statusRef.set(500);
            assertNull(provider.getMetricDataByQuery(METRIC, "up"));
            statusRef.set(200);

            // Error status, warnings, multi-series vector, empty/short/non-finite/future/millis timestamps
            for (String body : new String[]{
                    "{\"status\":\"error\"}",
                    "{\"status\":\"success\",\"warnings\":[\"partial result\"],\"data\":{\"resultType\":\"vector\",\"result\":[{\"value\":[1700000090,\"0\"]}]}}",
                    "{\"status\":\"success\",\"data\":{\"resultType\":\"vector\",\"result\":[{\"value\":[1700000090,\"0\"]},{\"value\":[1700000090,\"8\"]}]}}",
                    "{\"status\":\"success\",\"data\":{\"resultType\":\"vector\",\"result\":[{\"value\":[1700000090,\"8\"]},{\"value\":[1700000090,\"0\"]}]}}",
                    "{\"status\":\"success\",\"data\":{\"result\":[]}}",
                    "{\"status\":\"success\",\"data\":{\"result\":[{\"value\":[1700000090]}]}}",
                    "{\"status\":\"success\",\"data\":{\"result\":[{\"value\":[null,\"1\"]}]}}",
                    "{\"status\":\"success\",\"data\":{\"result\":[{\"value\":[1700000090,\"NaN\"]}]}}",
                    "{\"status\":\"success\",\"data\":{\"result\":[{\"value\":[1700000090,\"bad\"]}]}}",
                    "{\"status\":\"success\",\"data\":{\"resultType\":\"vector\",\"result\":[{\"value\":[1700000220,\"0\"]}]}}",
                    "{\"status\":\"success\",\"data\":{\"resultType\":\"vector\",\"result\":[{\"value\":[1700000090000,\"0\"]}]}}",
                    "{\"status\":\"success\",\"data\":{\"resultType\":\"scalar\",\"result\":[1700000000,\"2\"]}}",
                    "{\"status\":\"success\",\"data\":{\"resultType\":\"scalar\",\"result\":[1700000090,\"Inf\"]}}"}) {
                responseRef.set(body.getBytes(StandardCharsets.UTF_8));
                assertNull(provider.getMetricDataByQuery(METRIC, "up"), "Expected null for payload: " + body);
            }

            // Valid scalar result and modest future clock skew (+10s <= 60s allowance) are accepted
            responseRef.set("{\"status\":\"success\",\"data\":{\"resultType\":\"scalar\",\"result\":[1700000095.5,\"4\"]}}"
                    .getBytes(StandardCharsets.UTF_8));
            MetricData scalar = provider.getMetricDataByQuery(METRIC, "scalar(sum(up))");
            assertNotNull(scalar);
            assertEquals(4.0D, scalar.value());

            responseRef.set("{\"status\":\"success\",\"data\":{\"resultType\":\"vector\",\"result\":[{\"value\":[1700000110,\"1.5\"]}]}}"
                    .getBytes(StandardCharsets.UTF_8));
            MetricData modestSkew = provider.getMetricDataByQuery(METRIC, "up");
            assertNotNull(modestSkew);
            assertEquals(1.5D, modestSkew.value());

            // Future-skew rejection stays active even when maxMetricStalenessMs is disabled (0)
            scale.setMaxMetricStalenessMs(0L);
            responseRef.set("{\"status\":\"success\",\"data\":{\"resultType\":\"vector\",\"result\":[{\"value\":[1700000090000,\"0\"]}]}}"
                    .getBytes(StandardCharsets.UTF_8));
            assertNull(provider.getMetricDataByQuery(METRIC, "up"));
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
            PrometheusMetricsProvider provider = new PrometheusMetricsProvider(properties, deployment);
            assertEquals(new MetricData(METRIC, 2.5D), provider.getMetricData(METRIC));
            return capturedUri.get();
        } finally {
            server.stop(0);
        }
    }
}
