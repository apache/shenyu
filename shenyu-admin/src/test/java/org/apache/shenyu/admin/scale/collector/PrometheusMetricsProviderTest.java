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
import java.time.Instant;
import java.util.Map;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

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
        PrometheusMetricsProvider invalidUrlProvider = new PrometheusMetricsProvider(
                properties, deployment(), scaleProperties);
        assertNull(invalidUrlProvider.getMetricData(METRIC));

        properties.setUrl("http://127.0.0.1:9090");
        properties.setQueries(Map.of(METRIC, "up{%d}"));
        PrometheusMetricsProvider badFormatProvider = new PrometheusMetricsProvider(
                properties, deployment(), scaleProperties);
        assertNull(badFormatProvider.getMetricData(METRIC));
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
                    properties, deployment(), scaleProperties);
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
                    properties, deployment(), scaleProperties);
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
