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

package org.apache.shenyu.sdk.httpclient;

import com.sun.net.httpserver.HttpServer;
import org.apache.http.HttpVersion;
import org.apache.http.entity.StringEntity;
import org.apache.http.impl.nio.client.CloseableHttpAsyncClient;
import org.apache.http.impl.nio.conn.PoolingNHttpClientConnectionManager;
import org.apache.http.message.BasicHttpResponse;
import org.apache.shenyu.sdk.core.ShenyuRequest;
import org.apache.shenyu.sdk.core.ShenyuResponse;
import org.apache.shenyu.sdk.core.client.ShenyuSdkClient;
import org.apache.shenyu.sdk.core.client.ShenyuSdkClientFactory;
import org.apache.http.HttpResponse;
import org.apache.http.client.config.RequestConfig;
import org.apache.http.client.methods.HttpUriRequest;
import org.apache.http.concurrent.FutureCallback;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.Timeout;
import org.mockito.Mockito;

import java.io.IOException;
import java.lang.reflect.Field;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.Collection;
import java.util.HashMap;
import java.util.Map;
import java.util.List;
import java.util.Objects;
import java.util.Properties;
import java.util.concurrent.CancellationException;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.Future;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

public class HttpShenyuSdkClientTest {

    @Test
    public void testHeadResponseWithoutEntity() throws Exception {
        assertTransportResponse(ShenyuRequest.HttpMethod.HEAD, 200, "OK", null);
    }

    @Test
    public void testNoContentResponseWithoutEntity() throws Exception {
        assertTransportResponse(ShenyuRequest.HttpMethod.GET, 204, "No Content", null);
    }

    @Test
    public void testNotModifiedResponseWithoutEntity() throws Exception {
        assertTransportResponse(ShenyuRequest.HttpMethod.GET, 304, "Not Modified", null);
    }

    @Test
    public void testResponseWithEntity() throws Exception {
        assertTransportResponse(ShenyuRequest.HttpMethod.GET, 200, "OK", "ok");
    }

    @Test
    public void testResponseWithEmptyEntity() throws Exception {
        assertTransportResponse(ShenyuRequest.HttpMethod.GET, 200, "OK", "");
    }

    private void assertTransportResponse(final ShenyuRequest.HttpMethod method, final int status, final String reason, final String body) throws Exception {
        BasicHttpResponse httpResponse = new BasicHttpResponse(HttpVersion.HTTP_1_1, status, reason);
        httpResponse.addHeader("X-Fixture", "first");
        httpResponse.addHeader("X-Fixture", "second");
        if (Objects.nonNull(body)) {
            httpResponse.setEntity(new StringEntity(body, StandardCharsets.UTF_8));
        }
        CloseableHttpAsyncClient httpAsyncClient = mock(CloseableHttpAsyncClient.class);
        when(httpAsyncClient.execute(Mockito.any(HttpUriRequest.class), Mockito.<FutureCallback<HttpResponse>>any()))
                .thenReturn(CompletableFuture.completedFuture(httpResponse));
        HttpShenyuSdkClient client = new HttpShenyuSdkClient();
        setHttpAsyncClient(client, httpAsyncClient);
        ShenyuRequest request = ShenyuRequest.create(method, "http://localhost/test", new HashMap<>(), null, null, null);

        ShenyuResponse response = client.doRequest(request);

        Assertions.assertEquals(status, response.getStatus());
        Assertions.assertEquals(reason, response.getReason());
        Assertions.assertEquals(body, response.getBody());
        Assertions.assertEquals(Arrays.asList("first", "second"), response.getHeaders().get("X-Fixture"));
        Assertions.assertSame(request, response.getRequest());
    }

    @Test
    @Timeout(15)
    public void testHeadResponseWithoutEntityOverHttp() throws IOException {
        assertResponseWithoutEntityOverHttp(ShenyuRequest.HttpMethod.HEAD, 200);
    }

    @Test
    @Timeout(15)
    public void testNoContentResponseWithoutEntityOverHttp() throws IOException {
        assertResponseWithoutEntityOverHttp(ShenyuRequest.HttpMethod.GET, 204);
    }

    @Test
    @Timeout(15)
    public void testNotModifiedResponseWithoutEntityOverHttp() throws IOException {
        assertResponseWithoutEntityOverHttp(ShenyuRequest.HttpMethod.GET, 304);
    }

    private void assertResponseWithoutEntityOverHttp(final ShenyuRequest.HttpMethod method, final int status) throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        HttpShenyuSdkClient client = new HttpShenyuSdkClient();
        AtomicReference<String> requestMethod = new AtomicReference<>();
        try {
            server.createContext("/sdk", exchange -> {
                try {
                    requestMethod.set(exchange.getRequestMethod());
                    exchange.getResponseHeaders().set("X-Fixture", "no-entity");
                    exchange.sendResponseHeaders(status, -1);
                } finally {
                    exchange.close();
                }
            });
            server.start();
            Properties props = new Properties();
            props.setProperty("http.serverRequestTimeOut", "5000");
            props.setProperty("http.serverResponseTimeOut", "5000");
            client.initClient(props);
            String url = "http://127.0.0.1:" + server.getAddress().getPort() + "/sdk";
            ShenyuRequest request = ShenyuRequest.create(method, url, new HashMap<>(), null, null, null);

            ShenyuResponse response = client.doRequest(request);

            Assertions.assertEquals(method.name(), requestMethod.get());
            Assertions.assertEquals(status, response.getStatus());
            Assertions.assertNull(response.getBody());
            Assertions.assertSame(request, response.getRequest());
            Assertions.assertTrue(response.getHeaders().entrySet().stream()
                    .anyMatch(header -> "X-Fixture".equalsIgnoreCase(header.getKey()) && header.getValue().contains("no-entity")));
        } finally {
            try {
                client.close();
            } finally {
                server.stop(0);
            }
        }
    }

    @Test
    @Timeout(15)
    public void testShenyuHttpClient() throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        HttpShenyuSdkClient shenyuHttpClient = new HttpShenyuSdkClient();
        AtomicReference<String> requestMethod = new AtomicReference<>();
        AtomicReference<String> requestUri = new AtomicReference<>();
        AtomicReference<List<String>> requestHeaders = new AtomicReference<>();
        String responseBody = "{\"message\":\"本地响应\"}";
        try {
            server.createContext("/sdk", exchange -> {
                try {
                    requestMethod.set(exchange.getRequestMethod());
                    requestUri.set(exchange.getRequestURI().toString());
                    requestHeaders.set(exchange.getRequestHeaders().get("header"));
                    byte[] bytes = responseBody.getBytes(StandardCharsets.UTF_8);
                    exchange.getResponseHeaders().set("Content-Type", "application/json; charset=UTF-8");
                    exchange.getResponseHeaders().set("X-Fixture", "local");
                    exchange.sendResponseHeaders(201, bytes.length);
                    exchange.getResponseBody().write(bytes);
                } finally {
                    exchange.close();
                }
            });
            server.start();
            Properties props = new Properties();
            props.setProperty("http.serverRequestTimeOut", "5000");
            props.setProperty("http.serverResponseTimeOut", "5000");
            shenyuHttpClient.initClient(props);
            Map<String, Collection<String>> headerMap = new HashMap<>();
            headerMap.put("header", Arrays.asList("test1", "test2"));
            String url = "http://127.0.0.1:" + server.getAddress().getPort() + "/sdk?source=local";
            ShenyuRequest shenyuRequest = ShenyuRequest.create(ShenyuRequest.HttpMethod.GET, url,
                    headerMap, null, null, null);

            ShenyuResponse response = shenyuHttpClient.doRequest(shenyuRequest);

            Assertions.assertEquals("GET", requestMethod.get());
            Assertions.assertEquals("/sdk?source=local", requestUri.get());
            Assertions.assertEquals(Arrays.asList("test1", "test2"), requestHeaders.get());
            Assertions.assertEquals(201, response.getStatus());
            Assertions.assertEquals(responseBody, response.getBody());
            Assertions.assertSame(shenyuRequest, response.getRequest());
            Assertions.assertTrue(response.getHeaders().entrySet().stream()
                    .anyMatch(header -> "X-Fixture".equalsIgnoreCase(header.getKey()) && header.getValue().contains("local")));
        } finally {
            try {
                shenyuHttpClient.close();
            } finally {
                server.stop(0);
            }
        }
    }

    @Test
    public void testClose() throws Exception {
        HttpShenyuSdkClient shenyuHttpClient = new HttpShenyuSdkClient();
        CloseableHttpAsyncClient httpAsyncClient = mock(CloseableHttpAsyncClient.class);
        PoolingNHttpClientConnectionManager connectionManager = mock(PoolingNHttpClientConnectionManager.class);
        setField(shenyuHttpClient, "httpAsyncClient", httpAsyncClient);
        setField(shenyuHttpClient, "connectionManager", connectionManager);

        shenyuHttpClient.close();

        verify(httpAsyncClient).close();
        verify(connectionManager).shutdown();
    }

    @Test
    public void testConnectionRequestTimeoutHonorsConfiguredProperty() throws Exception {
        HttpShenyuSdkClient client = new HttpShenyuSdkClient();
        Properties props = new Properties();
        props.setProperty("http.connectionRequestTimeOut", "50");
        try {
            client.initClient(props);
            RequestConfig requestConfig = (RequestConfig) getField(client, "requestConfig");
            Assertions.assertEquals(50, requestConfig.getConnectionRequestTimeout());
        } finally {
            client.close();
        }
    }

    @Test
    public void testConnectionRequestTimeoutDefaultsWhenUnset() throws Exception {
        HttpShenyuSdkClient client = new HttpShenyuSdkClient();
        try {
            client.initClient(new Properties());
            RequestConfig requestConfig = (RequestConfig) getField(client, "requestConfig");
            Assertions.assertEquals(2000, requestConfig.getConnectionRequestTimeout());
        } finally {
            client.close();
        }
    }

    @Test
    public void testFactoryCreatesIndependentClients() {
        ShenyuSdkClient firstClient = ShenyuSdkClientFactory.newInstance("httpclient");
        ShenyuSdkClient secondClient = ShenyuSdkClientFactory.newInstance("httpclient");

        assertNotSame(firstClient, secondClient);
    }

    private Object getField(final HttpShenyuSdkClient client, final String name) throws Exception {
        Field field = HttpShenyuSdkClient.class.getDeclaredField(name);
        field.setAccessible(true);
        return field.get(client);
    }

    private void setField(final HttpShenyuSdkClient client, final String name, final Object value) throws Exception {
        Field field = HttpShenyuSdkClient.class.getDeclaredField(name);
        field.setAccessible(true);
        field.set(client, value);
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testTransportFailureThrowsIOException() throws Exception {
        HttpShenyuSdkClient shenyuHttpClient = new HttpShenyuSdkClient();
        CloseableHttpAsyncClient httpAsyncClient = mock(CloseableHttpAsyncClient.class);
        Future<HttpResponse> future = mock(Future.class);
        when(httpAsyncClient.execute(Mockito.any(HttpUriRequest.class), Mockito.<FutureCallback<HttpResponse>>any())).thenReturn(future);
        when(future.get()).thenThrow(new ExecutionException(new IOException("connection reset")));
        setHttpAsyncClient(shenyuHttpClient, httpAsyncClient);

        Assertions.assertThrows(IOException.class, () -> shenyuHttpClient.doRequest(createRequest()));
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testInterruptedFailureRestoresInterruptStatus() throws Exception {
        HttpShenyuSdkClient shenyuHttpClient = new HttpShenyuSdkClient();
        CloseableHttpAsyncClient httpAsyncClient = mock(CloseableHttpAsyncClient.class);
        Future<HttpResponse> future = mock(Future.class);
        when(httpAsyncClient.execute(Mockito.any(HttpUriRequest.class), Mockito.<FutureCallback<HttpResponse>>any())).thenReturn(future);
        when(future.get()).thenThrow(new InterruptedException("interrupted"));
        setHttpAsyncClient(shenyuHttpClient, httpAsyncClient);

        try {
            Assertions.assertThrows(IOException.class, () -> shenyuHttpClient.doRequest(createRequest()));
            Assertions.assertTrue(Thread.currentThread().isInterrupted());
            verify(future).cancel(true);
        } finally {
            Thread.interrupted();
        }
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testCancelledRequestThrowsIOException() throws Exception {
        HttpShenyuSdkClient shenyuHttpClient = new HttpShenyuSdkClient();
        CloseableHttpAsyncClient httpAsyncClient = mock(CloseableHttpAsyncClient.class);
        Future<HttpResponse> future = mock(Future.class);
        when(httpAsyncClient.execute(Mockito.any(HttpUriRequest.class), Mockito.<FutureCallback<HttpResponse>>any())).thenReturn(future);
        when(future.get()).thenThrow(new CancellationException("cancelled"));
        setHttpAsyncClient(shenyuHttpClient, httpAsyncClient);

        Assertions.assertThrows(IOException.class, () -> shenyuHttpClient.doRequest(createRequest()));
    }

    private ShenyuRequest createRequest() {
        return ShenyuRequest.create(ShenyuRequest.HttpMethod.GET, "http://localhost/test",
                new HashMap<>(), null, null, null);
    }

    private void setHttpAsyncClient(final HttpShenyuSdkClient client, final CloseableHttpAsyncClient httpAsyncClient) throws Exception {
        Field field = HttpShenyuSdkClient.class.getDeclaredField("httpAsyncClient");
        field.setAccessible(true);
        field.set(client, httpAsyncClient);
    }

}
