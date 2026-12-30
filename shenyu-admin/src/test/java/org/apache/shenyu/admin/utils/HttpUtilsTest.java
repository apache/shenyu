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

package org.apache.shenyu.admin.utils;

import com.sun.net.httpserver.HttpServer;
import java.io.ByteArrayInputStream;
import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.lang.reflect.Field;
import java.net.InetSocketAddress;
import java.net.URISyntaxException;
import java.nio.charset.Charset;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import okhttp3.Cookie;
import okhttp3.CookieJar;
import okhttp3.FormBody;
import okhttp3.HttpUrl;
import okhttp3.MediaType;
import okhttp3.OkHttpClient;
import okhttp3.Request;
import okhttp3.Response;
import okhttp3.ResponseBody;
import okio.Buffer;
import okio.BufferedSource;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

/**
 * Test case for {@link HttpUtils}.
 */
public class HttpUtilsTest {

    private static final String TEST_URL = "http://127.0.0.1/";

    private static final String LOCALHOST_BASE_URL = "http://127.0.0.1:";

    private static final String REDIRECT_PATH = "/swagger.json";

    private static final String TARGET_PATH = "/internal";

    private static final String TARGET_BODY = "target";

    private static final int HTTP_STATUS_OK = 200;

    private static final int HTTP_STATUS_REDIRECT = 302;

    private final Map<String, Object> formMap = new HashMap<>();

    {
        formMap.put("param-1", "123");
        formMap.put("param-2", 456);
    }

    @Test
    public void buildRequestBuilderForGETTest() {
        Request.Builder builder = HttpUtils.buildRequestBuilder(TEST_URL, formMap, HttpUtils.HTTPMethod.GET);
        Assertions.assertNotNull(builder);
        Assertions.assertEquals(builder.build().method(), HttpUtils.HTTPMethod.GET.value());
        Assertions.assertEquals(TEST_URL, builder.build().url().newBuilder().query(null).build().toString());
        Assertions.assertEquals("123", builder.build().url().queryParameter("param-1"));
        Assertions.assertEquals("456", builder.build().url().queryParameter("param-2"));
    }

    @Test
    public void buildRequestBuilderForPOSTTest() {
        Request.Builder builder = HttpUtils.buildRequestBuilder(TEST_URL, formMap, HttpUtils.HTTPMethod.POST);
        Assertions.assertNotNull(builder);
        Assertions.assertNotNull(builder.build().body());
        Assertions.assertEquals(builder.build().method(), HttpUtils.HTTPMethod.POST.value());
        Assertions.assertEquals(builder.build().url().toString(), TEST_URL);
    }

    @Test
    public void buildRequestBuilderForDELETETest() {
        Request.Builder builder = HttpUtils.buildRequestBuilder(TEST_URL, formMap, HttpUtils.HTTPMethod.DELETE);
        Assertions.assertNotNull(builder);
        Assertions.assertNotNull(builder.build().body());
        Assertions.assertEquals(builder.build().method(), HttpUtils.HTTPMethod.DELETE.value());
        Assertions.assertEquals(builder.build().url().toString(), TEST_URL);
    }

    @Test
    public void buildRequestBuilderForPUTTest() {
        Request.Builder builder = HttpUtils.buildRequestBuilder(TEST_URL, formMap, HttpUtils.HTTPMethod.PUT);
        Assertions.assertNotNull(builder);
        Assertions.assertNotNull(builder.build().body());
        Assertions.assertEquals(builder.build().method(), HttpUtils.HTTPMethod.PUT.value());
        Assertions.assertEquals(builder.build().url().toString(), TEST_URL);
    }

    @Test
    public void buildRequestBuilderForHEADTest() {
        Request.Builder builder = HttpUtils.buildRequestBuilder(TEST_URL, formMap, HttpUtils.HTTPMethod.HEAD);
        String url = builder.build().url().toString();
        Assertions.assertNotNull(builder);
        Assertions.assertEquals(builder.build().method(), HttpUtils.HTTPMethod.HEAD.value());
        Assertions.assertTrue(url.contains("param-1=123"));
        Assertions.assertTrue(url.contains("param-2=456"));
    }

    @Test
    public void buildHttpUrlTest() {
        HttpUrl httpUrl = HttpUtils.buildHttpUrl(TEST_URL, formMap);
        Assertions.assertNotNull(httpUrl);
    }

    @Test
    public void buildFormBodyTest() {
        FormBody formBody = HttpUtils.buildFormBody(formMap);
        Assertions.assertNotNull(formBody);
    }

    @Test
    public void fileUtilsToBytesByFileExistsTest() throws URISyntaxException {
        File file = new File(HttpUtilsTest.class.getClassLoader().getResource("application.yml").toURI());
        Assertions.assertDoesNotThrow(() -> HttpUtils.FileUtils.toBytes(file));
    }

    @Test
    public void fileUtilsToBytesByFileNotExistsTest() {
        File file = new File("");
        Assertions.assertThrows(IOException.class, () -> HttpUtils.FileUtils.toBytes(file));
    }

    @Test
    public void requestForResponseShouldNotFollowRedirectsWhenExplicitlyDisabled() throws IOException {
        HttpServer targetServer = HttpServer.create(new InetSocketAddress(0), 0);
        targetServer.createContext(TARGET_PATH, exchange -> {
            byte[] body = TARGET_BODY.getBytes(StandardCharsets.UTF_8);
            exchange.sendResponseHeaders(HTTP_STATUS_OK, body.length);
            exchange.getResponseBody().write(body);
            exchange.close();
        });
        targetServer.start();

        HttpServer redirectServer = HttpServer.create(new InetSocketAddress(0), 0);
        String redirectLocation = LOCALHOST_BASE_URL + targetServer.getAddress().getPort() + TARGET_PATH;
        redirectServer.createContext(REDIRECT_PATH, exchange -> {
            exchange.getResponseHeaders().add("Location", redirectLocation);
            exchange.sendResponseHeaders(HTTP_STATUS_REDIRECT, -1);
            exchange.close();
        });
        redirectServer.start();

        HttpUtils httpUtils = new HttpUtils();
        String redirectUrl = LOCALHOST_BASE_URL + redirectServer.getAddress().getPort() + REDIRECT_PATH;
        try (Response response = httpUtils.requestForResponse(redirectUrl, new HashMap<>(), new HashMap<>(), HttpUtils.HTTPMethod.GET, false)) {
            Assertions.assertEquals(HTTP_STATUS_REDIRECT, response.code());
            Assertions.assertEquals(redirectLocation, response.header("Location"));
        } finally {
            redirectServer.stop(0);
            targetServer.stop(0);
        }
    }

    @Test
    public void requestForResponseShouldFollowRedirectsByDefault() throws IOException {
        HttpServer targetServer = HttpServer.create(new InetSocketAddress(0), 0);
        targetServer.createContext(TARGET_PATH, exchange -> {
            byte[] body = TARGET_BODY.getBytes(StandardCharsets.UTF_8);
            exchange.sendResponseHeaders(HTTP_STATUS_OK, body.length);
            exchange.getResponseBody().write(body);
            exchange.close();
        });
        targetServer.start();

        HttpServer redirectServer = HttpServer.create(new InetSocketAddress(0), 0);
        String redirectLocation = LOCALHOST_BASE_URL + targetServer.getAddress().getPort() + TARGET_PATH;
        redirectServer.createContext(REDIRECT_PATH, exchange -> {
            exchange.getResponseHeaders().add("Location", redirectLocation);
            exchange.sendResponseHeaders(HTTP_STATUS_REDIRECT, -1);
            exchange.close();
        });
        redirectServer.start();

        HttpUtils httpUtils = new HttpUtils();
        String redirectUrl = LOCALHOST_BASE_URL + redirectServer.getAddress().getPort() + REDIRECT_PATH;
        try (Response response = httpUtils.requestForResponse(redirectUrl, new HashMap<>(), new HashMap<>(), HttpUtils.HTTPMethod.GET)) {
            Assertions.assertEquals(HTTP_STATUS_OK, response.code());
        } finally {
            redirectServer.stop(0);
            targetServer.stop(0);
        }
    }

    @Test
    public void constructorWithHttpToolConfigTest() {
        HttpUtils.HttpToolConfig config = new HttpUtils.HttpToolConfig();
        config.setConnectTimeoutSeconds(5);
        config.setReadTimeoutSeconds(5);
        config.setWriteTimeoutSeconds(5);
        HttpUtils httpUtils = new HttpUtils(config);
        Assertions.assertNotNull(httpUtils);
    }

    @Test
    public void httpToolConfigGettersAndSettersTest() {
        HttpUtils.HttpToolConfig config = new HttpUtils.HttpToolConfig();
        config.setConnectTimeoutSeconds(10);
        config.setReadTimeoutSeconds(15);
        config.setWriteTimeoutSeconds(20);
        Assertions.assertEquals(10, config.getConnectTimeoutSeconds());
        Assertions.assertEquals(15, config.getReadTimeoutSeconds());
        Assertions.assertEquals(20, config.getWriteTimeoutSeconds());
    }

    @Test
    public void httpMethodFromValueTest() {
        Assertions.assertEquals(HttpUtils.HTTPMethod.GET, HttpUtils.HTTPMethod.fromValue("GET"));
        Assertions.assertEquals(HttpUtils.HTTPMethod.POST, HttpUtils.HTTPMethod.fromValue("post"));
        Assertions.assertEquals(HttpUtils.HTTPMethod.PUT, HttpUtils.HTTPMethod.fromValue("Put"));
    }

    @Test
    public void httpMethodValueTest() {
        Assertions.assertEquals("GET", HttpUtils.HTTPMethod.GET.value());
        Assertions.assertEquals("POST", HttpUtils.HTTPMethod.POST.value());
        Assertions.assertEquals("PUT", HttpUtils.HTTPMethod.PUT.value());
        Assertions.assertEquals("DELETE", HttpUtils.HTTPMethod.DELETE.value());
        Assertions.assertEquals("HEAD", HttpUtils.HTTPMethod.HEAD.value());
    }

    @Test
    public void uploadFileConstructorWithFileTest() throws IOException {
        File tempFile = File.createTempFile("test", ".txt");
        tempFile.deleteOnExit();
        HttpUtils.UploadFile uploadFile = new HttpUtils.UploadFile("test", tempFile);
        Assertions.assertNotNull(uploadFile);
        Assertions.assertEquals("test", uploadFile.getName());
        Assertions.assertEquals(tempFile.getName(), uploadFile.getFileName());
        Assertions.assertNotNull(uploadFile.getFileData());
    }

    @Test
    public void uploadFileConstructorWithInputStreamTest() throws IOException {
        String testData = "test data";
        ByteArrayInputStream inputStream = new ByteArrayInputStream(testData.getBytes());
        HttpUtils.UploadFile uploadFile = new HttpUtils.UploadFile("test", "test.txt", inputStream);
        Assertions.assertNotNull(uploadFile);
        Assertions.assertEquals("test", uploadFile.getName());
        Assertions.assertEquals("test.txt", uploadFile.getFileName());
        Assertions.assertArrayEquals(testData.getBytes(), uploadFile.getFileData());
    }

    @Test
    public void uploadFileConstructorWithByteArrayTest() {
        byte[] data = "test data".getBytes();
        HttpUtils.UploadFile uploadFile = new HttpUtils.UploadFile("test", "test.txt", data);
        Assertions.assertNotNull(uploadFile);
        Assertions.assertEquals("test", uploadFile.getName());
        Assertions.assertEquals("test.txt", uploadFile.getFileName());
        Assertions.assertArrayEquals(data, uploadFile.getFileData());
        Assertions.assertNotNull(uploadFile.getMd5());
    }

    @Test
    public void uploadFileGettersAndSettersTest() {
        HttpUtils.UploadFile uploadFile = new HttpUtils.UploadFile("test", "test.txt", "data".getBytes());
        uploadFile.setName("newName");
        uploadFile.setFileName("newFile.txt");
        uploadFile.setFileData("newData".getBytes());
        uploadFile.setMd5("newMd5");
        Assertions.assertEquals("newName", uploadFile.getName());
        Assertions.assertEquals("newFile.txt", uploadFile.getFileName());
        Assertions.assertArrayEquals("newData".getBytes(), uploadFile.getFileData());
        Assertions.assertEquals("newMd5", uploadFile.getMd5());
    }

    @Test
    public void fileUtilsToBytesByInputStreamTest() throws IOException {
        String testData = "test data";
        ByteArrayInputStream inputStream = new ByteArrayInputStream(testData.getBytes());
        byte[] result = HttpUtils.FileUtils.toBytes(inputStream);
        Assertions.assertArrayEquals(testData.getBytes(), result);
    }

    @Test
    public void getRequestTest() throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress(0), 0);
        server.createContext("/test", exchange -> {
            String response = "Hello World";
            exchange.sendResponseHeaders(200, response.length());
            exchange.getResponseBody().write(response.getBytes());
            exchange.close();
        });
        server.start();

        HttpUtils httpUtils = new HttpUtils();
        String url = LOCALHOST_BASE_URL + server.getAddress().getPort() + "/test";
        try {
            String result = httpUtils.get(url, new HashMap<>());
            Assertions.assertEquals("Hello World", result);
        } finally {
            server.stop(0);
        }
    }

    @Test
    public void requestMethodTest() throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress(0), 0);
        server.createContext("/test", exchange -> {
            String response = "POST response";
            exchange.sendResponseHeaders(200, response.length());
            exchange.getResponseBody().write(response.getBytes());
            exchange.close();
        });
        server.start();

        HttpUtils httpUtils = new HttpUtils();
        String url = LOCALHOST_BASE_URL + server.getAddress().getPort() + "/test";
        try {
            String result = httpUtils.request(url, new HashMap<>(), new HashMap<>(), HttpUtils.HTTPMethod.POST);
            Assertions.assertEquals("POST response", result);
        } finally {
            server.stop(0);
        }
    }

    @Test
    public void requestJsonMethodTest() throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress(0), 0);
        server.createContext("/test", exchange -> {
            String response = "{\"status\":\"ok\"}";
            exchange.sendResponseHeaders(200, response.length());
            exchange.getResponseBody().write(response.getBytes());
            exchange.close();
        });
        server.start();

        HttpUtils httpUtils = new HttpUtils();
        String url = LOCALHOST_BASE_URL + server.getAddress().getPort() + "/test";
        Map<String, String> headers = new HashMap<>();
        headers.put("Content-Type", "application/json");
        try {
            Response response = httpUtils.requestJson(url, "{\"test\":\"data\"}", headers, HttpUtils.HTTPMethod.POST);
            Assertions.assertEquals(200, response.code());
        } finally {
            server.stop(0);
        }
    }

    @Test
    public void requestFileStringMethodTest() throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress(0), 0);
        server.createContext("/test", exchange -> {
            String response = "File uploaded";
            exchange.sendResponseHeaders(200, response.length());
            exchange.getResponseBody().write(response.getBytes());
            exchange.close();
        });
        server.start();

        HttpUtils httpUtils = new HttpUtils();
        String url = LOCALHOST_BASE_URL + server.getAddress().getPort() + "/test";
        List<HttpUtils.UploadFile> files = new ArrayList<>();
        files.add(new HttpUtils.UploadFile("file", "test.txt", "content".getBytes()));
        try {
            String result = httpUtils.requestFileString(url, new HashMap<>(), new HashMap<>(), files);
            Assertions.assertEquals("File uploaded", result);
        } finally {
            server.stop(0);
        }
    }

    @Test
    public void requestFileMethodTest() throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress(0), 0);
        server.createContext("/test", exchange -> {
            String response = "File uploaded";
            exchange.sendResponseHeaders(200, response.length());
            exchange.getResponseBody().write(response.getBytes());
            exchange.close();
        });
        server.start();

        HttpUtils httpUtils = new HttpUtils();
        String url = LOCALHOST_BASE_URL + server.getAddress().getPort() + "/test";
        List<HttpUtils.UploadFile> files = new ArrayList<>();
        files.add(new HttpUtils.UploadFile("file", "test.txt", "content".getBytes()));
        try {
            Response response = httpUtils.requestFile(url, new HashMap<>(), new HashMap<>(), files);
            Assertions.assertEquals(200, response.code());
        } finally {
            server.stop(0);
        }
    }

    @Test
    public void requestCallMethodTest() throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress(0), 0);
        server.createContext("/test", exchange -> {
            String response = "Call response";
            exchange.sendResponseHeaders(200, response.length());
            exchange.getResponseBody().write(response.getBytes());
            exchange.close();
        });
        server.start();

        HttpUtils httpUtils = new HttpUtils();
        String url = LOCALHOST_BASE_URL + server.getAddress().getPort() + "/test";
        List<HttpUtils.UploadFile> files = new ArrayList<>();
        files.add(new HttpUtils.UploadFile("file", "test.txt", "content".getBytes()));
        try {
            Response response = httpUtils.requestCall(url, new HashMap<>(), new HashMap<>(), HttpUtils.HTTPMethod.POST, files);
            Assertions.assertEquals(200, response.code());
        } finally {
            server.stop(0);
        }
    }

    @Test
    public void readLimitedResponseBodyShouldReadWithinLimit() throws IOException {
        String body = "hello";
        ResponseBody responseBody = responseBody(body.getBytes(StandardCharsets.UTF_8),
                body.getBytes(StandardCharsets.UTF_8).length,
                MediaType.parse("application/json; charset=utf-8"));

        String result = HttpUtils.readLimitedResponseBody(responseBody, 1024);

        Assertions.assertEquals(body, result);
    }

    @Test
    public void readLimitedResponseBodyShouldAllowBodyExactlyEqualToLimit() throws IOException {
        String body = "0123456789";

        String result = HttpUtils.readLimitedResponseBody(
                responseBody(body.getBytes(StandardCharsets.UTF_8), -1L,
                        MediaType.parse("text/plain")), 10L);

        Assertions.assertEquals(body, result);
    }

    @Test
    public void readLimitedResponseBodyShouldRejectContentLengthGreaterThanLimit() {
        ResponseBody responseBody = responseBody("small".getBytes(StandardCharsets.UTF_8), 11L,
                MediaType.parse("application/json"));

        Assertions.assertThrows(IllegalArgumentException.class,
                () -> HttpUtils.readLimitedResponseBody(responseBody, 10L));
    }

    @Test
    public void readLimitedResponseBodyShouldRejectActualBodyExceedingLimit() {
        ResponseBody responseBody = responseBody("01234567890".getBytes(StandardCharsets.UTF_8), -1L,
                MediaType.parse("application/json"));

        Assertions.assertThrows(IllegalArgumentException.class,
                () -> HttpUtils.readLimitedResponseBody(responseBody, 10L));
    }

    @Test
    public void readLimitedResponseBodyShouldThrowOnNullBody() {
        Assertions.assertThrows(IllegalArgumentException.class,
                () -> HttpUtils.readLimitedResponseBody(null, 1024));
    }

    @Test
    public void readLimitedResponseBodyShouldThrowOnNegativeMaxSize() {
        ResponseBody responseBody = responseBody("test".getBytes(StandardCharsets.UTF_8), 4L,
                MediaType.parse("text/plain"));

        Assertions.assertThrows(IllegalArgumentException.class,
                () -> HttpUtils.readLimitedResponseBody(responseBody, -1));
    }

    @Test
    public void readLimitedResponseBodyShouldUseResponseCharset() throws IOException {
        Charset charset = StandardCharsets.ISO_8859_1;
        byte[] bytes = new byte[] {'c', 'a', 'f', (byte) 0xE9};
        String expected = new String(bytes, charset);
        ResponseBody responseBody = responseBody(bytes, -1L,
                MediaType.parse("text/plain; charset=iso-8859-1"));

        String result = HttpUtils.readLimitedResponseBody(responseBody, 100);

        Assertions.assertEquals(expected, result);
    }

    @Test
    public void readLimitedResponseBodyShouldDefaultToUtf8WhenCharsetMissing() throws IOException {
        String body = "hello";
        ResponseBody responseBody = responseBody(body.getBytes(StandardCharsets.UTF_8),
                body.getBytes(StandardCharsets.UTF_8).length,
                MediaType.parse("application/json"));

        String result = HttpUtils.readLimitedResponseBody(responseBody, 1024);

        Assertions.assertEquals(body, result);
    }

    private static ResponseBody responseBody(final byte[] bytes, final long contentLength,
                                             final MediaType mediaType) {
        return new ResponseBody() {
            @Override
            public MediaType contentType() {
                return mediaType;
            }

            @Override
            public long contentLength() {
                return contentLength;
            }

            @Override
            public BufferedSource source() {
                return new Buffer().write(bytes);
            }
        };
    }

    @Test
    public void cookieStoreShouldKeepEveryEntryUnderConcurrentSaves() throws Exception {
        // Exercises concurrent distinct-host saves; same-host concurrent saves remain last-writer-wins by design.
        HttpUtils httpUtils = new HttpUtils();
        CookieJar cookieJar = getCookieJar(httpUtils);
        int threadCount = 8;
        int savesPerThread = 1000;
        ExecutorService executor = Executors.newFixedThreadPool(threadCount);
        CountDownLatch start = new CountDownLatch(1);
        List<Future<?>> futures = new ArrayList<>();
        for (int thread = 0; thread < threadCount; thread++) {
            final int threadIndex = thread;
            futures.add(executor.submit(() -> {
                try {
                    start.await();
                } catch (InterruptedException e) {
                    Thread.currentThread().interrupt();
                    return null;
                }
                for (int i = 0; i < savesPerThread; i++) {
                    String host = hostName(threadIndex, i);
                    HttpUrl url = HttpUrl.parse("http://" + host + "/");
                    Cookie cookie = Cookie.parse(url, "id=" + host + "; Path=/");
                    cookieJar.saveFromResponse(url, List.of(cookie));
                }
                return null;
            }));
        }
        start.countDown();
        try {
            for (Future<?> future : futures) {
                future.get(30, TimeUnit.SECONDS);
            }
        } finally {
            executor.shutdownNow();
        }
        for (int thread = 0; thread < threadCount; thread++) {
            for (int i = 0; i < savesPerThread; i++) {
                String host = hostName(thread, i);
                HttpUrl url = HttpUrl.parse("http://" + host + "/");
                List<Cookie> cookies = cookieJar.loadForRequest(url);
                Assertions.assertEquals(1, cookies.size(), "missing cookie for " + host);
                Assertions.assertEquals(host, cookies.get(0).value());
            }
        }
    }

    @Test
    public void setCookieStoreShouldRetainProvidedCookies() throws Exception {
        HttpUtils httpUtils = new HttpUtils();
        HttpUrl url = HttpUrl.parse("http://example.com/");
        Cookie cookie = Cookie.parse(url, "token=abc; Path=/");
        Map<String, List<Cookie>> initialStore = new HashMap<>();
        initialStore.put(url.host(), List.of(cookie));
        httpUtils.setCookieStore(initialStore);

        List<Cookie> loaded = getCookieJar(httpUtils).loadForRequest(url);
        Assertions.assertEquals(1, loaded.size());
        Assertions.assertEquals("abc", loaded.get(0).value());
    }

    @Test
    public void setCookieStoreShouldHandleNullMapAndIgnoreNullEntries() throws Exception {
        HttpUtils httpUtils = new HttpUtils();
        CookieJar cookieJar = getCookieJar(httpUtils);
        HttpUrl clearedUrl = HttpUrl.parse("http://cleared.example.com/");
        cookieJar.saveFromResponse(clearedUrl, List.of(Cookie.parse(clearedUrl, "token=old; Path=/")));
        Assertions.assertEquals(1, cookieJar.loadForRequest(clearedUrl).size());

        httpUtils.setCookieStore(null);
        Assertions.assertTrue(cookieJar.loadForRequest(clearedUrl).isEmpty());

        HttpUrl validUrl = HttpUrl.parse("http://valid.example.com/");
        Cookie cookie = Cookie.parse(validUrl, "token=valid; Path=/");
        Map<String, List<Cookie>> storeWithNullEntries = new HashMap<>();
        storeWithNullEntries.put(null, List.of(cookie));
        storeWithNullEntries.put("null-val.example.com", null);
        storeWithNullEntries.put(validUrl.host(), List.of(cookie));
        httpUtils.setCookieStore(storeWithNullEntries);

        List<Cookie> loaded = cookieJar.loadForRequest(validUrl);
        Assertions.assertEquals(1, loaded.size());
        Assertions.assertEquals("valid", loaded.get(0).value());
        HttpUrl nullValueUrl = HttpUrl.parse("http://null-val.example.com/");
        Assertions.assertTrue(cookieJar.loadForRequest(nullValueUrl).isEmpty());
    }

    @Test
    public void saveFromResponseShouldHandleNullCookieList() throws Exception {
        HttpUtils httpUtils = new HttpUtils();
        CookieJar cookieJar = getCookieJar(httpUtils);
        HttpUrl url = HttpUrl.parse("http://null-list.example.com/");
        Cookie cookie = Cookie.parse(url, "token=removed; Path=/");
        cookieJar.saveFromResponse(url, List.of(cookie));
        Assertions.assertEquals(1, cookieJar.loadForRequest(url).size());

        cookieJar.saveFromResponse(url, null);

        Assertions.assertTrue(cookieJar.loadForRequest(url).isEmpty());
    }

    private static CookieJar getCookieJar(final HttpUtils httpUtils) throws ReflectiveOperationException {
        Field httpClientField = HttpUtils.class.getDeclaredField("httpClient");
        httpClientField.setAccessible(true);
        return ((OkHttpClient) httpClientField.get(httpUtils)).cookieJar();
    }

    private static String hostName(final int threadIndex, final int saveIndex) {
        return "host-" + threadIndex + "-" + saveIndex + ".example.com";
    }

    @Test
    public void downloadFileMethodTest() throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress(0), 0);
        server.createContext("/test", exchange -> {
            String response = "File content";
            exchange.sendResponseHeaders(200, response.length());
            exchange.getResponseBody().write(response.getBytes());
            exchange.close();
        });
        server.start();

        HttpUtils httpUtils = new HttpUtils();
        String url = LOCALHOST_BASE_URL + server.getAddress().getPort() + "/test";
        try (InputStream inputStream = httpUtils.downloadFile(url, new HashMap<>(), new HashMap<>())) {
            Assertions.assertNotNull(inputStream);
            Assertions.assertEquals("File content",
                    new String(inputStream.readAllBytes(), StandardCharsets.UTF_8));
        } finally {
            server.stop(0);
        }
    }

    @Test
    public void downloadFileShouldReturnNullForUnsuccessfulResponse() throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress(0), 0);
        server.createContext("/missing", exchange -> {
            exchange.sendResponseHeaders(404, -1);
            exchange.close();
        });
        server.start();

        HttpUtils httpUtils = new HttpUtils();
        String url = LOCALHOST_BASE_URL + server.getAddress().getPort() + "/missing";
        try {
            Assertions.assertNull(httpUtils.downloadFile(url, new HashMap<>(), new HashMap<>()));
        } finally {
            server.stop(0);
        }
    }
}
