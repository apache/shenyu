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

package org.apache.shenyu.sdk.spring.status;

import com.sun.net.httpserver.HttpContext;
import com.sun.net.httpserver.HttpHandler;
import com.sun.net.httpserver.HttpServer;
import org.apache.shenyu.registry.api.config.RegisterConfig;
import org.apache.shenyu.sdk.core.ShenyuResponse;
import org.apache.shenyu.sdk.core.client.ShenyuSdkClient;
import org.apache.shenyu.sdk.httpclient.HttpShenyuSdkClient;
import org.apache.shenyu.sdk.okhttp.OkHttpShenyuSdkClient;
import org.apache.shenyu.sdk.spring.EnableShenyuClients;
import org.apache.shenyu.sdk.spring.FallbackFactory;
import org.apache.shenyu.sdk.spring.NoFallbackAvailableException;
import org.apache.shenyu.sdk.spring.ShenyuClient;
import org.apache.shenyu.sdk.spring.annotation.RequestBodyParameterProcessor;
import org.apache.shenyu.sdk.spring.annotation.RequestHeaderParameterProcessor;
import org.apache.shenyu.sdk.spring.support.SpringMvcContract;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;
import org.springframework.context.annotation.AnnotationConfigApplicationContext;
import org.springframework.context.annotation.Configuration;
import org.springframework.core.env.MapPropertySource;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestHeader;
import org.springframework.web.client.HttpClientErrorException;

import java.io.IOException;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Properties;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Consumer;
import java.util.function.Supplier;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;

class ShenyuClientHttpStatusTest {

    private static final String PLAIN_TEXT = "text/plain; charset=UTF-8";

    private static final String TEXT = "hello world";

    private static final int UNLISTED_SUCCESS = 299;

    private static final int ORIGIN_TIMEOUT = 524;

    private static final int FALLBACK_RESULT = -1;

    @ParameterizedTest
    @EnumSource(Transport.class)
    void preservesWhitespaceOnlyRequestBody(final Transport transport) throws Exception {
        withProxy(transport, context -> {
            final StatusClient client = context.getBean(StatusClient.class);
            assertEquals(3, client.measureBody("abc"));
            assertEquals(3, client.measureBody(" \t\n"));
        });
    }

    @ParameterizedTest
    @EnumSource(Transport.class)
    void decodesUnlistedSuccessfulStatus(final Transport transport) throws Exception {
        withProxy(transport, context -> assertEquals(42, context.getBean(StatusClient.class).readValue()));
    }

    @ParameterizedTest
    @EnumSource(Transport.class)
    void forwardsAnUnnamedRequestHeaderMap(final Transport transport) throws Exception {
        withProxy(transport, context -> {
            final StatusClient client = context.getBean(StatusClient.class);
            assertEquals("sample|", client.readNamedHeader("sample"));
            assertEquals("sample|first", client.readHeaderMap(Map.of("X-Mode", "sample", "X-Label", "first")));
        });
    }

    @ParameterizedTest
    @EnumSource(Transport.class)
    void invokesDefaultMethodsLocally(final Transport transport) throws Exception {
        withProxy(transport, context -> {
            final StatusClient client = context.getBean(StatusClient.class);
            assertEquals("hello SDK", client.greeting("SDK"));
            assertEquals(0, context.getBean(AtomicInteger.class).get());
        });
    }

    @ParameterizedTest
    @EnumSource(Transport.class)
    void defaultMethodCanCallAnEndpointOnce(final Transport transport) throws Exception {
        withProxy(transport, context -> {
            final StatusClient client = context.getBean(StatusClient.class);
            assertEquals(43, client.incrementedValue());
            assertEquals(1, context.getBean(AtomicInteger.class).get());
        });
    }

    @ParameterizedTest
    @EnumSource(Transport.class)
    void invokesDefaultMethodsOnPackagePrivateInterfaces(final Transport transport) throws Exception {
        withProxy(transport, context -> {
            final PackagePrivateClient client = context.getBean(PackagePrivateClient.class);
            assertEquals("local", client.localGreeting());
            assertEquals(43, client.inheritedIncrement());
            assertEquals(0, context.getBean(AtomicInteger.class).get());
        });
    }

    @ParameterizedTest
    @EnumSource(Transport.class)
    void preservesExceptionsThrownByDefaultMethods(final Transport transport) throws Exception {
        withProxy(transport, context -> {
            final PackagePrivateClient client = context.getBean(PackagePrivateClient.class);
            final IllegalStateException failure = assertThrows(IllegalStateException.class, client::explode);
            assertEquals("boom", failure.getMessage());
            // the handle lookup succeeds, so a checked exception declared and
            // thrown by the method body must reach the caller unchanged instead
            // of being misreported as a failed default-method invocation
            final IllegalAccessException checked = assertThrows(IllegalAccessException.class,
                    client::illegalAccessExplode);
            assertEquals("body failure keeps its identity", checked.getMessage());
        });
    }

    @ParameterizedTest
    @EnumSource(Transport.class)
    void preservesDtoTypesInGenericJsonResponses(final Transport transport) throws Exception {
        withProxy(transport, context -> {
            final StatusClient client = context.getBean(StatusClient.class);
            assertEquals(new Item("sample"), client.readItem());
            assertEquals(new Item("sample"), client.readItems().get(0));
            assertEquals(new Item("sample"), client.readItemGroups().get("group").get(0));
        });
    }

    @ParameterizedTest
    @EnumSource(Transport.class)
    void preservesStatusInFallbackFactoryCause(final Transport transport) throws Exception {
        withProxy(transport, context -> {
            assertEquals(FALLBACK_RESULT, context.getBean(FallbackStatusClient.class).readTimeout());
            assertOriginTimeout(context.getBean(StatusFallbackFactory.class).cause);
        });
    }

    @ParameterizedTest
    @EnumSource(Transport.class)
    void propagatesExceptionsThrownByTheFallback(final Transport transport) throws Exception {
        withProxy(transport, context -> {
            final ThrowingClient client = context.getBean(ThrowingClient.class);
            final ThrowingFallback fallback = context.getBean(ThrowingFallback.class);
            assertAll(
                    () -> assertSame(fallback.unavailable, assertThrows(IllegalStateException.class, client::unchecked)),
                    () -> assertSame(fallback.offline, assertThrows(IOException.class, client::checked)));
        });
    }

    @ParameterizedTest
    @EnumSource(Transport.class)
    void preservesCauseWithoutFallback(final Transport transport) throws Exception {
        withProxy(transport, context -> {
            final StatusClient client = context.getBean(StatusClient.class);
            final NoFallbackAvailableException failure = assertThrows(NoFallbackAvailableException.class, client::readTimeout);
            assertOriginTimeout(failure.getCause());
        });
    }

    @ParameterizedTest
    @EnumSource(Transport.class)
    void returnsRawResponseForUnlistedError(final Transport transport) throws Exception {
        withProxy(transport, context -> assertEquals(ORIGIN_TIMEOUT, context.getBean(StatusClient.class).rawTimeout().getStatus()));
    }

    @ParameterizedTest
    @EnumSource(Transport.class)
    void preservesPlainTextWithoutChangingJsonDecoding(final Transport transport) throws Exception {
        withProxy(transport, context -> {
            final StatusClient client = context.getBean(StatusClient.class);
            assertEquals(TEXT, client.rawText().getBody());
            assertEquals(TEXT, client.readJsonString());
            assertEquals(TEXT, client.readText());
            assertEquals(" \t", client.readWhitespace());
        });
    }

    @ParameterizedTest
    @EnumSource(Transport.class)
    void resolvesRelativeMethodPathWithoutAClientPath(final Transport transport) throws Exception {
        withProxy(transport, context -> {
            final StatusClient client = context.getBean(StatusClient.class);
            assertEquals(42, client.readValue());
            assertEquals(42, client.readRelativeValue());
        });
    }

    @ParameterizedTest
    @EnumSource(Transport.class)
    void resolvesRelativeMethodPathUnderTheBaseUrlPrefix(final Transport transport) throws Exception {
        withProxy(transport, "/api", context -> {
            final StatusClient client = context.getBean(StatusClient.class);
            assertEquals(42, client.readRelativeValue());
        });
    }

    private static void assertOriginTimeout(final Throwable cause) {
        final HttpClientErrorException failure = assertInstanceOf(HttpClientErrorException.class, cause);
        assertEquals(ORIGIN_TIMEOUT, failure.getStatusCode().value());
    }

    private static void withProxy(final Transport transport, final Consumer<AnnotationConfigApplicationContext> test) throws Exception {
        withProxy(transport, "", test);
    }

    private static void withProxy(final Transport transport, final String basePath, final Consumer<AnnotationConfigApplicationContext> test) throws Exception {
        final HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        try (ShenyuSdkClient client = transport.create(); AnnotationConfigApplicationContext context = new AnnotationConfigApplicationContext()) {
            final AtomicInteger valueRequests = new AtomicInteger();
            final HttpContext valueContext = serve(server, basePath + "/value", UNLISTED_SUCCESS);
            final HttpHandler countingHandler = valueContext.getHandler();
            server.removeContext(valueContext.getPath());
            server.createContext(valueContext.getPath(), exchange -> {
                valueRequests.incrementAndGet();
                countingHandler.handle(exchange);
            });
            serveBody(server, "/item", 200, "application/json", "{\"name\":\"sample\"}");
            serveBody(server, "/items", 200, "application/json", "[{\"name\":\"sample\"}]");
            serveBody(server, "/item-groups", 200, "application/json", "{\"group\":[{\"name\":\"sample\"}]}");
            serve(server, "/timeout", ORIGIN_TIMEOUT);
            serve(server, "/unavailable", 503);
            serveBody(server, "/text", 200, PLAIN_TEXT, TEXT);
            serveBody(server, "/whitespace", 200, PLAIN_TEXT, " \t");
            serveBody(server, "/json-string", 200, "application/json", "\"hello world\"");
            serveRequestHeaders(server);
            server.createContext("/body-length", exchange -> {
                try {
                    final int received = exchange.getRequestBody().readAllBytes().length;
                    final byte[] response = String.valueOf(received).getBytes(StandardCharsets.US_ASCII);
                    exchange.getResponseHeaders().set("Content-Type", "application/json");
                    exchange.sendResponseHeaders(200, response.length);
                    exchange.getResponseBody().write(response);
                } finally {
                    exchange.close();
                }
            });
            server.start();
            final String address = "127.0.0.1:" + server.getAddress().getPort();

            final RegisterConfig config = new RegisterConfig();
            config.setServerLists(address);
            config.setProps(new Properties());
            client.init(config, Collections.emptyList(), null);

            context.getEnvironment().getPropertySources().addFirst(new MapPropertySource(
                    "sdk-status-test", Collections.singletonMap("sdk.status.test.url", "http://" + address + basePath)));
            context.register(RequestHeaderParameterProcessor.class);
            context.register(ClientConfiguration.class, SpringMvcContract.class, RequestBodyParameterProcessor.class,
                    StatusFallbackFactory.class, ThrowingFallback.class);
            context.getBeanFactory().registerSingleton("shenyuSdkClient", client);
            context.getBeanFactory().registerSingleton("valueRequests", valueRequests);
            context.refresh();
            test.accept(context);
        } finally {
            server.stop(0);
        }
    }

    private static HttpContext serve(final HttpServer server, final String path, final int status) {
        return serveBody(server, path, status, "application/json", "42");
    }

    private static void serveRequestHeaders(final HttpServer server) {
        server.createContext("/headers", exchange -> {
            try {
                final String mode = Objects.toString(exchange.getRequestHeaders().getFirst("X-Mode"), "");
                final String label = Objects.toString(exchange.getRequestHeaders().getFirst("X-Label"), "");
                final byte[] body = (mode + "|" + label).getBytes(StandardCharsets.UTF_8);
                exchange.getResponseHeaders().set("Content-Type", PLAIN_TEXT);
                exchange.sendResponseHeaders(200, body.length);
                exchange.getResponseBody().write(body);
            } finally {
                exchange.close();
            }
        });
    }

    private static HttpContext serveBody(final HttpServer server, final String path, final int status, final String contentType, final String text) {
        final byte[] body = text.getBytes(StandardCharsets.UTF_8);
        return server.createContext(path, exchange -> {
            try {
                if (!path.equals(exchange.getRequestURI().getRawPath())) {
                    exchange.sendResponseHeaders(404, -1);
                    return;
                }
                exchange.getResponseHeaders().set("Content-Type", contentType);
                exchange.sendResponseHeaders(status, body.length);
                exchange.getResponseBody().write(body);
            } finally {
                exchange.close();
            }
        });
    }

    private enum Transport {
        APACHE(HttpShenyuSdkClient::new),
        OKHTTP(OkHttpShenyuSdkClient::new);

        private final Supplier<ShenyuSdkClient> factory;

        Transport(final Supplier<ShenyuSdkClient> factory) {
            this.factory = factory;
        }

        private ShenyuSdkClient create() {
            return factory.get();
        }
    }

    @Configuration(proxyBeanMethods = false)
    @EnableShenyuClients(basePackageClasses = StatusClient.class)
    static class ClientConfiguration {
    }

    @ShenyuClient(name = "status-client", url = "${sdk.status.test.url}")
    public interface StatusClient {

        default String greeting(final String name) {
            return "hello " + name;
        }

        default int incrementedValue() {
            return readValue() + 1;
        }

        @GetMapping("/value")
        Integer readValue();

        @GetMapping("value")
        Integer readRelativeValue();

        @GetMapping("/headers")
        String readNamedHeader(@RequestHeader("X-Mode") String mode);

        @GetMapping("/headers")
        String readHeaderMap(@RequestHeader Map<String, String> headers);

        @GetMapping("/item")
        Item readItem();

        @GetMapping("/items")
        List<Item> readItems();

        @GetMapping("/item-groups")
        Map<String, List<Item>> readItemGroups();

        @GetMapping("/timeout")
        Integer readTimeout();

        @GetMapping("/timeout")
        ShenyuResponse rawTimeout();

        @GetMapping(value = "/text", produces = "text/plain")
        String readText();

        @GetMapping("/text")
        ShenyuResponse rawText();

        @GetMapping("/whitespace")
        String readWhitespace();

        @GetMapping("/json-string")
        String readJsonString();

        @PostMapping(value = "/body-length", consumes = "text/plain")
        Integer measureBody(@RequestBody String text);
    }

    public record Item(String name) {
    }

    @ShenyuClient(name = "package-private-client", url = "${sdk.status.test.url}")
    interface PackagePrivateClient extends PrivateFallbackSupport {

        default String localGreeting() {
            return "local";
        }

        default String explode() {
            throw new IllegalStateException("boom");
        }

        default String illegalAccessExplode() throws IllegalAccessException {
            throw new IllegalAccessException("body failure keeps its identity");
        }
    }

    interface PrivateFallbackSupport {

        @GetMapping("/value")
        Integer readValue();

        default int inheritedIncrement() {
            return 43;
        }
    }

    @ShenyuClient(name = "fallback-status-client", url = "${sdk.status.test.url}", fallbackFactory = StatusFallbackFactory.class)
    public interface FallbackStatusClient {

        @GetMapping("/timeout")
        Integer readTimeout();
    }

    @ShenyuClient(name = "throwing-client", url = "${sdk.status.test.url}", fallback = ThrowingFallback.class)
    public interface ThrowingClient {

        @GetMapping("/unavailable")
        Integer unchecked();

        @GetMapping("/unavailable")
        Integer checked() throws IOException;
    }

    public static class ThrowingFallback implements ThrowingClient {

        private final IllegalStateException unavailable = new IllegalStateException("Service unavailable");

        private final IOException offline = new IOException("No local copy");

        @Override
        public Integer unchecked() {
            throw unavailable;
        }

        @Override
        public Integer checked() throws IOException {
            throw offline;
        }
    }

    public static class StatusFallbackFactory implements FallbackFactory<FallbackStatusClient> {

        private Throwable cause;

        @Override
        public FallbackStatusClient create(final Throwable cause) {
            this.cause = cause;
            return () -> FALLBACK_RESULT;
        }
    }
}
