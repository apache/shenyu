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

package org.apache.shenyu.sdk.spring.header;

import com.sun.net.httpserver.Headers;
import com.sun.net.httpserver.HttpServer;
import org.apache.shenyu.registry.api.config.RegisterConfig;
import org.apache.shenyu.sdk.core.client.ShenyuSdkClient;
import org.apache.shenyu.sdk.httpclient.HttpShenyuSdkClient;
import org.apache.shenyu.sdk.okhttp.OkHttpShenyuSdkClient;
import org.apache.shenyu.sdk.spring.EnableShenyuClients;
import org.apache.shenyu.sdk.spring.ShenyuClient;
import org.apache.shenyu.sdk.spring.annotation.RequestHeaderParameterProcessor;
import org.apache.shenyu.sdk.spring.support.SpringMvcContract;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.context.annotation.AnnotationConfigApplicationContext;
import org.springframework.context.annotation.Configuration;
import org.springframework.core.env.MapPropertySource;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.RequestHeader;

import java.net.InetSocketAddress;
import java.time.DayOfWeek;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;

class ShenyuClientRequestHeaderTest {

    @ParameterizedTest
    @ValueSource(strings = {"apache", "okhttp"})
    void sendsNamedHeaderValues(final String transport) throws Exception {
        final AtomicReference<Headers> received = new AtomicReference<>();
        final HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        server.createContext("/items", exchange -> {
            try {
                received.set(exchange.getRequestHeaders());
                exchange.sendResponseHeaders(204, -1);
            } finally {
                exchange.close();
            }
        });
        server.start();
        try (ShenyuSdkClient sdkClient = "apache".equals(transport) ? new HttpShenyuSdkClient() : new OkHttpShenyuSdkClient();
                AnnotationConfigApplicationContext context = new AnnotationConfigApplicationContext()) {
            final String address = "127.0.0.1:" + server.getAddress().getPort();
            context.getEnvironment().getPropertySources().addFirst(
                    new MapPropertySource("sdk-header-test", Map.of("sdk.header.test.url", "http://" + address)));
            final RegisterConfig config = new RegisterConfig();
            config.setServerLists(address);
            config.setProps(new Properties());
            sdkClient.init(config, List.of(), null);
            context.getBeanFactory().registerSingleton("shenyuSdkClient", sdkClient);
            context.register(ClientConfiguration.class, SpringMvcContract.class, RequestHeaderParameterProcessor.class);
            context.refresh();
            final HeaderClient client = context.getBean(HeaderClient.class);
            assertScalarHeaders(client, received);
            assertRepeatedHeaders(client, received);
        } finally {
            server.stop(0);
        }
    }

    private static void assertScalarHeaders(final HeaderClient client, final AtomicReference<Headers> received) {
        client.scalars(42L, true, DayOfWeek.MONDAY, null, null);
        final Headers scalars = received.get();
        assertAll(
                () -> assertEquals(List.of("42"), scalars.get("X-Tenant-Id")),
                () -> assertEquals(List.of("true"), scalars.get("X-Active")),
                () -> assertEquals(List.of("MONDAY"), scalars.get("X-Day")),
                () -> assertNull(scalars.get("X-Optional")),
                () -> assertNull(scalars.get("X-Default")));
        client.scalars(null, false, DayOfWeek.FRIDAY, 17, 5);
        assertEquals(List.of("null"), received.get().get("X-Tenant-Id"));
        assertEquals(List.of("17"), received.get().get("X-Optional"));
        assertEquals(List.of("5"), received.get().get("X-Default"));
    }

    private static void assertRepeatedHeaders(final HeaderClient client, final AtomicReference<Headers> received) {
        client.multiple(List.of(4, 7, 4), new String[]{"a", "b"}, new int[]{1, 2});
        final Headers multiple = received.get();
        assertAll(
                () -> assertEquals(List.of("static", "4", "7", "4"), multiple.get("X-Ids")),
                () -> assertEquals(List.of("a", "b"), multiple.get("X-Tags")),
                () -> assertEquals(List.of("1", "2"), multiple.get("X-Codes")));
        client.multiple(List.of(), new String[0], new int[0]);
        assertEquals(List.of("static"), received.get().get("X-Ids"));
        assertNull(received.get().get("X-Tags"));
        assertNull(received.get().get("X-Codes"));
    }

    @Configuration(proxyBeanMethods = false)
    @EnableShenyuClients(basePackageClasses = HeaderClient.class)
    static class ClientConfiguration {
    }

    @ShenyuClient(name = "header-client", url = "${sdk.header.test.url}")
    public interface HeaderClient {

        @GetMapping("/items")
        void scalars(@RequestHeader("X-Tenant-Id") Long tenant, @RequestHeader("X-Active") boolean active,
                     @RequestHeader(name = "X-Day") DayOfWeek day, @RequestHeader(value = "X-Optional", required = false) Integer optional,
                     @RequestHeader(value = "X-Default", defaultValue = "25") Integer defaulted);

        @GetMapping(value = "/items", headers = "X-Ids=static")
        void multiple(@RequestHeader("X-Ids") List<Integer> ids, @RequestHeader("X-Tags") String[] tags, @RequestHeader("X-Codes") int[] codes);
    }
}
