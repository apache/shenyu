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

package org.apache.shenyu.springboot.plugin.websocket;

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.httpclient.NettyHttpClientPlugin;
import org.apache.shenyu.plugin.httpclient.config.UpstreamPoolGroupRegistry;
import org.apache.shenyu.springboot.starter.plugin.httpclient.HttpClientPluginConfiguration;
import org.junit.jupiter.api.Test;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.web.server.autoconfigure.ServerProperties;
import org.springframework.boot.context.properties.EnableConfigurationProperties;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.context.annotation.Configuration;
import org.springframework.http.HttpStatus;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.reactive.socket.client.ReactorNettyWebSocketClient;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.netty.Connection;
import reactor.netty.DisposableServer;
import reactor.netty.http.client.HttpClient;
import reactor.netty.http.server.HttpServer;
import reactor.netty.resources.ConnectionProvider;

import java.net.URI;
import java.time.Duration;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.atomic.AtomicReference;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

class WebSocketPoolIsolationTest {

    private static final Duration TIMEOUT = Duration.ofSeconds(10);

    @Test
    void testSaturatedWebSocketPoolDoesNotStarveHttpToSameUpstream() {
        DisposableServer upstream = HttpServer.create()
                .host("127.0.0.1")
                .route(routes -> routes.ws("/socket", (in, out) -> in.receive().then())
                        .get("/http", (request, response) -> response.sendString(Mono.just("ok"))))
                .bindNow(TIMEOUT);
        AtomicReference<ConnectionProvider> websocketPool = new AtomicReference<>();
        try {
            starterContext()
                    .withPropertyValues("shenyu.httpclient.pool.max-connections=1", "shenyu.httpclient.pool.acquire-timeout=500")
                    .run(context -> {
                        assertThat(context).hasNotFailed();
                        ReactorNettyWebSocketClient client = context.getBean(ReactorNettyWebSocketClient.class);
                        websocketPool.set(provider(client.getHttpClient()));
                        URI websocketUri = URI.create("ws://127.0.0.1:" + upstream.port() + "/socket");
                        Sinks.Empty<Void> ready = Sinks.empty();
                        CompletableFuture<Void> held = client.execute(websocketUri, session -> {
                            ready.tryEmitEmpty();
                            return session.receive().then();
                        }).toFuture();
                        try {
                            ready.asMono().block(TIMEOUT);
                            assertThatThrownBy(() -> client.execute(websocketUri, session -> Mono.empty()).block(TIMEOUT))
                                    .hasStackTraceContaining("PoolAcquireTimeoutException");
                            assertThat(held).isNotDone();
                            assertHttpResponse(context.getBean(NettyHttpClientPlugin.class), upstream.port());
                            assertThat(held).isNotDone();
                            assertThat(websocketPool.get().isDisposed()).isFalse();
                        } finally {
                            held.cancel(true);
                        }
                    });
            assertThat(websocketPool.get().isDisposed()).isTrue();
        } finally {
            upstream.disposeNow(TIMEOUT);
        }
    }

    @Test
    void testNamedGroupKeepsItsConfiguredPoolNameAndProvider() {
        starterContext().withPropertyValues(
                "shenyu.httpclient.pool-groups[0].name=shenyu-websocket",
                "shenyu.httpclient.pool-groups[0].max-connections=2").run(context -> {
                    assertThat(context).hasNotFailed();
                    HttpClient httpClient = context.getBeanProvider(HttpClient.class).getObject();
                    HttpClient wsClient = context.getBean(ReactorNettyWebSocketClient.class).getHttpClient();
                    HttpClient groupClient = context.getBean(UpstreamPoolGroupRegistry.class).httpClientFor("shenyu-websocket");
                    assertThat(provider(wsClient)).isNotSameAs(provider(httpClient)).isNotSameAs(provider(groupClient));
                    assertThat(provider(wsClient).name()).isEqualTo("shenyu-websocket-1");
                    assertThat(provider(groupClient).name()).isEqualTo("shenyu-websocket");
                    assertThat(provider(groupClient).maxConnections()).isEqualTo(2);
                });
    }

    @Test
    void testCustomHttpClientRemainsTheWebSocketFallback() {
        ConnectionProvider custom = ConnectionProvider.builder("custom").build();
        try {
            starterContext().withBean(HttpClient.class, () -> HttpClient.create(custom)).run(context -> {
                assertThat(context).hasNotFailed().doesNotHaveBean("shenyuWebSocketHttpClient");
                assertThat(provider(context.getBean(ReactorNettyWebSocketClient.class).getHttpClient())).isSameAs(custom);
            });
        } finally {
            custom.dispose();
        }
    }

    private static ApplicationContextRunner starterContext() {
        return new ApplicationContextRunner()
                .withConfiguration(AutoConfigurations.of(HttpClientPluginConfiguration.class, WebSocketPluginConfiguration.class))
                .withUserConfiguration(PropertiesConfiguration.class)
                .withBean(ShenyuConfig.class)
                .withBean(ServerProperties.class);
    }

    private static ConnectionProvider provider(final HttpClient client) {
        return client.configuration().connectionProvider();
    }

    private void assertHttpResponse(final NettyHttpClientPlugin plugin, final int port) {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/http").build());
        exchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
        exchange.getAttributes().put(Constants.HTTP_URI, URI.create("http://127.0.0.1:" + port + "/http"));
        plugin.execute(exchange, forwarded -> forwarded.<Connection>getRequiredAttribute(Constants.CLIENT_RESPONSE_CONN_ATTR)
                        .inbound().receive().aggregate().asString()
                        .switchIfEmpty(Mono.error(new AssertionError("Missing upstream response body")))
                        .doOnNext(body -> assertThat(body).isEqualTo("ok")).then())
                .block(TIMEOUT);
        assertThat(exchange.getResponse().getStatusCode()).isEqualTo(HttpStatus.OK);
    }

    @Configuration(proxyBeanMethods = false)
    @EnableConfigurationProperties
    static class PropertiesConfiguration {
    }
}
