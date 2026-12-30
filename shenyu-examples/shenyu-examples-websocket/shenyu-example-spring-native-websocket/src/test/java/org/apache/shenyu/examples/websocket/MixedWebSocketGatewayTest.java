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

package org.apache.shenyu.examples.websocket;

import jakarta.servlet.Filter;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import org.apache.catalina.connector.Connector;
import org.apache.tomcat.websocket.Constants;
import org.apache.tomcat.websocket.WsWebSocketContainer;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledIfSystemProperty;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.boot.builder.SpringApplicationBuilder;
import org.springframework.boot.test.context.TestConfiguration;
import org.springframework.boot.web.embedded.tomcat.TomcatServletWebServerFactory;
import org.springframework.boot.web.server.WebServerFactoryCustomizer;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.context.annotation.Bean;
import org.springframework.web.socket.TextMessage;
import org.springframework.web.socket.WebSocketSession;
import org.springframework.web.socket.client.standard.StandardWebSocketClient;
import org.springframework.web.socket.handler.TextWebSocketHandler;

import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.time.Duration;
import java.util.Map;
import java.util.Objects;
import java.util.UUID;
import java.util.concurrent.BlockingQueue;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.LinkedBlockingQueue;
import java.util.concurrent.TimeUnit;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;

/** Exercise both registration starters through a disposable Admin and gateway. */
@EnabledIfSystemProperty(named = "shenyu.test.mixed-gateway", matches = "true")
class MixedWebSocketGatewayTest {

    private static final Logger LOG = LoggerFactory.getLogger(MixedWebSocketGatewayTest.class);

    private static final int HTTP_PORT = Integer.getInteger("shenyu.test.mixed-http-port", 18180);

    private static final int WEBSOCKET_PORT = Integer.getInteger("shenyu.test.mixed-websocket-port", 18182);

    private static final Duration SYNC_TIMEOUT = Duration.ofSeconds(30);

    private static final Duration REQUEST_TIMEOUT = Duration.ofSeconds(5);

    @Test
    void forwardsHttpToTheSameApplicationAsTheOpenWebSocket() throws Exception {
        final String admin = System.getProperty("shenyu.test.admin-url", "http://127.0.0.1:19095");
        final String gateway = System.getProperty("shenyu.test.gateway-url", "http://127.0.0.1:19195");
        final String token = UUID.randomUUID().toString();
        final String socketUrl = gateway.replaceFirst("^http", "ws") + "/mixed-ws/myWebSocket?token=" + token;
        final Inbox inbox = new Inbox();
        try (ConfigurableApplicationContext context = new SpringApplicationBuilder(TestNativeWebsocketApplication.class, Fixture.class)
                .run("--server.address=127.0.0.1", "--server.port=" + HTTP_PORT,
                        "--shenyu.register.serverLists=" + admin, "--shenyu.discovery.type=local",
                        "--shenyu.client.http.props.appName=mixed-mvc", "--shenyu.client.http.props.contextPath=/mixed-mvc",
                        "--shenyu.client.http.props.host=127.0.0.1", "--shenyu.client.http.props.port=" + HTTP_PORT,
                        "--shenyu.client.websocket.props.appName=mixed-ws", "--shenyu.client.websocket.props.contextPath=/mixed-ws",
                        "--shenyu.client.websocket.props.host=127.0.0.1", "--shenyu.client.websocket.props.port=" + WEBSOCKET_PORT,
                        "--logging.level.root=info", "--logging.level.org.springframework.boot=info", "--logging.level.org.apache.shenyu=info");
                WebSocketSession session = connect(context.getBean(WsWebSocketContainer.class), socketUrl, inbox)) {
            session.sendMessage(new TextMessage("ping"));
            assertEquals("apache shenyu server send to " + token + " message : -> ping", inbox.receive());
            sendThroughMvc(gateway, token);
            assertEquals("from-mvc", inbox.receive());
        }
    }

    private WebSocketSession connect(final WsWebSocketContainer container, final String url, final Inbox inbox) {
        final StandardWebSocketClient client = new StandardWebSocketClient(container);
        client.setUserProperties(Map.of(Constants.IO_TIMEOUT_MS_PROPERTY, String.valueOf(REQUEST_TIMEOUT.toMillis())));
        // Keep the handshake on the polling thread so a timeout cannot leave an outstanding connection attempt.
        client.setTaskExecutor(null);
        return await().alias("WebSocket route synchronized").pollInSameThread().atMost(SYNC_TIMEOUT)
                .ignoreException(ExecutionException.class).until(() -> client.execute(inbox, url).get(), Objects::nonNull);
    }

    private void sendThroughMvc(final String gateway, final String token) {
        final HttpClient client = HttpClient.newBuilder().connectTimeout(REQUEST_TIMEOUT).build();
        final URI uri = URI.create(gateway + "/mixed-mvc/ws/sendMsg?token=" + token + "&msg=from-mvc");
        final HttpRequest request = HttpRequest.newBuilder(uri).timeout(REQUEST_TIMEOUT).GET().build();
        await().alias("MVC route synchronized").atMost(SYNC_TIMEOUT).untilAsserted(() -> {
            final HttpResponse<String> response = client.send(request, HttpResponse.BodyHandlers.ofString());
            assertEquals(200, response.statusCode(), response.body());
            assertEquals("Message sent successfully", response.body());
            LOG.info("Gateway HTTP response {} {}", response.statusCode(), response.body());
        });
    }

    static class Inbox extends TextWebSocketHandler {

        private final BlockingQueue<String> messages = new LinkedBlockingQueue<>();

        @Override
        protected void handleTextMessage(final WebSocketSession session, final TextMessage message) {
            LOG.info("Gateway WebSocket message {}", message.getPayload());
            messages.add(message.getPayload());
        }

        String receive() throws InterruptedException {
            return messages.poll(REQUEST_TIMEOUT.toMillis(), TimeUnit.MILLISECONDS);
        }
    }

    @TestConfiguration(proxyBeanMethods = false)
    static class Fixture {

        @Bean(destroyMethod = "destroy")
        WsWebSocketContainer clientContainer() {
            return new WsWebSocketContainer();
        }

        @Bean
        WebServerFactoryCustomizer<TomcatServletWebServerFactory> webSocketConnector() {
            return factory -> {
                final Connector connector = new Connector();
                connector.setProperty("address", "127.0.0.1");
                connector.setPort(WEBSOCKET_PORT);
                factory.addAdditionalTomcatConnectors(connector);
            };
        }

        // Both connectors serve the same servlet context. Reject a route that borrowed its sibling's port.
        @Bean
        Filter requireProtocolPort() {
            return (request, response, chain) -> {
                final boolean upgrade = "websocket".equalsIgnoreCase(((HttpServletRequest) request).getHeader("Upgrade"));
                final int expectedPort = upgrade ? WEBSOCKET_PORT : HTTP_PORT;
                if (request.getLocalPort() != expectedPort) {
                    LOG.warn("Expected upstream port {} but received the request on {}", expectedPort, request.getLocalPort());
                    ((HttpServletResponse) response).sendError(HttpServletResponse.SC_BAD_REQUEST);
                    return;
                }
                chain.doFilter(request, response);
            };
        }
    }
}
