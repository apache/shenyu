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

package org.apache.shenyu.plugin.ai.proxy.enhanced.transport;

import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.springframework.http.client.reactive.ReactorClientHttpConnector;
import org.springframework.web.reactive.function.client.WebClient;
import reactor.core.publisher.Mono;
import reactor.netty.DisposableServer;
import reactor.netty.http.client.HttpClient;
import reactor.netty.http.server.HttpServer;
import reactor.test.StepVerifier;

import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * Coverage of what a real connector does with the requests the transport accepts and the
 * requests it refuses.
 *
 * <p>The connector here is the one the gateway uses. A test that replaces the connector
 * with a stub proves only that the transport handed the request over, so this test uses a
 * real server and counts the requests it receives.</p>
 */
class WebClientAiProxyTransportRealConnectorTest {

    private static final String POST = "POST";

    private static final String UPSTREAM_RECEIVED = "the upstream must receive the request";

    private static final String UPSTREAM_NOT_RECEIVED = "the upstream must not receive the request";

    private DisposableServer server;

    private final AtomicInteger serverHits = new AtomicInteger();

    @AfterEach
    void tearDown() {
        if (Objects.nonNull(server)) {
            server.disposeNow();
        }
    }

    @Test
    void aRequestWithoutHeadersReachesTheUpstream() {
        final String destination = startServer();

        StepVerifier.create(transport().execute(request(POST, URI.create(destination), null)))
                .expectNextCount(1)
                .verifyComplete();

        assertEquals(1, serverHits.get(), UPSTREAM_RECEIVED);
    }

    @Test
    void aRequestWithHeadersReachesTheUpstream() {
        final String destination = startServer();

        StepVerifier.create(transport().execute(request(POST, URI.create(destination), Map.of("a", List.of("b")))))
                .expectNextCount(1)
                .verifyComplete();

        assertEquals(1, serverHits.get(), UPSTREAM_RECEIVED);
    }

    @Test
    void aMethodTheUpstreamDoesNotKnowReachesTheUpstream() {
        // A method is a case sensitive token, so a method the upstream does not know is
        // sent and the upstream answers it. That answer is an upstream fact, not a local
        // refusal, so the request stays an attempt.
        final String destination = startServer();

        StepVerifier.create(transport().execute(request("TELEPORT", URI.create(destination), Map.of())))
                .expectNextCount(1)
                .verifyComplete();

        assertEquals(1, serverHits.get(), UPSTREAM_RECEIVED);
    }

    @Test
    void aRequestWithAMethodCarryingASpaceNeverReachesTheUpstream() {
        final String destination = startServer();

        StepVerifier.create(transport().execute(request("PO ST", URI.create(destination), Map.of())))
                .expectError(AiProxyException.class)
                .verify();

        assertEquals(0, serverHits.get(), UPSTREAM_NOT_RECEIVED);
    }

    @Test
    void aRequestForANonHttpSchemeNeverReachesTheUpstream() {
        StepVerifier.create(transport().execute(request(POST, URI.create("ftp://127.0.0.1:1/v1"), Map.of())))
                .expectError(AiProxyException.class)
                .verify();

        assertEquals(0, serverHits.get(), UPSTREAM_NOT_RECEIVED);
    }

    @Test
    void aRequestForADestinationWithoutAHostNeverReachesTheUpstream() {
        StepVerifier.create(transport().execute(request(POST, URI.create("http:/path/only"), Map.of())))
                .expectError(AiProxyException.class)
                .verify();

        assertEquals(0, serverHits.get(), UPSTREAM_NOT_RECEIVED);
    }

    @Test
    void aRequestWhosePortIsOutOfRangeNeverReachesTheUpstream() {
        StepVerifier.create(transport().execute(request(POST, URI.create("http://127.0.0.1:65536/v1"), Map.of())))
                .expectError(AiProxyException.class)
                .verify();

        assertEquals(0, serverHits.get(), UPSTREAM_NOT_RECEIVED);
    }

    @Test
    void aDestinationNothingListensOnIsAConnectionFailure() {
        // The port is in range, so the refusal is not knowable locally. The connection
        // fails after the attempt started, so it stays a transport failure.
        final int unusedPort = unusedPort();

        StepVerifier.create(transport().execute(request(POST, URI.create("http://127.0.0.1:" + unusedPort + "/v1"), Map.of())))
                .expectError(AiTransportException.class)
                .verify();

        assertEquals(0, serverHits.get(), UPSTREAM_NOT_RECEIVED);
    }

    private String startServer() {
        final DisposableServer started = server();
        return "http://127.0.0.1:" + started.port() + "/v1";
    }

    private int unusedPort() {
        // A port the operating system hands out and nothing keeps listening on.
        final DisposableServer started = server();
        final int port = started.port();
        started.disposeNow();
        server = null;
        return port;
    }

    private DisposableServer server() {
        server = HttpServer.create()
                .host("127.0.0.1")
                .port(0)
                .handle((request, response) -> {
                    serverHits.incrementAndGet();
                    return response.sendString(Mono.just("{}")).then();
                })
                .bindNow();
        return server;
    }

    private WebClientAiProxyTransport transport() {
        final WebClient webClient = WebClient.builder()
                .clientConnector(new ReactorClientHttpConnector(HttpClient.create()))
                .build();
        return new WebClientAiProxyTransport(webClient, new AiProxyTransportProperties(), null);
    }

    private AiUpstreamRequest request(final String method, final URI uri, final Map<String, List<String>> headers) {
        final AiUpstreamRequest request = new AiUpstreamRequest();
        request.setMethod(method);
        request.setUri(uri);
        request.setHeaders(headers);
        request.setBody("{}".getBytes(StandardCharsets.UTF_8));
        return request;
    }
}
