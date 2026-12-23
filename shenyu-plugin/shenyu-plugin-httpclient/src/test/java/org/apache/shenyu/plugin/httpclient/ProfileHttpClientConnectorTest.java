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

package org.apache.shenyu.plugin.httpclient;

import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.web.reactive.function.client.WebClient;
import reactor.core.publisher.Mono;
import reactor.netty.Connection;
import reactor.netty.DisposableServer;
import reactor.netty.http.client.HttpClient;
import reactor.netty.http.server.HttpServer;
import reactor.test.StepVerifier;

import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;

class ProfileHttpClientConnectorTest {

    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    void profileAttemptsCannotFollowRedirectsToAnotherService(final boolean webClient) {
        AtomicInteger foreignRequests = new AtomicInteger();
        DisposableServer other = HttpServer.create().host("127.0.0.1").port(0).handle((request, response) -> {
            foreignRequests.incrementAndGet();
            return response.sendString(Mono.just("foreign"));
        }).bindNow();
        DisposableServer selected = HttpServer.create().host("127.0.0.1").port(0)
                .handle((request, response) -> response.sendRedirect("http://127.0.0.1:" + other.port())).bindNow();
        try {
            String url = "http://127.0.0.1:" + selected.port();
            HttpClient configured = HttpClient.create().followRedirect(true);
            Mono<Integer> status = status(url, configured, webClient, true);
            assertEquals(302, status.block());
            assertEquals(0, foreignRequests.get());
            assertEquals(200, status(url, configured, webClient, false).block());
            assertEquals(1, foreignRequests.get());
        } finally {
            selected.disposeNow();
            other.disposeNow();
        }
    }

    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    void nativeReconnectionCannotReplayAnUnvalidatedAttempt(final boolean webClient) {
        AtomicInteger requests = new AtomicInteger();
        DisposableServer selected = HttpServer.create().host("127.0.0.1").port(0).handle((request, response) -> {
            requests.incrementAndGet();
            return response.withConnection(Connection::dispose).then();
        }).bindNow();
        try {
            String url = "http://127.0.0.1:" + selected.port();
            StepVerifier.create(status(url, HttpClient.create(), webClient, true)).expectError().verify();
            assertEquals(1, requests.get());
        } finally {
            selected.disposeNow();
        }
    }

    private Mono<Integer> status(final String url, final HttpClient configured, final boolean webClient, final boolean profiled) {
        if (webClient) {
            WebClient client = WebClient.builder().clientConnector(ProfileHttpClientConnector.create(configured)).build();
            Mono<Integer> result = client.get().uri(url).exchangeToMono(response -> Mono.just(response.statusCode().value()));
            return profiled ? result.contextWrite(context -> context.put(ProfileHttpClientConnector.PROFILE_ATTEMPT, true)) : result;
        }
        HttpClient client = profiled ? ProfileHttpClientConnector.restrict(configured) : configured;
        return client.get().uri(url).responseSingle((response, bytes) -> bytes.then(Mono.just(response.status().code())));
    }
}
