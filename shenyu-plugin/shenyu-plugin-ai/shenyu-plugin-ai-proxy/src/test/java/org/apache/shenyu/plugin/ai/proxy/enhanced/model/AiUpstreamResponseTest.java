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

package org.apache.shenyu.plugin.ai.proxy.enhanced.model;

import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyBodies;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Flux;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;

/**
 * Test cases for {@link AiUpstreamResponse}.
 */
class AiUpstreamResponseTest {

    @Test
    void testAccessorsExposeStatusHeadersAndBody() {
        Map<String, java.util.List<String>> headers = Map.of("Content-Type", java.util.List.of("application/json"));
        AiUpstreamResponse response = new AiUpstreamResponse(201, headers, Flux.just("ok".getBytes(StandardCharsets.UTF_8)));

        assertEquals(201, response.getStatusCode());
        assertSame(headers, response.getHeaders());
        StepVerifier.create(response.getBody().map(bytes -> new String(bytes, StandardCharsets.UTF_8)))
                .expectNext("ok")
                .verifyComplete();
    }

    @Test
    void testEmptyBodyCompletesWithoutEmittingChunks() {
        AiUpstreamResponse response = new AiUpstreamResponse(204, Map.of(), Flux.empty());

        assertEquals(204, response.getStatusCode());
        assertEquals(Map.of(), response.getHeaders());
        StepVerifier.create(response.getBody()).verifyComplete();
    }

    @Test
    void testMaterializeBoundedBodyAndOverflowContract() {
        AiProxyException overflow = new AiProxyException(AiProxyException.Kind.CONTENT, "overflow", null);

        StepVerifier.create(AiProxyBodies.materialize(
                        Flux.just("hel".getBytes(StandardCharsets.UTF_8), "lo".getBytes(StandardCharsets.UTF_8)), () -> overflow))
                .expectNext("hello")
                .verifyComplete();

        byte[] exact = new byte[AiProxyBodies.MAX_BODY_BYTES];
        Arrays.fill(exact, (byte) 'a');
        StepVerifier.create(AiProxyBodies.materialize(Flux.just(exact), () -> overflow))
                .assertNext(body -> assertEquals(AiProxyBodies.MAX_BODY_BYTES, body.length()))
                .verifyComplete();

        StepVerifier.create(AiProxyBodies.materialize(Flux.just(exact, new byte[1]), () -> overflow))
                .expectErrorSatisfies(error -> assertSame(overflow, error))
                .verify();

        StepVerifier.create(AiProxyBodies.materialize(Flux.empty(), () -> overflow))
                .expectNext("")
                .verifyComplete();
    }
}
