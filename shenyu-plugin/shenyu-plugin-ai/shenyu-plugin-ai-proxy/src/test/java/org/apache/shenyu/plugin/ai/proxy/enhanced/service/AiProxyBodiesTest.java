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

package org.apache.shenyu.plugin.ai.proxy.enhanced.service;

import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;
import reactor.test.publisher.TestPublisher;

import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.Iterator;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.fail;

class AiProxyBodiesTest {

    @Test
    void resubscriptionDiscardsPartialBodyAndDecodesUtf8AcrossChunks() {
        byte[] bytes = "€".getBytes(StandardCharsets.UTF_8);
        IllegalStateException failure = new IllegalStateException("interrupted response");
        Flux<byte[]> partial = Flux.just(new byte[]{1}).concatWith(Flux.error(failure));
        Flux<byte[]> complete = Flux.just(Arrays.copyOf(bytes, 1), Arrays.copyOfRange(bytes, 1, bytes.length));
        Iterator<Flux<byte[]>> attempts = List.of(partial, complete).iterator();
        Mono<String> body = AiProxyBodies.materialize(Flux.defer(attempts::next), () -> fail("unexpected overflow"));

        StepVerifier.create(body)
                .expectErrorSatisfies(error -> assertSame(failure, error))
                .verify();

        StepVerifier.create(body)
                .expectNext("€")
                .verifyComplete();
    }

    @Test
    void cumulativeOverflowCancelsAnUnfinishedUpstream() {
        TestPublisher<byte[]> source = TestPublisher.create();
        AiProxyException overflow = new AiProxyException(AiProxyException.Kind.CONTENT, "overflow", null);

        StepVerifier.create(AiProxyBodies.materialize(source.flux(), () -> overflow))
                .then(() -> source.next(new byte[AiProxyBodies.MAX_BODY_BYTES], new byte[1]))
                .expectErrorSatisfies(error -> assertSame(overflow, error))
                .verify();

        source.assertCancelled();
    }

    @Test
    void downstreamCancellationStopsAnIncompleteBody() {
        TestPublisher<byte[]> source = TestPublisher.create();

        StepVerifier.create(AiProxyBodies.materialize(source.flux(), () -> fail("unexpected overflow")))
                .then(() -> source.next(new byte[]{1}))
                .thenCancel()
                .verify();

        source.assertCancelled();
    }
}
