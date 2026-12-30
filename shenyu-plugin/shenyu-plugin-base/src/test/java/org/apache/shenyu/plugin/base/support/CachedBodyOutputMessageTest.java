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

package org.apache.shenyu.plugin.base.support;

import org.junit.jupiter.api.Test;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DefaultDataBufferFactory;
import org.springframework.http.HttpHeaders;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;
import reactor.test.publisher.PublisherProbe;
import reactor.test.publisher.TestPublisher;

import java.nio.charset.StandardCharsets;
import java.time.Duration;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests the cached body publisher used by gateway decorators and message writers.
 */
class CachedBodyOutputMessageTest {

    private final MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/request"));

    private final CachedBodyOutputMessage message = new CachedBodyOutputMessage(exchange, new HttpHeaders());

    @Test
    void testReadingBeforeWritingFails() {
        assertFalse(message.getCache());

        StepVerifier.create(message.getBody()).verifyError(IllegalStateException.class);
    }

    @Test
    void testWriteStoresThePublisherUntilTheBodyIsRead() {
        PublisherProbe<DataBuffer> source = PublisherProbe.of(Flux.just(buffer("first"), buffer("second")));

        StepVerifier.create(message.writeWith(source.flux())).verifyComplete();

        assertTrue(message.getCache());
        source.assertWasNotSubscribed();
        StepVerifier.create(message.getBody().map(CachedBodyOutputMessageTest::text))
                .expectNext("first", "second")
                .verifyComplete();
        source.assertWasSubscribed();
    }

    @Test
    void testWriteAndFlushFlattensAllFlushGroups() {
        StepVerifier.create(message.writeAndFlushWith(Flux.just(Mono.just(buffer("one")), Flux.empty(), Flux.just(buffer("two"), buffer("three")))))
                .verifyComplete();

        StepVerifier.create(message.getBody().map(CachedBodyOutputMessageTest::text))
                .expectNext("one", "two", "three")
                .verifyComplete();
    }

    @Test
    void testCompletingCachesAnEmptyBodyWithoutCommittingResponse() {
        StepVerifier.create(message.setComplete()).verifyComplete();

        assertTrue(message.getCache());
        assertFalse(message.isCommitted());
        assertFalse(exchange.getResponse().isCommitted());
        StepVerifier.create(message.getBody()).verifyComplete();
    }

    @Test
    void testBodyPublisherPropagatesFailureAfterPartialData() {
        IllegalStateException failure = new IllegalStateException("body failed");
        StepVerifier.create(message.writeWith(Flux.concat(Mono.just(buffer("partial")), Mono.error(failure)))).verifyComplete();

        StepVerifier.create(message.getBody().map(CachedBodyOutputMessageTest::text))
                .expectNext("partial")
                .expectErrorSatisfies(error -> assertSame(failure, error))
                .verify();
    }

    @Test
    void testCancellingBodyReadCancelsItsSource() {
        TestPublisher<DataBuffer> source = TestPublisher.create();
        StepVerifier.create(message.writeWith(source.flux())).verifyComplete();

        StepVerifier.create(message.getBody())
                .then(source::assertSubscribers)
                .thenCancel()
                .verify(Duration.ofSeconds(5));

        source.assertCancelled();
    }

    private static DataBuffer buffer(final String value) {
        return DefaultDataBufferFactory.sharedInstance.wrap(value.getBytes(StandardCharsets.UTF_8));
    }

    private static String text(final DataBuffer buffer) {
        return buffer.toString(StandardCharsets.UTF_8);
    }
}
