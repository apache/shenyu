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

package org.apache.shenyu.plugin.base.utils;

import org.apache.shenyu.common.constant.Constants;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.NullSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;
import reactor.test.publisher.PublisherProbe;

import java.time.Duration;
import java.util.Objects;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class SharedHttpRequestDeadlineTest {

    private static final Duration BUDGET = Duration.ofMinutes(1);

    private final MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/divide"));

    @Test
    void exhaustedAdmissionBudgetRejectsHeadersAndSkipsUpstreamSubscription() {
        exchange.getAttributes().put(Constants.CHAIN_START_TIME, System.nanoTime() - BUDGET.toNanos());
        SharedHttpRequestDeadline deadline = new SharedHttpRequestDeadline(exchange, BUDGET.toMillis());
        PublisherProbe<Void> request = PublisherProbe.empty();

        assertTrue(deadline.expired());
        assertGatewayTimeout(assertThrows(SharedHttpRequestDeadline.Expired.class, () -> deadline.acceptedHeaders(MediaType.TEXT_EVENT_STREAM)));
        StepVerifier.create(deadline.limit(request.mono()))
                .expectErrorSatisfies(this::assertGatewayTimeout)
                .verify();
        request.assertWasNotSubscribed();
    }

    @ParameterizedTest
    @NullSource
    @ValueSource(strings = {"*/*", "text/*", "application/*", "application/json"})
    void finiteOrUnspecifiedHeadersKeepDeadlineAndCancelUpstream(final String type) {
        SharedHttpRequestDeadline deadline = new SharedHttpRequestDeadline(exchange, BUDGET.toMillis());
        PublisherProbe<Void> request = PublisherProbe.of(Mono.never());

        StepVerifier.withVirtualTime(() -> deadline.limit(request.mono()))
                .then(() -> deadline.acceptedHeaders(Objects.isNull(type) ? null : MediaType.parseMediaType(type)))
                .thenAwait(BUDGET)
                .expectErrorSatisfies(this::assertGatewayTimeout)
                .verify(Duration.ofSeconds(5));
        request.assertWasCancelled();
    }

    @ParameterizedTest
    @ValueSource(strings = {"text/event-stream;charset=UTF-8", "application/x-ndjson"})
    void streamingHeadersReleaseOnlyTheTimerAndPreserveDownstreamCancellation(final String type) {
        SharedHttpRequestDeadline deadline = new SharedHttpRequestDeadline(exchange, BUDGET.toMillis());
        PublisherProbe<Void> request = PublisherProbe.of(Mono.never());

        StepVerifier.withVirtualTime(() -> deadline.limit(request.mono()))
                .then(() -> deadline.acceptedHeaders(MediaType.parseMediaType(type)))
                .thenAwait(BUDGET.multipliedBy(2))
                .then(request::assertWasNotCancelled)
                .thenCancel()
                .verify(Duration.ofSeconds(5));
        request.assertWasCancelled();
    }

    @Test
    void acceptedStreamStillPropagatesBodyCompletionAndFailure() {
        SharedHttpRequestDeadline deadline = new SharedHttpRequestDeadline(exchange, BUDGET.toMillis());
        deadline.acceptedHeaders(MediaType.TEXT_EVENT_STREAM);
        StepVerifier.create(deadline.limit(Mono.empty())).verifyComplete();
        IllegalStateException failure = new IllegalStateException("body failed");
        StepVerifier.create(deadline.limit(Mono.error(failure)))
                .expectErrorSatisfies(error -> assertSame(failure, error))
                .verify();
    }

    private void assertGatewayTimeout(final Throwable error) {
        assertEquals(HttpStatus.GATEWAY_TIMEOUT, assertInstanceOf(SharedHttpRequestDeadline.Expired.class, error).getStatusCode());
    }
}
