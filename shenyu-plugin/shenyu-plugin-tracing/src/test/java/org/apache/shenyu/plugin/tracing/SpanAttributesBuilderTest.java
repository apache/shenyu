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

package org.apache.shenyu.plugin.tracing;

import io.opentelemetry.api.common.AttributeKey;
import io.opentelemetry.api.trace.Span;
import io.opentelemetry.api.trace.StatusCode;
import io.opentelemetry.sdk.testing.exporter.InMemorySpanExporter;
import io.opentelemetry.sdk.trace.SdkTracerProvider;
import io.opentelemetry.sdk.trace.data.SpanData;
import io.opentelemetry.sdk.trace.export.SimpleSpanProcessor;
import io.opentelemetry.sdk.trace.samplers.Sampler;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.NullAndEmptySource;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.http.HttpStatus;
import org.springframework.http.HttpStatusCode;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ResponseStatusException;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.SignalType;

import java.net.URI;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.TimeoutException;
import java.util.function.Consumer;

/**
 * The Test Case For {@link SpanAttributesBuilder}, for the inputs which the plugin level test cases
 * of the span do not reach.
 */
public class SpanAttributesBuilderTest {

    private static final String ROUTE = "/dubbo/**";

    /**
     * The number of causes of a failure whose status and type are inspected.
     */
    private static final int CAUSE_CHAIN_LIMIT = 16;

    private static final AttributeKey<String> REQUEST_METHOD = AttributeKey.stringKey(TracingConstants.HTTP_REQUEST_METHOD);

    private static final AttributeKey<String> CONTEXT_PATH = AttributeKey.stringKey(TracingConstants.CONTEXT_PATH);

    private static final AttributeKey<String> UPSTREAM_HOST = AttributeKey.stringKey(TracingConstants.UPSTREAM_HOST);

    private static final AttributeKey<String> SELECTOR_ID = AttributeKey.stringKey(TracingConstants.SELECTOR_ID);

    private static final AttributeKey<String> ERROR_TYPE = AttributeKey.stringKey(TracingConstants.ERROR_TYPE);

    private static final AttributeKey<Long> STATUS_CODE = AttributeKey.longKey(TracingConstants.HTTP_RESPONSE_STATUS_CODE);

    private static final AttributeKey<Boolean> CANCELLED = AttributeKey.booleanKey(TracingConstants.CANCELLED);

    private InMemorySpanExporter spanExporter;

    private SdkTracerProvider tracerProvider;

    @BeforeEach
    public void setUp() {
        this.spanExporter = InMemorySpanExporter.create();
        this.tracerProvider = SdkTracerProvider.builder()
                .addSpanProcessor(SimpleSpanProcessor.create(spanExporter))
                .setSampler(Sampler.alwaysOn())
                .build();
    }

    @AfterEach
    public void tearDown() {
        tracerProvider.close();
    }

    @ParameterizedTest
    @NullAndEmptySource
    @ValueSource(strings = " ")
    public void testSpanNameIsTheRouteWhenTheRequestHasNoHttpMethod(final String httpMethod) {
        ShenyuContext shenyuContext = new ShenyuContext();
        shenyuContext.setHttpMethod(httpMethod);
        ServerWebExchange exchange = exchange(shenyuContext);
        exchange.getAttributes().put(Constants.META_DATA, MetaData.builder().path(ROUTE).build());

        Assertions.assertEquals(ROUTE, SpanAttributesBuilder.spanName(exchange));
    }

    @Test
    public void testSpanNameIsTheDefaultWhenNeitherTheMethodNorARouteIsKnown() {
        ServerWebExchange exchange = exchange(new ShenyuContext());

        Assertions.assertEquals(TracingConstants.DEFAULT_SPAN_NAME, SpanAttributesBuilder.spanName(exchange));
    }

    @ParameterizedTest
    @NullAndEmptySource
    @ValueSource(strings = " ")
    public void testSpanNameIgnoresAMetaDataWithoutAPath(final String path) {
        ServerWebExchange exchange = exchange(contextWithHttpMethod());
        exchange.getAttributes().put(Constants.META_DATA, MetaData.builder().path(path).build());

        Assertions.assertEquals("GET", SpanAttributesBuilder.spanName(exchange));
    }

    @Test
    public void testNoRequestAttributeIsRecordedWithoutAShenyuContext() {
        SpanData span = recorded(traced -> SpanAttributesBuilder.recordRequest(exchange(null), traced));

        Assertions.assertTrue(span.getAttributes().isEmpty());
    }

    @Test
    public void testBlankRequestAttributesAreNotRecorded() {
        ShenyuContext shenyuContext = contextWithHttpMethod();
        shenyuContext.setRpcType(" ");
        shenyuContext.setModule("");
        ServerWebExchange exchange = exchange(shenyuContext);
        exchange.getAttributes().put(Constants.META_DATA, MetaData.builder().path("").build());

        SpanData span = recorded(traced -> SpanAttributesBuilder.recordRequest(exchange, traced));

        Assertions.assertEquals(Set.of(REQUEST_METHOD), span.getAttributes().asMap().keySet());
        Assertions.assertEquals("GET", span.getAttributes().get(REQUEST_METHOD));
    }

    @Test
    public void testNoOutcomeAttributeIsRecordedWhileNothingIsKnown() {
        SpanData span = recorded(traced -> SpanAttributesBuilder.recordOutcome(exchange(null), traced, null, SignalType.ON_COMPLETE));

        Assertions.assertTrue(span.getAttributes().isEmpty());
        Assertions.assertEquals(StatusCode.UNSET, span.getStatus().getStatusCode());
    }

    @Test
    public void testContextPathIsReadFromTheShenyuContextWhenTheAttributeIsNotAString() {
        ShenyuContext shenyuContext = contextWithHttpMethod();
        shenyuContext.setContextPath("/dubbo");
        ServerWebExchange exchange = exchange(shenyuContext);
        exchange.getAttributes().put(Constants.CONTEXT_PATH, 1);

        SpanData span = outcome(exchange, null);

        Assertions.assertEquals("/dubbo", span.getAttributes().get(CONTEXT_PATH));
    }

    @Test
    public void testNoSelectorIdIsRecordedWhenTheAttributeIsNotAString() {
        ServerWebExchange exchange = exchange(contextWithHttpMethod());
        exchange.getAttributes().put(Constants.DIVIDE_SELECTOR_ID, 1);

        SpanData span = outcome(exchange, null);

        Assertions.assertNull(span.getAttributes().get(SELECTOR_ID));
    }

    @Test
    public void testNoUpstreamHostIsRecordedForAUriWithoutAHost() {
        ServerWebExchange exchange = exchange(contextWithHttpMethod());
        exchange.getAttributes().put(Constants.HTTP_URI, URI.create("/order/1"));

        SpanData span = outcome(exchange, null);

        Assertions.assertNull(span.getAttributes().get(UPSTREAM_HOST));
    }

    @Test
    public void testTheStatusIsReadFromTheLastInspectedCauseButNotFromADeeperOne() {
        ResponseStatusException status = new ResponseStatusException(HttpStatus.PAYLOAD_TOO_LARGE, "too large");

        SpanData withinLimit = outcome(exchange(null), wrapped(status, CAUSE_CHAIN_LIMIT - 1));
        SpanData beyondLimit = outcome(exchange(null), wrapped(status, CAUSE_CHAIN_LIMIT));

        // the client error of the wrapped status is no error span ...
        Assertions.assertEquals(Long.valueOf(413L), withinLimit.getAttributes().get(STATUS_CODE));
        Assertions.assertEquals(StatusCode.UNSET, withinLimit.getStatus().getStatusCode());
        // ... while the same status one cause deeper is not read
        Assertions.assertNull(beyondLimit.getAttributes().get(STATUS_CODE));
        Assertions.assertEquals(StatusCode.ERROR, beyondLimit.getStatus().getStatusCode());
        Assertions.assertEquals("RuntimeException", beyondLimit.getAttributes().get(ERROR_TYPE));
    }

    @Test
    public void testATimeoutIsRecognizedInTheLastInspectedCauseButNotInADeeperOne() {
        TimeoutException timeout = new TimeoutException("read timeout");

        SpanData withinLimit = outcome(exchange(null), wrapped(timeout, CAUSE_CHAIN_LIMIT - 1));
        SpanData beyondLimit = outcome(exchange(null), wrapped(timeout, CAUSE_CHAIN_LIMIT));

        Assertions.assertEquals(TracingConstants.ERROR_TYPE_TIMEOUT, withinLimit.getAttributes().get(ERROR_TYPE));
        Assertions.assertEquals("RuntimeException", beyondLimit.getAttributes().get(ERROR_TYPE));
    }

    @Test
    public void testATimeoutStaysAnErrorWhenTheGatewayReportsItWithAClientError() {
        // the rate limiter refuses the request with 429 while the cause says the upstream timed out
        Throwable failure = new ResponseStatusException(HttpStatus.TOO_MANY_REQUESTS, "refused", new TimeoutException("read timeout"));

        SpanData span = outcome(exchange(null), failure);

        Assertions.assertEquals(Long.valueOf(429L), span.getAttributes().get(STATUS_CODE));
        Assertions.assertEquals(StatusCode.ERROR, span.getStatus().getStatusCode());
        Assertions.assertEquals(TracingConstants.ERROR_TYPE_TIMEOUT, span.getAttributes().get(ERROR_TYPE));
    }

    @ParameterizedTest
    @ValueSource(ints = {408, 504})
    public void testATimeoutStatusIsAnErrorSpanEvenWhenTheFailureIsNotATimeout(final int code) {
        // a retry gives up with 408 without a timeout exception in the chain of causes
        Throwable failure = new ResponseStatusException(HttpStatusCode.valueOf(code), "gave up");

        SpanData span = outcome(exchange(null), failure);

        Assertions.assertEquals(TracingConstants.ERROR_TYPE_TIMEOUT, span.getAttributes().get(ERROR_TYPE));
        Assertions.assertEquals(StatusCode.ERROR, span.getStatus().getStatusCode());
    }

    @ParameterizedTest
    @CsvSource({"302, false", "399, false", "400, true", "499, true", "500, false"})
    public void testAFailureIsNoErrorSpanOnlyForAStatusCodeFrom400To499(final int code, final boolean clientError) {
        Throwable failure = new ResponseStatusException(HttpStatusCode.valueOf(code), "failed");

        SpanData span = outcome(exchange(null), failure);

        Assertions.assertEquals(Long.valueOf(code), span.getAttributes().get(STATUS_CODE));
        Assertions.assertEquals(clientError ? StatusCode.UNSET : StatusCode.ERROR, span.getStatus().getStatusCode());
        if (clientError) {
            // the type of a client error stays in the exception event of the span
            Assertions.assertNull(span.getAttributes().get(ERROR_TYPE));
        } else {
            Assertions.assertEquals("ResponseStatusException", span.getAttributes().get(ERROR_TYPE));
        }
    }

    @Test
    public void testTheResponseStatusIsRecordedWhenTheFailureCarriesNoStatus() {
        ServerWebExchange exchange = exchange(contextWithHttpMethod());
        exchange.getResponse().setStatusCode(HttpStatus.SERVICE_UNAVAILABLE);

        SpanData span = outcome(exchange, new IllegalStateException("upstream failed"));

        Assertions.assertEquals(Long.valueOf(503L), span.getAttributes().get(STATUS_CODE));
        Assertions.assertEquals("IllegalStateException", span.getAttributes().get(ERROR_TYPE));
        Assertions.assertEquals(StatusCode.ERROR, span.getStatus().getStatusCode());
    }

    @Test
    public void testACancellationIsRecordedWithoutTurningIntoAnErrorSpan() {
        ServerWebExchange exchange = exchange(contextWithHttpMethod());
        exchange.getResponse().setStatusCode(HttpStatus.SERVICE_UNAVAILABLE);

        SpanData span = outcome(exchange, null, SignalType.CANCEL);

        Assertions.assertEquals(Boolean.TRUE, span.getAttributes().get(CANCELLED));
        Assertions.assertEquals(StatusCode.UNSET, span.getStatus().getStatusCode());
        Assertions.assertNull(span.getAttributes().get(ERROR_TYPE));
    }

    @Test
    public void testATimeoutIsRecognizedByTheNameOfAWrappedException() {
        // the name of the exception type is matched without regard to its case
        Throwable failure = new RuntimeException("the plugin failed", new GatewayTimeOutException());

        SpanData span = outcome(exchange(null), failure);

        Assertions.assertEquals(TracingConstants.ERROR_TYPE_TIMEOUT, span.getAttributes().get(ERROR_TYPE));
        Assertions.assertEquals(StatusCode.ERROR, span.getStatus().getStatusCode());
    }

    @Test
    public void testATimeoutIsRecognizedByTheTypeOfAWrappedException() {
        // the name of this type does not tell the timeout apart, only its base type does
        Throwable failure = new RuntimeException("the plugin failed", new UpstreamTimedOutException());

        SpanData span = outcome(exchange(null), failure);

        Assertions.assertEquals(TracingConstants.ERROR_TYPE_TIMEOUT, span.getAttributes().get(ERROR_TYPE));
        Assertions.assertEquals(StatusCode.ERROR, span.getStatus().getStatusCode());
    }

    private SpanData outcome(final ServerWebExchange exchange, final Throwable failure) {
        return outcome(exchange, failure, SignalType.ON_COMPLETE);
    }

    // records the outcome of the exchange on a span of its own and returns what the span holds
    private SpanData outcome(final ServerWebExchange exchange, final Throwable failure, final SignalType signalType) {
        return recorded(traced -> SpanAttributesBuilder.recordOutcome(exchange, traced, failure, signalType));
    }

    private SpanData recorded(final Consumer<Span> recording) {
        int spansBefore = spanExporter.getFinishedSpanItems().size();
        Span span = tracerProvider.get(TracingConstants.INSTRUMENTATION_NAME).spanBuilder("test").startSpan();
        recording.accept(span);
        span.end();
        List<SpanData> spans = spanExporter.getFinishedSpanItems();
        // every recording owns exactly one span of its own
        Assertions.assertEquals(spansBefore + 1, spans.size());
        return spans.get(spans.size() - 1);
    }

    private static Throwable wrapped(final Throwable cause, final int times) {
        Throwable failure = cause;
        for (int index = 0; index < times; index++) {
            failure = new RuntimeException("wrapped", failure);
        }
        return failure;
    }

    private static ShenyuContext contextWithHttpMethod() {
        ShenyuContext shenyuContext = new ShenyuContext();
        shenyuContext.setHttpMethod("GET");
        shenyuContext.setPath("/order");
        return shenyuContext;
    }

    private static MockServerWebExchange exchange(final ShenyuContext shenyuContext) {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("http://localhost/order").build());
        if (Objects.nonNull(shenyuContext)) {
            exchange.getAttributes().put(Constants.CONTEXT, shenyuContext);
        }
        return exchange;
    }

    /**
     * A timeout exception of a protocol plugin, which does not extend {@link TimeoutException}.
     */
    private static final class GatewayTimeOutException extends RuntimeException {

        private static final long serialVersionUID = -6123954847415409614L;
    }

    /**
     * A timeout of an upstream call which only its base type tells apart from another failure.
     */
    private static final class UpstreamTimedOutException extends TimeoutException {

        private static final long serialVersionUID = 3965625712847418613L;
    }
}
