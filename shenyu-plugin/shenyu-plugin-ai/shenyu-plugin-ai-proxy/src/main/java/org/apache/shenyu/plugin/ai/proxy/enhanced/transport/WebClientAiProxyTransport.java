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

import io.netty.channel.ConnectTimeoutException;
import io.netty.handler.codec.DecoderException;
import io.netty.handler.timeout.ReadTimeoutException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyBodies;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpMethod;
import org.springframework.util.ClassUtils;
import org.springframework.web.reactive.function.client.WebClient;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Operators;
import reactor.core.publisher.Sinks;
import reactor.netty.http.client.PrematureCloseException;

import javax.net.ssl.SSLException;
import java.io.IOException;
import java.net.URI;
import java.net.UnknownHostException;
import java.time.Duration;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicLong;
import java.util.regex.Pattern;

/**
 * AI transport implemented with Spring WebClient.
 */
public final class WebClientAiProxyTransport implements AiProxyTransport {

    private static final String POOL_ACQUIRE_TIMEOUT_EXCEPTION_NAME =
            "reactor.netty.internal.shaded.reactor.pool.PoolAcquireTimeoutException";

    private static final int HTTP_ERROR_STATUS_THRESHOLD = 400;

    /**
     * A method this transport can send is an HTTP token, so a method carrying a space or a
     * control character is refused before the attempt is registered.
     */
    private static final Pattern HTTP_METHOD_TOKEN = Pattern.compile("[A-Za-z0-9!#$%&'*+.^_`|~-]+");

    /**
     * The destination schemes this transport can send. A request to another scheme is
     * refused before the attempt is registered.
     */
    private static final Set<String> SUPPORTED_SCHEMES = Set.of("http", "https");

    /**
     * The highest port a destination may name. A port above it cannot be connected to.
     */
    private static final int MAX_PORT = 65535;

    private static final boolean OTEL_AVAILABLE = ClassUtils.isPresent(
            "io.opentelemetry.api.trace.Span", WebClientAiProxyTransport.class.getClassLoader());

    private final WebClient webClient;

    private final WebClient streamingClient;

    private final Duration responseHeaderTimeout;

    private final Duration streamingIdleTimeout;

    private final Duration totalStreamDuration;

    private final long maxRequestBytes;

    private final long maxResponseBytes;

    /**
     * Create a WebClient transport.
     *
     * @param webClient web client
     */
    public WebClientAiProxyTransport(final WebClient webClient) {
        this(webClient, new AiProxyTransportProperties());
    }

    /**
     * Create a WebClient transport.
     *
     * @param webClient web client
     * @param properties transport properties
     */
    public WebClientAiProxyTransport(final WebClient webClient, final AiProxyTransportProperties properties) {
        this(webClient, properties, null);
    }

    /**
     * Configure a transport with a client suitable for caller-provided credentials and one-shot bodies.
     *
     * @param webClient buffered-request client
     * @param properties transport budgets
     * @param streamingClient dedicated client configuration with redirects, automatic retries and decompression disabled
     */
    public WebClientAiProxyTransport(final WebClient webClient, final AiProxyTransportProperties properties, final WebClient streamingClient) {
        this.webClient = withoutDefaultTrace(Objects.requireNonNull(webClient, "webClient must not be null"));
        this.streamingClient = Objects.isNull(streamingClient) ? null : withoutDefaultTrace(streamingClient);
        Objects.requireNonNull(properties, "properties must not be null");
        this.responseHeaderTimeout = AiProxyTransportProperties.requirePositive(
                properties.getResponseHeaderTimeout(), "responseHeaderTimeout");
        this.streamingIdleTimeout = AiProxyTransportProperties.requirePositive(
                properties.getStreamingIdleTimeout(), "streamingIdleTimeout");
        this.totalStreamDuration = AiProxyTransportProperties.requirePositive(
                properties.getTotalStreamDuration(), "totalStreamDuration");
        this.maxRequestBytes = AiProxyTransportProperties.requireNonNegative(
                properties.getMaxRequestBytes(), "maxRequestBytes");
        this.maxResponseBytes = AiProxyTransportProperties.requireNonNegative(
                properties.getMaxResponseBytes(), "maxResponseBytes");
    }

    @Override
    public void precheck(final AiUpstreamRequest request) {
        verifyRequestPresent(request);
        // Preserve the 413 when the method or destination is also invalid.
        if (exceedsMaxRequestBytes(request)) {
            throw requestTooLarge();
        }
        verifySendable(request);
    }

    private static void verifyRequestPresent(final AiUpstreamRequest request) {
        if (Objects.isNull(request)) {
            throw new AiProxyException(AiProxyException.Kind.LOCAL_REQUEST_REJECTION, "AI upstream request must not be null", null);
        }
    }

    /**
     * Verify that the request can be sent as declared.
     *
     * <p>A method or a destination this transport cannot send is knowable without
     * contacting the upstream, so it is refused here rather than after the attempt has
     * been registered. The same check guards every path that sends a request, so a
     * request cannot be sent through one path and refused through another.</p>
     *
     * <p>A refusal of the request itself keeps the status the gateway reported for it
     * before the refusal became knowable, and a refusal of the destination keeps the
     * status the gateway reported for that destination. The two differ because the
     * gateway could not build a request at all in the first case, and could not reach
     * the destination in the second.</p>
     *
     * @param request the request to send
     */
    private static void verifySendable(final AiUpstreamRequest request) {
        verifyMethod(request.getMethod());
        verifyUri(request.getUri());
    }

    /**
     * Verify that the request declares a method this transport can send.
     *
     * <p>A method the transport cannot send is refused here, before the attempt is
     * registered, because it is knowable without contacting the upstream. An HTTP method
     * is a token, so a method carrying a space or a control character cannot form a
     * request line and is refused. A method that is a valid token but unknown to the
     * upstream is still sent: the upstream answers such a method, and that answer is an
     * upstream fact rather than a local refusal.</p>
     *
     * <p>A request that declares no method at all is a request the gateway could not
     * build, and keeps the internal error status the gateway reported for such a request.
     * A method that is present but unusable is a malformed address the gateway had to
     * send, and keeps the bad gateway status the gateway reported for a destination it
     * could not reach.</p>
     *
     * @param method the declared HTTP method
     */
    private static void verifyMethod(final String method) {
        if (Objects.isNull(method)) {
            throw new AiProxyException(AiProxyException.Kind.LOCAL_REQUEST_REJECTION, "AI upstream request must declare an HTTP method", null);
        }
        if (method.isBlank() || !HTTP_METHOD_TOKEN.matcher(method).matches()) {
            throw new AiProxyException(AiProxyException.Kind.LOCAL_DESTINATION_REJECTION, "AI upstream request declares an unknown HTTP method", null);
        }
    }

    /**
     * Verify that the request declares a destination this transport can send.
     *
     * <p>A destination without a host, with a scheme this transport does not speak or
     * with a port outside the transport port range is refused here, because it is
     * knowable without contacting the upstream.</p>
     *
     * @param uri the declared destination
     */
    private static void verifyUri(final URI uri) {
        if (Objects.isNull(uri) || !uri.isAbsolute()) {
            throw new AiProxyException(AiProxyException.Kind.LOCAL_DESTINATION_REJECTION, "AI upstream request must declare an absolute destination", null);
        }
        if (Objects.isNull(uri.getHost()) || uri.getHost().isBlank()) {
            throw new AiProxyException(AiProxyException.Kind.LOCAL_DESTINATION_REJECTION, "AI upstream request must declare a destination host", null);
        }
        if (!SUPPORTED_SCHEMES.contains(Objects.toString(uri.getScheme(), "").toLowerCase(Locale.ROOT))) {
            throw new AiProxyException(AiProxyException.Kind.LOCAL_DESTINATION_REJECTION, "AI upstream request must declare an HTTP destination", null);
        }
        verifyPort(uri.getPort());
    }

    /**
     * Verify that the destination names a port the transport can connect to.
     *
     * <p>A port outside the port range is refused here, because the connection would fail
     * before the request reached the upstream. A port the transport can connect to but
     * nothing listens on is a connection failure that happens after the attempt started,
     * and it stays an attempt.</p>
     *
     * @param port the declared port, or a negative value when the destination names none
     */
    private static void verifyPort(final int port) {
        if (port < 0) {
            return;
        }
        if (port == 0 || port > MAX_PORT) {
            throw new AiProxyException(AiProxyException.Kind.LOCAL_DESTINATION_REJECTION, "AI upstream request must declare a reachable destination port", null);
        }
    }

    @Override
    public Mono<AiUpstreamResponse> execute(final AiUpstreamRequest request) {
        return Mono.deferContextual(context -> {
            // Keep the same rejection order, with errors delivered through the publisher.
            precheck(request);
            final Map<String, String> trace = OTEL_AVAILABLE ? AiOutboundTraceContext.headers(context) : Map.of();
            final WebClient.RequestBodySpec spec = prepare(webClient, request).headers(headers -> {
                headers.remove("traceparent");
                headers.remove("tracestate");
                headers.remove("baggage");
                trace.forEach(headers::set);
            });
            return exchange(Objects.nonNull(request.getBody()) && request.getBody().length > 0 ? spec.bodyValue(request.getBody()) : spec)
                    .onErrorMap(error -> !(error instanceof AiTransportException),
                            error -> toTransportException("AI upstream exchange failed", error, false));
        });
    }

    @Override
    public Mono<AiUpstreamResponse> prepareStreaming(final AiUpstreamRequest request, final Flux<DataBuffer> body) {
        if (Objects.isNull(streamingClient)) {
            return AiProxyTransport.super.prepareStreaming(request, body);
        }
        verifyRequestPresent(request);
        // Check the declared length before the attempt is registered, and before the method
        // and the destination, so that a request that is both too large and unsendable keeps
        // the size status the gateway reported for it.
        // Failures detected after subscription are reported on the upload publisher.
        final long limit = maxRequestBytes > 0 ? Math.min(AiProxyBodies.MAX_BODY_BYTES, maxRequestBytes) : AiProxyBodies.MAX_BODY_BYTES;
        final HttpHeaders headers = new HttpHeaders();
        request.getHeaders().forEach(headers::put);
        final long length = uploadLength(headers);
        if (length > limit) {
            throw requestTooLarge();
        }
        verifySendable(request);
        final AtomicBoolean sent = new AtomicBoolean();
        return Mono.defer(() -> {
            if (!sent.compareAndSet(false, true)) {
                return Mono.error(new IllegalStateException("AI passthrough requests cannot be replayed"));
            }
            final Sinks.Empty<Void> uploadRejection = Sinks.empty();
            final Flux<byte[]> upload = uploadChunks(body, limit, length)
                    .doOnError(AiTransportException.class, uploadRejection::tryEmitError)
                    .doOnError(AiProxyException.class, uploadRejection::tryEmitError);
            final WebClient.RequestBodySpec spec = prepare(streamingClient, request);
            // The connector may expose response headers before it observes a request write error.
            // Keep local validation errors visible until the downstream response body terminates.
            return exchange(spec.body((output, ignored) -> output.writeAndFlushWith(upload.map(bytes ->
                    Mono.fromSupplier(() -> output.bufferFactory().wrap(bytes)).doOnDiscard(DataBuffer.class, DataBufferUtils::release)))))
                    .takeUntilOther(uploadRejection.asMono())
                    .map(response -> new AiUpstreamResponse(response.getStatusCode(), response.getHeaders(), response.getBody().takeUntilOther(uploadRejection.asMono())))
                    .onErrorMap(error -> !(error instanceof AiTransportException) && !(error instanceof AiProxyException), this::uploadFailure);
        });
    }

    private static WebClient withoutDefaultTrace(final WebClient client) {
        return client.mutate().defaultHeaders(headers -> {
            headers.remove("traceparent");
            headers.remove("tracestate");
            headers.remove("baggage");
        }).build();
    }

    private WebClient.RequestBodySpec prepare(final WebClient client, final AiUpstreamRequest request) {
        return client.method(HttpMethod.valueOf(request.getMethod()))
                .uri(request.getUri())
                .headers(headers -> request.getHeaders().forEach(headers::put));
    }

    private Mono<AiUpstreamResponse> exchange(final WebClient.RequestHeadersSpec<?> headersSpec) {
        return headersSpec
                .retrieve()
                .onRawStatus(status -> status >= HTTP_ERROR_STATUS_THRESHOLD, response -> Mono.empty())
                .toEntityFlux(DataBuffer.class)
                .timeout(
                        responseHeaderTimeout,
                        timeoutFailure(
                                AiTransportException.Kind.RESPONSE_HEADER_TIMEOUT,
                                "AI upstream response headers timed out"))
                .flatMap(entity -> {
                    final Flux<DataBuffer> rawBody = Objects.requireNonNull(entity.getBody());
                    if (exceedsMaxResponseBytes(entity.getHeaders())) {
                        return rawBody.take(0, false).then(Mono.error(responseTooLarge()));
                    }

                    final Flux<DataBuffer> dataBuffers = enforceTotalStreamDuration(enforceStreamingIdleTimeout(rawBody));
                    final Flux<byte[]> bytes = dataBuffers
                            .map(buffer -> {
                                try {
                                    final byte[] result = new byte[buffer.readableByteCount()];
                                    buffer.read(result);
                                    return result;
                                } finally {
                                    DataBufferUtils.release(buffer);
                                }
                            })
                            .doOnDiscard(DataBuffer.class, DataBufferUtils::release)
                            .onErrorMap(error -> !(error instanceof AiTransportException),
                                    error -> toTransportException("AI upstream body failed", error, true));
                    return Mono.just(new AiUpstreamResponse(
                            entity.getStatusCode().value(),
                            entity.getHeaders(),
                            enforceMaxResponseBytes(bytes)));
                });
    }

    private Throwable uploadFailure(final Throwable failure) {
        for (Throwable cause = failure.getCause(); Objects.nonNull(cause) && cause != cause.getCause(); cause = cause.getCause()) {
            if (cause instanceof AiTransportException || cause instanceof AiProxyException) {
                return cause;
            }
        }
        return toTransportException("AI upstream exchange failed", failure, false);
    }

    private Flux<byte[]> uploadChunks(final Flux<DataBuffer> body, final long limit, final long length) {
        final AtomicBoolean subscribed = new AtomicBoolean();
        final AtomicLong received = new AtomicLong();
        return Flux.defer(() -> {
            if (!subscribed.compareAndSet(false, true)) {
                return Flux.error(new IllegalStateException("AI passthrough uploads cannot be replayed"));
            }
            return body.map(buffer -> {
                try {
                    final int size = buffer.readableByteCount();
                    if (size > limit - received.get()) {
                        throw requestTooLarge();
                    }
                    final long total = received.addAndGet(size);
                    if (length >= 0 && total > length) {
                        throw invalidUploadLength();
                    }
                    final byte[] bytes = new byte[size];
                    buffer.read(bytes);
                    return bytes;
                } finally {
                    DataBufferUtils.release(buffer);
                }
            }).doOnDiscard(DataBuffer.class, DataBufferUtils::release)
                    .concatWith(Mono.defer(() -> length >= 0 && received.get() != length ? Mono.error(invalidUploadLength()) : Mono.empty()));
        });
    }

    private static long uploadLength(final HttpHeaders headers) {
        final List<String> values = headers.get(HttpHeaders.CONTENT_LENGTH);
        if (Objects.isNull(values)) {
            return -1L;
        }
        if (values.size() != 1 || values.get(0).isEmpty() || !values.get(0).chars().allMatch(character -> character >= '0' && character <= '9')) {
            throw invalidUploadLength();
        }
        try {
            return Long.parseLong(values.get(0));
        } catch (NumberFormatException ignored) {
            // A valid decimal beyond the range of long exceeds the upload budget.
            return Long.MAX_VALUE;
        }
    }

    private static AiProxyException invalidUploadLength() {
        return new AiProxyException(AiProxyException.Kind.REQUEST, "Invalid Content-Length for AI passthrough upload", null);
    }

    private static AiTransportException requestTooLarge() {
        return new AiTransportException(AiTransportException.Kind.REQUEST_TOO_LARGE, "AI upstream request exceeded maximum size", null);
    }

    private <T> Mono<T> timeoutFailure(final AiTransportException.Kind kind, final String message) {
        return Mono.defer(() -> Mono.error(new AiTransportException(
                kind,
                message,
                new TimeoutException(message))));
    }

    private Flux<DataBuffer> enforceStreamingIdleTimeout(final Flux<DataBuffer> body) {
        return Flux.defer(() -> {
            final AtomicLong outstandingDemand = new AtomicLong();
            final Sinks.Many<Boolean> demandStarted = Sinks.many().replay().latest();
            // Demand may arrive before Reactor subscribes to the timer for the next chunk.
            final Mono<Long> idleTimer = demandStarted.asFlux()
                    .filter(ignored -> outstandingDemand.get() > 0)
                    .next()
                    .then(Mono.delay(streamingIdleTimeout));
            return body
                    .doOnNext(ignored -> outstandingDemand.updateAndGet(remaining -> remaining == Long.MAX_VALUE ? remaining : remaining - 1))
                    .timeout(idleTimer, ignored -> idleTimer, timeoutFailure(
                            AiTransportException.Kind.STREAM_IDLE_TIMEOUT, "AI upstream response body became idle"))
                    .doOnRequest(requested -> {
                        if (outstandingDemand.getAndAccumulate(requested, Operators::addCap) == 0) {
                            demandStarted.tryEmitNext(Boolean.TRUE);
                        }
                    });
        });
    }

    private Flux<DataBuffer> enforceTotalStreamDuration(final Flux<DataBuffer> body) {
        return Flux.defer(() -> {
            final AtomicBoolean expired = new AtomicBoolean();
            final Mono<Long> deadline = Mono.delay(totalStreamDuration)
                    .doOnNext(ignored -> expired.set(true));
            return body.takeUntilOther(deadline)
                    .concatWith(Flux.defer(() -> expired.get()
                            ? Flux.error(new AiTransportException(
                                    AiTransportException.Kind.STREAM_DURATION_TIMEOUT,
                                    "AI upstream response body exceeded total duration",
                                    new TimeoutException("AI upstream response body exceeded total duration")))
                            : Flux.empty()));
        });
    }

    private AiTransportException toTransportException(final String message, final Throwable failure,
                                                       final boolean responseStarted) {
        return new AiTransportException(classify(failure, responseStarted), message, failure);
    }

    private AiTransportException.Kind classify(final Throwable failure, final boolean responseStarted) {
        if (hasCauseNamed(failure, POOL_ACQUIRE_TIMEOUT_EXCEPTION_NAME)) {
            return AiTransportException.Kind.CONNECTION_POOL_TIMEOUT;
        }
        if (hasCause(failure, ConnectTimeoutException.class)) {
            return AiTransportException.Kind.CONNECT_TIMEOUT;
        }
        if (!responseStarted && hasCause(failure, ReadTimeoutException.class)) {
            return AiTransportException.Kind.RESPONSE_HEADER_TIMEOUT;
        }
        if (hasCause(failure, UnknownHostException.class)) {
            return AiTransportException.Kind.DNS_FAILURE;
        }
        if (hasCause(failure, SSLException.class)) {
            return AiTransportException.Kind.TLS_FAILURE;
        }
        if (hasCause(failure, PrematureCloseException.class)) {
            return AiTransportException.Kind.CONNECTION_RESET;
        }
        if (hasCause(failure, DecoderException.class)) {
            return AiTransportException.Kind.IO_FAILURE;
        }
        if (hasCause(failure, IOException.class)) {
            return AiTransportException.Kind.IO_FAILURE;
        }
        return AiTransportException.Kind.UNKNOWN;
    }

    private boolean hasCauseNamed(final Throwable failure, final String className) {
        Throwable current = failure;
        while (Objects.nonNull(current)) {
            if (className.equals(current.getClass().getName())) {
                return true;
            }
            final Throwable cause = current.getCause();
            if (cause == current) {
                return false;
            }
            current = cause;
        }
        return false;
    }

    private boolean hasCause(final Throwable failure, final Class<? extends Throwable> type) {
        Throwable current = failure;
        while (Objects.nonNull(current)) {
            if (type.isInstance(current)) {
                return true;
            }
            Throwable cause = current.getCause();
            if (cause == current) {
                return false;
            }
            current = cause;
        }
        return false;
    }

    private Flux<byte[]> enforceMaxResponseBytes(final Flux<byte[]> body) {
        if (maxResponseBytes == 0) {
            return body;
        }
        return Flux.defer(() -> {
            final AtomicLong receivedBytes = new AtomicLong();
            return body.handle((bytes, sink) -> {
                final long received = receivedBytes.get();
                if (bytes.length > maxResponseBytes - received) {
                    sink.error(responseTooLarge());
                    return;
                }
                receivedBytes.set(received + bytes.length);
                sink.next(bytes);
            });
        });
    }

    private boolean exceedsMaxRequestBytes(final AiUpstreamRequest request) {
        return maxRequestBytes > 0
                && Objects.nonNull(request.getBody())
                && request.getBody().length > maxRequestBytes;
    }

    private boolean exceedsMaxResponseBytes(
            final HttpHeaders headers) {
        if (maxResponseBytes == 0) {
            return false;
        }

        final long contentLength = headers.getContentLength();
        return contentLength >= 0
                && contentLength > maxResponseBytes;
    }

    private AiTransportException responseTooLarge() {
        return new AiTransportException(
                AiTransportException.Kind.RESPONSE_TOO_LARGE,
                "AI upstream response exceeded maximum size",
                null);
    }
}
