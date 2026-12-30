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

import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.http.HttpMethod;
import org.springframework.web.reactive.function.client.WebClient;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.util.Map;
import java.util.Objects;

/**
 * Compatibility transport for applications supplying their own Spring WebClient.
 */
public final class WebClientAiProxyTransport extends AbstractAiProxyTransport {

    private static final int HTTP_ERROR_STATUS_THRESHOLD = 400;

    private final WebClient webClient;

    private final WebClient streamingClient;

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
        super(properties, Objects.nonNull(streamingClient));
        this.webClient = withoutDefaultTrace(Objects.requireNonNull(webClient, "webClient must not be null"));
        this.streamingClient = Objects.isNull(streamingClient) ? null : withoutDefaultTrace(streamingClient);
    }

    @Override
    Mono<AiUpstreamResponse> send(final AiUpstreamRequest request, final Map<String, String> trace, final Flux<byte[]> upload) {
        if (Objects.nonNull(upload)) {
            return exchange(prepare(streamingClient, request).body((output, ignored) -> output.writeAndFlushWith(upload.map(bytes ->
                    Mono.fromSupplier(() -> output.bufferFactory().wrap(bytes)).doOnDiscard(DataBuffer.class, DataBufferUtils::release)))));
        }
        final WebClient.RequestBodySpec spec = prepare(webClient, request).headers(headers -> {
            headers.remove("traceparent");
            headers.remove("tracestate");
            headers.remove("baggage");
            trace.forEach(headers::set);
        });
        return exchange(Objects.nonNull(request.getBody()) && request.getBody().length > 0 ? spec.bodyValue(request.getBody()) : spec);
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
                .flatMap(entity -> response(entity.getStatusCode().value(), entity.getHeaders(),
                        Objects.requireNonNull(entity.getBody()).map(buffer -> {
                            try {
                                final byte[] result = new byte[buffer.readableByteCount()];
                                buffer.read(result);
                                return result;
                            } finally {
                                DataBufferUtils.release(buffer);
                            }
                        }).doOnDiscard(DataBuffer.class, DataBufferUtils::release)));
    }
}
