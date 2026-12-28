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

import io.netty.buffer.Unpooled;
import io.netty.handler.codec.http.HttpMethod;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.springframework.http.HttpHeaders;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.netty.http.client.HttpClient;

import java.util.Map;
import java.util.Objects;

/**
 * Sends AI requests directly through the gateway's pooled Reactor Netty client.
 */
public final class NettyAiProxyTransport extends AbstractAiProxyTransport {

    private final HttpClient client;

    private final HttpClient streamingClient;

    /**
     * Create a transport using externally managed connections.
     *
     * @param client pooled client
     * @param properties transport budgets
     */
    public NettyAiProxyTransport(final HttpClient client, final AiProxyTransportProperties properties) {
        super(properties, true);
        this.client = Objects.requireNonNull(client);
        this.streamingClient = client.disableRetry(true).followRedirect(false).compress(false)
                .headers(headers -> headers.remove("traceparent").remove("tracestate").remove("baggage"));
    }

    @Override
    Mono<AiUpstreamResponse> send(final AiUpstreamRequest request, final Map<String, String> trace, final Flux<byte[]> upload) {
        final boolean streaming = Objects.nonNull(upload);
        final HttpClient.RequestSender sender = (streaming ? streamingClient : client)
                .headers(headers -> {
                    request.getHeaders().forEach(headers::set);
                    if (!streaming) {
                        headers.remove("traceparent").remove("tracestate").remove("baggage");
                        trace.forEach(headers::set);
                    }
                })
                .request(HttpMethod.valueOf(request.getMethod()))
                .uri(request.getUri());
        final HttpClient.ResponseReceiver<?> receiver;
        if (streaming) {
            receiver = sender.send((ignored, outbound) -> outbound.send(upload.map(Unpooled::wrappedBuffer), buffer -> true));
        } else {
            final byte[] body = request.getBody();
            receiver = Objects.isNull(body) || body.length == 0 ? sender : sender.send(Mono.fromSupplier(() -> Unpooled.wrappedBuffer(body)));
        }
        // Keep the inbound subscription alive after headers. The engine consumes or cancels it.
        return receiver.responseConnection((upstream, connection) -> {
            final HttpHeaders headers = new HttpHeaders();
            upstream.responseHeaders().forEach(entry -> headers.add(entry.getKey(), entry.getValue()));
            return response(upstream.status().code(), headers, connection.inbound().receive().asByteArray());
        }).next();
    }
}
