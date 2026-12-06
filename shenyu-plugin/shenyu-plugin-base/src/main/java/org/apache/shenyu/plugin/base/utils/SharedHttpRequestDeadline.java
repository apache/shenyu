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
import org.apache.shenyu.plugin.base.circuitbreaker.ShenyuLocalRejectException;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;

import java.time.Duration;
import java.util.Objects;
import java.util.concurrent.TimeUnit;

/**
 * Time available to an opted-in Divide request from gateway admission.
 */
public final class SharedHttpRequestDeadline {

    public static final String ATTRIBUTE = SharedHttpRequestDeadline.class.getName();

    private final long expiresAt;

    private final Sinks.Empty<Void> streamingHeaders = Sinks.empty();

    public SharedHttpRequestDeadline(final ServerWebExchange exchange, final long millis) {
        Long admittedAt = exchange.getAttribute(Constants.CHAIN_START_TIME);
        long start = Objects.nonNull(admittedAt) ? admittedAt : System.nanoTime();
        expiresAt = start + TimeUnit.MILLISECONDS.toNanos(millis);
    }

    /**
     * Test the deadline immediately before subscribing another upstream attempt.
     * @return true if the request has exhausted its gateway budget
     */
    public boolean expired() {
        return remainingNanos() <= 0;
    }

    /**
     * Enforce the deadline through a finite response or the final headers of a streamed response.
     * @param request the matched Divide chain
     * @return the guarded chain
     */
    public Mono<Void> limit(final Mono<Void> request) {
        return Mono.defer(() -> {
            Duration remaining = remaining();
            if (remaining.isZero()) {
                return Mono.error(new Expired());
            }
            Mono<Void> timeout = streamingHeaders.asMono()
                    .timeout(remaining, Mono.error(Expired::new)).then(Mono.never());
            return Mono.firstWithSignal(timeout, request);
        });
    }

    /**
     * Select the body policy after the HTTP client accepts the response that it will forward.
     * @param contentType the accepted upstream Content-Type
     */
    public void acceptedHeaders(final MediaType contentType) {
        if (expired()) {
            throw new Expired();
        }
        if (Objects.nonNull(contentType) && contentType.isConcrete() && MediaTypeUtils.isStreamingResponse(contentType)) {
            streamingHeaders.tryEmitEmpty();
        }
    }

    /**
     * Time left for an external operation in this request.
     * @return remaining monotonic duration, or zero after expiry
     */
    public Duration remaining() {
        return Duration.ofNanos(Math.max(0, remainingNanos()));
    }

    private long remainingNanos() {
        return expiresAt - System.nanoTime();
    }

    /**
     * Gateway budget expiry even when the upstream's own attempt limit has time remaining.
     */
    public static final class Expired extends ShenyuLocalRejectException {

        public Expired() {
            super(HttpStatus.GATEWAY_TIMEOUT, "Shared HTTP request deadline exceeded");
        }
    }
}
