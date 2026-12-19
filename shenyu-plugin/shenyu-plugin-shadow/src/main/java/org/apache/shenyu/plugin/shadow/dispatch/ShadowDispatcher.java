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

package org.apache.shenyu.plugin.shadow.dispatch;

import org.apache.shenyu.common.dto.convert.rule.ShadowHandle;
import org.apache.shenyu.plugin.shadow.capture.ShadowBodyCapture;
import org.apache.shenyu.plugin.shadow.compare.ShadowComparator;
import org.apache.shenyu.plugin.shadow.compare.ShadowComparison;
import org.apache.shenyu.plugin.shadow.compare.ShadowObservation;
import org.apache.shenyu.plugin.shadow.report.ShadowReporter;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpMethod;
import org.springframework.web.reactive.function.client.ClientResponse;
import org.springframework.web.reactive.function.client.WebClient;
import reactor.core.Disposable;
import reactor.core.publisher.Flux;
import reactor.core.publisher.FluxSink;
import reactor.core.publisher.Mono;

import java.time.Duration;
import java.util.Objects;
import java.util.concurrent.Semaphore;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Bounded asynchronous shadow dispatcher for one rule.
 *
 * <p>Work is accepted only while the rule's queue has room; a full queue drops
 * the sample instead of growing memory or applying backpressure to the primary
 * request. Every attempt is bounded by the rule's timeout, and its result is
 * compared and reported without touching the primary response.</p>
 */
public final class ShadowDispatcher implements AutoCloseable {

    private static final Logger LOG = LoggerFactory.getLogger(ShadowDispatcher.class);

    private static final int MIN_CAPACITY = 1;

    private static final byte[] EMPTY = new byte[0];

    private final WebClient webClient;

    private final ShadowHandle handle;

    private final String ruleKey;

    private final ShadowReporter reporter;

    private final FluxSink<ShadowCall> sink;

    private final Semaphore capacity;

    private final Disposable subscription;

    public ShadowDispatcher(final WebClient webClient, final ShadowHandle handle, final String ruleKey,
                            final ShadowReporter reporter) {
        this.webClient = Objects.requireNonNull(webClient);
        this.handle = Objects.requireNonNull(handle);
        this.ruleKey = Objects.requireNonNull(ruleKey);
        this.reporter = Objects.requireNonNull(reporter);
        int concurrency = Math.max(handle.getMaxConcurrent(), MIN_CAPACITY);
        // ShadowHandle keeps one waiting slot even when queueCapacity is zero.
        long limit = (long) concurrency + Math.max(handle.getQueueCapacity(), MIN_CAPACITY);
        this.capacity = new Semaphore((int) Math.min(limit, Integer.MAX_VALUE));
        AtomicReference<FluxSink<ShadowCall>> emitter = new AtomicReference<>();
        this.subscription = Flux.<ShadowCall>create(emitter::set)
                // Release before flatMap starts queued work. Closing discards this dispatcher and its private permits.
                .flatMap(call -> mirror(call).doOnTerminate(capacity::release), concurrency)
                .subscribe(ignored -> { }, error -> LOG.warn("shadow dispatcher terminated", error));
        this.sink = Objects.requireNonNull(emitter.get());
    }

    /**
     * Offer one shadow call without blocking the caller.
     *
     * @param task the shadow request
     * @param primary the primary response observation
     * @return true when the call was queued, false when the queue is full
     */
    public boolean dispatch(final ShadowTask task, final ShadowObservation primary) {
        // Concurrent Netty workers can submit even while another worker is starting a call.
        ShadowCall call = new ShadowCall(task, primary);
        if (sink.isCancelled() || !capacity.tryAcquire()) {
            return false;
        }
        sink.next(call);
        return true;
    }

    @Override
    public void close() {
        subscription.dispose();
    }

    private Mono<Void> mirror(final ShadowCall call) {
        ShadowTask task = call.getTask();
        long start = System.nanoTime();
        // Build the request lazily: a value that cannot be turned into a request
        // (for example an unsupported method) must fail this attempt only, never
        // terminate the dispatcher subscription for the whole rule.
        return Mono.defer(() -> {
            WebClient.RequestBodySpec spec = webClient.method(HttpMethod.valueOf(task.getMethod()))
                    .uri(task.getUri())
                    .headers(headers -> headers.addAll(task.getHeaders()));
            WebClient.RequestHeadersSpec<?> request = task.getBody().length == 0
                    ? spec : spec.bodyValue(task.getBody());
            return request.exchangeToMono(response -> observe(response, call, start));
        })
                .timeout(Duration.ofMillis(task.getTimeoutMillis()))
                .onErrorResume(error -> {
                    reportFailure(call, error, start);
                    return Mono.empty();
                })
                .then();
    }

    private Mono<Void> observe(final ClientResponse response, final ShadowCall call, final long start) {
        HttpHeaders headers = response.headers().asHttpHeaders();
        int status = response.statusCode().value();
        ShadowBodyCapture capture = new ShadowBodyCapture(handle.getMaxResponseBodyBytes());
        return consume(response, capture).then(Mono.fromRunnable(() -> report(call, status, headers, capture, start)));
    }

    /**
     * Copy one shadow response body into the capture and release every buffer.
     *
     * <p>{@code bodyToFlux(DataBuffer.class)} hands buffer ownership to the
     * caller, so the copy must release each one or the pooled direct memory
     * leaks once per sampled response. The client decodes compressed responses,
     * so this bound applies to the decoded bytes; once the copy is truncated the
     * remaining response is cancelled instead of being drained. Cancelling a
     * partially read response closes its connection, so a truncated sample is
     * not reused for keep-alive.</p>
     */
    static Mono<Void> consume(final ClientResponse response, final ShadowBodyCapture capture) {
        return response.bodyToFlux(DataBuffer.class)
                .doOnNext(buffer -> {
                    try {
                        capture.append(buffer);
                    } finally {
                        DataBufferUtils.release(buffer);
                    }
                })
                .takeWhile(buffer -> !capture.isTruncated())
                .then();
    }

    private void report(final ShadowCall call, final int status, final HttpHeaders headers,
                        final ShadowBodyCapture capture, final long start) {
        ShadowObservation shadow = new ShadowObservation(status, headers, capture.bytes(), capture.isTruncated(),
                System.nanoTime() - start);
        reporter.report(ruleKey, ShadowComparator.compare(handle, call.getPrimary(), shadow), call.getPrimary(), shadow);
    }

    private void reportFailure(final ShadowCall call, final Throwable error, final long start) {
        ShadowObservation shadow = new ShadowObservation(-1, new HttpHeaders(), EMPTY, false,
                System.nanoTime() - start);
        reporter.report(ruleKey, ShadowComparison.failed(error.getClass().getSimpleName()), call.getPrimary(), shadow);
    }
}
