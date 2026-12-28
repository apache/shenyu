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

import com.github.tomakehurst.wiremock.WireMockServer;
import com.github.tomakehurst.wiremock.client.ResponseDefinitionBuilder;
import com.github.tomakehurst.wiremock.common.FileSource;
import com.github.tomakehurst.wiremock.extension.Parameters;
import com.github.tomakehurst.wiremock.extension.ResponseTransformer;
import com.github.tomakehurst.wiremock.http.Request;
import com.github.tomakehurst.wiremock.http.Response;
import org.apache.shenyu.common.dto.convert.rule.ShadowHandle;
import org.apache.shenyu.plugin.shadow.compare.ShadowComparison;
import org.apache.shenyu.plugin.shadow.compare.ShadowObservation;
import org.apache.shenyu.plugin.shadow.compare.ShadowOutcome;
import org.apache.shenyu.plugin.shadow.report.ShadowReporter;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.Timeout;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpMethod;
import org.springframework.http.HttpStatus;
import org.springframework.web.reactive.function.client.ClientResponse;
import org.springframework.web.reactive.function.client.WebClient;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Set;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.stream.Collectors;
import java.util.zip.GZIPOutputStream;

import static com.github.tomakehurst.wiremock.client.WireMock.aResponse;
import static com.github.tomakehurst.wiremock.client.WireMock.containing;
import static com.github.tomakehurst.wiremock.client.WireMock.equalTo;
import static com.github.tomakehurst.wiremock.client.WireMock.get;
import static com.github.tomakehurst.wiremock.client.WireMock.getRequestedFor;
import static com.github.tomakehurst.wiremock.client.WireMock.urlEqualTo;
import static com.github.tomakehurst.wiremock.core.WireMockConfiguration.options;
import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTimeoutPreemptively;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * test case for {@link ShadowDispatcher}.
 */
public final class ShadowDispatcherTest {

    private static final String PATH = "/api/orders";

    private static final String JSON_BODY = "{\"a\":1}";

    private static final int BIG_BODY_BYTES = 64 * 1024;

    private static final int TRUNCATED_BOUND_BYTES = 64;

    private static final int SLOW_DELAY_MILLIS = 30_000;

    /**
     * How long {@code dispatch()} may take while the shadow target holds the response.
     */
    private static final Duration DISPATCH_ASSERTION_WINDOW = Duration.ofSeconds(2);

    /**
     * The shadow request budget, deliberately longer than {@link #DISPATCH_ASSERTION_WINDOW}
     * so a dispatch that waited for the shadow response would miss the assertion window.
     */
    private static final int NON_BLOCKING_TASK_TIMEOUT_MILLIS = 10_000;

    private final CountDownLatch shadowRelease = new CountDownLatch(1);

    private final HoldingResponseTransformer holdingTransformer = new HoldingResponseTransformer(shadowRelease);

    private final WebClient webClient = ShadowWebClientFactory.create();

    private WireMockServer server;

    @BeforeEach
    public void setUp() {
        server = new WireMockServer(options().dynamicPort().extensions(holdingTransformer));
        server.start();
        // Keep lazy HTTP client and WireMock initialization outside the shadow request timeout.
        String warmupPath = "/warmup";
        server.stubFor(get(urlEqualTo(warmupPath)).willReturn(aResponse().withStatus(204)));
        webClient.get().uri(server.baseUrl() + warmupPath).retrieve().toBodilessEntity().block(Duration.ofSeconds(10));
        server.resetAll();
    }

    @AfterEach
    public void tearDown() {
        shadowRelease.countDown();
        server.stop();
    }

    @Test
    public void testMirrorsAndReportsMatch() {
        server.stubFor(get(urlEqualTo(PATH)).willReturn(jsonResponse(200, JSON_BODY)));
        RecordingReporter reporter = new RecordingReporter();
        ShadowDispatcher dispatcher = dispatcher(handle(), reporter);
        try {
            assertTrue(dispatcher.dispatch(task(), primary(200, JSON_BODY)));
            awaitReport(reporter);
            assertEquals(ShadowOutcome.MATCH, reporter.snapshot().get(0).outcome());
            server.verify(getRequestedFor(urlEqualTo(PATH))
                    .withHeader(ShadowTaskFactory.SHADOW_HEADER, equalTo("true")));
        } finally {
            dispatcher.close();
        }
    }

    @Test
    public void testReportsStatusMismatch() {
        server.stubFor(get(urlEqualTo(PATH)).willReturn(jsonResponse(500, JSON_BODY)));
        RecordingReporter reporter = new RecordingReporter();
        ShadowDispatcher dispatcher = dispatcher(handle(), reporter);
        try {
            assertTrue(dispatcher.dispatch(task(), primary(200, JSON_BODY)));
            awaitReport(reporter);
            assertEquals(ShadowOutcome.MISMATCH, reporter.snapshot().get(0).outcome());
        } finally {
            dispatcher.close();
        }
    }

    @Test
    public void testComparesDecompressedShadowResponse() {
        // The shadow target answers gzip-encoded JSON; a match is only possible when
        // the client decodes the response before comparing it with the primary body.
        server.stubFor(get(urlEqualTo(PATH)).willReturn(
                gzipResponse(200, JSON_BODY.getBytes(StandardCharsets.UTF_8))));
        RecordingReporter reporter = new RecordingReporter();
        ShadowDispatcher dispatcher = dispatcher(handle(), reporter);
        try {
            assertTrue(dispatcher.dispatch(task(), primary(200, JSON_BODY)));
            awaitReport(reporter);
            assertEquals(ShadowOutcome.MATCH, reporter.snapshot().get(0).outcome());
            server.verify(getRequestedFor(urlEqualTo(PATH))
                    .withHeader("Accept-Encoding", containing("gzip")));
        } finally {
            dispatcher.close();
        }
    }

    @Test
    public void testBoundsDecompressedShadowResponse() {
        // 64 KiB decompresses far past the 64-byte bound; the decoded copy must stop
        // at the bound instead of holding the expanded body.
        byte[] body = new byte[BIG_BODY_BYTES];
        Arrays.fill(body, (byte) 'a');
        ShadowHandle handle = handle();
        handle.setMaxResponseBodyBytes(TRUNCATED_BOUND_BYTES);
        server.stubFor(get(urlEqualTo(PATH)).willReturn(gzipResponse(200, body)));
        RecordingReporter reporter = new RecordingReporter();
        ShadowDispatcher dispatcher = dispatcher(handle, reporter);
        try {
            assertTrue(dispatcher.dispatch(task(), primary(200, new String(body, StandardCharsets.UTF_8))));
            awaitReport(reporter);
            Recording recording = reporter.snapshot().get(0);
            assertEquals(ShadowOutcome.TRUNCATED, recording.outcome());
            assertEquals(TRUNCATED_BOUND_BYTES, recording.shadowBodyLength());
        } finally {
            dispatcher.close();
        }
    }

    @Test
    public void testReportsShadowFailureOnTimeout() {
        server.stubFor(get(urlEqualTo(PATH)).willReturn(jsonResponse(200, JSON_BODY).withFixedDelay(SLOW_DELAY_MILLIS)));
        ShadowHandle handle = handle();
        handle.setTimeoutMillis(200);
        RecordingReporter reporter = new RecordingReporter();
        ShadowDispatcher dispatcher = dispatcher(handle, reporter);
        try {
            assertTrue(dispatcher.dispatch(task(PATH, 200), primary(200, JSON_BODY)));
            awaitReport(reporter);
            assertEquals(ShadowOutcome.SHADOW_FAILED, reporter.snapshot().get(0).outcome());
        } finally {
            dispatcher.close();
        }
    }

    @Test
    @Timeout(20)
    public void testDispatchDoesNotWaitForSlowShadow() {
        // The target holds its response until this test releases it, and the shadow
        // request budget outlives the assertion window: a dispatch that waited for
        // the shadow call would still be blocked when the window closes.
        server.stubFor(get(urlEqualTo(PATH)).willReturn(jsonResponse(200, JSON_BODY)
                .withTransformers(HoldingResponseTransformer.NAME)));
        ShadowDispatcher dispatcher = dispatcher(handle(), new RecordingReporter());
        try {
            assertTimeoutPreemptively(DISPATCH_ASSERTION_WINDOW,
                    () -> assertTrue(dispatcher.dispatch(task(PATH, NON_BLOCKING_TASK_TIMEOUT_MILLIS),
                            primary(200, JSON_BODY))));
            assertTrue(holdingTransformer.awaitHeld());
        } finally {
            shadowRelease.countDown();
            dispatcher.close();
        }
    }

    @Test
    @Timeout(15)
    public void testConcurrentDispatchUsesFreeQueueSlot() throws Exception {
        CountDownLatch subscribed = new CountDownLatch(1);
        CountDownLatch release = new CountDownLatch(1);
        WebClient client = WebClient.builder().exchangeFunction(request -> Mono.fromCallable(() -> {
            subscribed.countDown();
            if (!release.await(10, TimeUnit.SECONDS)) {
                throw new IllegalStateException("test did not release the shadow request");
            }
            return ClientResponse.create(HttpStatus.OK).header(HttpHeaders.CONTENT_TYPE, "application/json").body(JSON_BODY).build();
        })).build();
        ShadowHandle handle = handle();
        handle.setMaxConcurrent(1);
        handle.setQueueCapacity(1);
        RecordingReporter reporter = new RecordingReporter();
        ExecutorService producer = Executors.newSingleThreadExecutor();
        try (ShadowDispatcher dispatcher = new ShadowDispatcher(client, handle, "rule", reporter)) {
            Future<Boolean> first = producer.submit(() -> dispatcher.dispatch(task(), primary(200, JSON_BODY)));
            try {
                assertTrue(subscribed.await(5, TimeUnit.SECONDS));
                assertTimeoutPreemptively(DISPATCH_ASSERTION_WINDOW,
                        () -> assertTrue(dispatcher.dispatch(task(), primary(200, JSON_BODY))));
                assertFalse(dispatcher.dispatch(task(), primary(200, JSON_BODY)));
            } finally {
                release.countDown();
            }
            assertTrue(first.get(5, TimeUnit.SECONDS));
            await().atMost(Duration.ofSeconds(5)).until(() -> reporter.size() == 2);
            assertEquals(List.of(ShadowOutcome.MATCH, ShadowOutcome.MATCH), reporter.snapshot().stream().map(Recording::outcome).collect(Collectors.toList()));
        } finally {
            producer.shutdownNow();
        }
    }

    @ParameterizedTest
    @ValueSource(ints = {1, 2})
    public void testZeroQueueCapacityKeepsOneWaitingCall(final int concurrency) {
        Sinks.One<ClientResponse> response = Sinks.one();
        AtomicInteger calls = new AtomicInteger();
        WebClient client = WebClient.builder().exchangeFunction(request -> {
            calls.incrementAndGet();
            return response.asMono();
        }).build();
        ShadowHandle handle = handle();
        handle.setMaxConcurrent(concurrency);
        handle.setQueueCapacity(0);
        RecordingReporter reporter = new RecordingReporter();
        try (ShadowDispatcher dispatcher = new ShadowDispatcher(client, handle, "rule", reporter)) {
            for (int i = 0; i < concurrency; i++) {
                assertTrue(dispatcher.dispatch(task(), primary(200, JSON_BODY)));
            }
            assertTrue(dispatcher.dispatch(task(), primary(200, JSON_BODY)));
            assertFalse(dispatcher.dispatch(task(), primary(200, JSON_BODY)));
            assertEquals(concurrency, calls.get());

            assertEquals(Sinks.EmitResult.OK, response.tryEmitError(new IllegalStateException("failed attempt")));
            await().atMost(Duration.ofSeconds(5)).until(() -> reporter.size() == concurrency + 1);
            assertEquals(concurrency + 1, calls.get());
            assertTrue(dispatcher.dispatch(task(), primary(200, JSON_BODY)));
            await().atMost(Duration.ofSeconds(5)).until(() -> reporter.size() == concurrency + 2);
            assertTrue(reporter.snapshot().stream().allMatch(recording -> recording.outcome() == ShadowOutcome.SHADOW_FAILED));
        }
    }

    @Test
    public void testCloseCancelsActiveCallAndReleasesQueuedWork() {
        AtomicInteger calls = new AtomicInteger();
        AtomicBoolean cancelled = new AtomicBoolean();
        WebClient client = WebClient.builder().exchangeFunction(request -> {
            calls.incrementAndGet();
            return Mono.<ClientResponse>never().doOnCancel(() -> cancelled.set(true));
        }).build();
        ShadowHandle handle = handle();
        handle.setMaxConcurrent(1);
        handle.setQueueCapacity(1);
        ShadowDispatcher dispatcher = new ShadowDispatcher(client, handle, "rule", new RecordingReporter());
        try {
            assertTrue(dispatcher.dispatch(task(), primary(200, JSON_BODY)));
            assertTrue(dispatcher.dispatch(task(), primary(200, JSON_BODY)));
        } finally {
            dispatcher.close();
        }
        assertTrue(cancelled.get());
        assertEquals(1, calls.get());
        assertFalse(dispatcher.dispatch(task(), primary(200, JSON_BODY)));
    }

    @Test
    public void testDropsWhenQueueIsFull() {
        server.stubFor(get(urlEqualTo(PATH)).willReturn(jsonResponse(200, JSON_BODY).withFixedDelay(1000)));
        ShadowHandle handle = handle();
        handle.setMaxConcurrent(1);
        handle.setQueueCapacity(1);
        ShadowDispatcher dispatcher = dispatcher(handle, new RecordingReporter());
        try {
            boolean dropped = false;
            for (int i = 0; i < 5; i++) {
                dropped = dropped || !dispatcher.dispatch(task(), primary(200, JSON_BODY));
            }
            assertTrue(dropped);
        } finally {
            dispatcher.close();
        }
    }

    @Test
    public void testPairsEachShadowResponseWithItsOwnPrimary() {
        String pathA = "/api/a";
        String pathB = "/api/b";
        server.stubFor(get(urlEqualTo(pathA)).willReturn(jsonResponse(200, "{\"a\":1}")));
        server.stubFor(get(urlEqualTo(pathB)).willReturn(jsonResponse(200, "{\"b\":2}")));
        RecordingReporter reporter = new RecordingReporter();
        ShadowDispatcher dispatcher = dispatcher(handle(), reporter);
        try {
            assertTrue(dispatcher.dispatch(task(pathA, 2000), primary(200, "{\"a\":1}")));
            assertTrue(dispatcher.dispatch(task(pathB, 2000), primary(500, "{\"b\":3}")));
            await().atMost(Duration.ofSeconds(10)).until(() -> reporter.size() == 2);
            List<Recording> snapshot = reporter.snapshot();
            assertEquals(Set.of("200:{\"a\":1}|200:{\"a\":1}", "500:{\"b\":3}|200:{\"b\":2}"),
                    snapshot.stream().map(Recording::pair).collect(Collectors.toSet()));
            assertEquals(Set.of(ShadowOutcome.MATCH, ShadowOutcome.MISMATCH),
                    snapshot.stream().map(Recording::outcome).collect(Collectors.toSet()));
        } finally {
            dispatcher.close();
        }
    }

    @Test
    public void testCloseRejectsFurtherWork() {
        ShadowDispatcher dispatcher = dispatcher(handle(), new RecordingReporter());
        dispatcher.close();
        assertFalse(dispatcher.dispatch(task(), primary(200, JSON_BODY)));
    }

    private ShadowDispatcher dispatcher(final ShadowHandle handle, final RecordingReporter reporter) {
        return new ShadowDispatcher(webClient, handle, "selector_rule", reporter);
    }

    private ShadowHandle handle() {
        ShadowHandle handle = new ShadowHandle();
        handle.setEnabled(true);
        handle.setTarget("http://localhost:" + server.port());
        handle.setSampleRate(1D);
        handle.setTimeoutMillis(2000);
        return handle;
    }

    private ShadowTask task() {
        return task(PATH, 2000);
    }

    private ShadowTask task(final String path, final int timeoutMillis) {
        return task("GET", path, timeoutMillis);
    }

    private ShadowTask task(final String method, final String path, final int timeoutMillis) {
        HttpHeaders headers = new HttpHeaders();
        headers.set(ShadowTaskFactory.SHADOW_HEADER, Boolean.TRUE.toString());
        return new ShadowTask(method, URI.create("http://localhost:" + server.port() + path),
                headers, new byte[0], timeoutMillis);
    }

    /**
     * A task that cannot be turned into a request: {@link HttpMethod#valueOf} rejects a null method.
     * Spring 6 accepts arbitrary method names, so a null value is the construction failure.
     */
    private ShadowTask malformedTask() {
        return task(null, PATH, 2000);
    }

    private ShadowObservation primary(final int status, final String body) {
        HttpHeaders headers = new HttpHeaders();
        headers.set(HttpHeaders.CONTENT_TYPE, "application/json");
        return new ShadowObservation(status, headers, body.getBytes(StandardCharsets.UTF_8), false, 0L);
    }

    private ResponseDefinitionBuilder jsonResponse(final int status, final String body) {
        return aResponse().withStatus(status).withHeader("Content-Type", "application/json").withBody(body);
    }

    private ResponseDefinitionBuilder gzipResponse(final int status, final byte[] body) {
        return aResponse().withStatus(status)
                .withHeader("Content-Type", "application/json")
                .withHeader("Content-Encoding", "gzip")
                .withBody(gzip(body));
    }

    private static byte[] gzip(final byte[] body) {
        ByteArrayOutputStream compressed = new ByteArrayOutputStream();
        try (GZIPOutputStream stream = new GZIPOutputStream(compressed)) {
            stream.write(body);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
        return compressed.toByteArray();
    }

    private void awaitReport(final RecordingReporter reporter) {
        await().atMost(Duration.ofSeconds(10)).until(() -> reporter.size() == 1);
    }

    @Test
    public void testOneBadCallDoesNotTerminateTheDispatcher() {
        server.stubFor(get(urlEqualTo(PATH)).willReturn(jsonResponse(200, JSON_BODY)));
        RecordingReporter reporter = new RecordingReporter();
        ShadowDispatcher dispatcher = dispatcher(handle(), reporter);
        try {
            assertTrue(dispatcher.dispatch(malformedTask(), primary(200, JSON_BODY)));
            assertTrue(dispatcher.dispatch(task(), primary(200, JSON_BODY)));
            await().atMost(Duration.ofSeconds(10)).until(() -> reporter.size() == 2);
            List<Recording> snapshot = reporter.snapshot();
            assertTrue(snapshot.stream().anyMatch(recording -> recording.outcome() == ShadowOutcome.SHADOW_FAILED));
            assertTrue(snapshot.stream().anyMatch(recording -> recording.outcome() == ShadowOutcome.MATCH));
        } finally {
            dispatcher.close();
        }
    }

    private static final class RecordingReporter implements ShadowReporter {

        private final List<Recording> recordings = new CopyOnWriteArrayList<>();

        @Override
        public void report(final String ruleId, final ShadowComparison comparison,
                           final ShadowObservation primary, final ShadowObservation shadow) {
            // Outcome and pair land in one list element, so a size check cannot observe
            // half of a report.
            recordings.add(new Recording(comparison.getOutcome(), key(primary) + "|" + key(shadow),
                    shadow.getBody().length));
        }

        private static String key(final ShadowObservation observation) {
            return observation.getStatus() + ":" + new String(observation.getBody(), StandardCharsets.UTF_8);
        }

        private List<Recording> snapshot() {
            return new ArrayList<>(recordings);
        }

        private int size() {
            return recordings.size();
        }
    }

    private static final class Recording {

        private final ShadowOutcome outcome;

        private final String pair;

        private final int shadowBodyLength;

        private Recording(final ShadowOutcome outcome, final String pair, final int shadowBodyLength) {
            this.outcome = outcome;
            this.pair = pair;
            this.shadowBodyLength = shadowBodyLength;
        }

        private ShadowOutcome outcome() {
            return outcome;
        }

        private String pair() {
            return pair;
        }

        private int shadowBodyLength() {
            return shadowBodyLength;
        }
    }

    private static final class HoldingResponseTransformer extends ResponseTransformer {

        private static final String NAME = "hold-response";

        private static final long HOLD_SECONDS = 30L;

        private static final long AWAIT_SECONDS = 10L;

        private final CountDownLatch release;

        private final CountDownLatch held = new CountDownLatch(1);

        private HoldingResponseTransformer(final CountDownLatch release) {
            this.release = release;
        }

        @Override
        public Response transform(final Request request, final Response response,
                                  final FileSource files, final Parameters parameters) {
            held.countDown();
            try {
                release.await(HOLD_SECONDS, TimeUnit.SECONDS);
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
            }
            return response;
        }

        @Override
        public String getName() {
            return NAME;
        }

        @Override
        public boolean applyGlobally() {
            return false;
        }

        private boolean awaitHeld() {
            try {
                return held.await(AWAIT_SECONDS, TimeUnit.SECONDS);
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
                return false;
            }
        }
    }
}
