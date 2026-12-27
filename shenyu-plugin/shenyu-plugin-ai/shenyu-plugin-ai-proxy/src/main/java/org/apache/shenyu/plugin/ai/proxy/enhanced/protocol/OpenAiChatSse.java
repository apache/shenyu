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

package org.apache.shenyu.plugin.ai.proxy.enhanced.protocol;

import com.fasterxml.jackson.core.JsonFactory;
import com.fasterxml.jackson.core.JsonParser;
import com.fasterxml.jackson.core.JsonToken;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.common.metrics.AiStreamCompletion;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.Iterator;
import java.util.List;
import java.util.NoSuchElementException;
import java.util.Objects;

/**
 * Incremental OpenAI Chat SSE framing. Only the current event is buffered.
 */
final class OpenAiChatSse {

    private static final JsonFactory JSON = new JsonFactory();

    private static final int MAX_EVENT_BYTES = 5 * 1024 * 1024;

    private static final Duration HTTP_END_GRACE = Duration.ofMillis(10);

    private final Sinks.Empty<Void> terminalMarker = Sinks.empty();

    private final ByteArrayOutputStream line = new ByteArrayOutputStream();

    private final StringBuilder data = new StringBuilder();

    private boolean carriageReturn;

    private volatile boolean done;

    private int eventBytes;

    private final AiStreamCompletionProperties.Mode mode;

    private final AiRequestObservation.Attempt observation;

    private OpenAiChatSse(final AiStreamCompletionProperties.Mode mode, final AiRequestObservation.Attempt observation) {
        this.mode = mode;
        this.observation = observation;
    }

    static Flux<byte[]> encode(final Flux<byte[]> source) {
        return encode(source, AiStreamCompletionProperties.Mode.COMPATIBILITY);
    }

    static Flux<byte[]> encode(final Flux<byte[]> source, final AiStreamCompletionProperties.Mode mode) {
        return Flux.deferContextual(context -> {
            OpenAiChatSse decoder = new OpenAiChatSse(mode, context.getOrDefault(AiRequestObservation.Attempt.REACTOR_KEY, null));
            decoder.framing(AiStreamCompletion.Framing.NONE);
            // Forward [DONE] immediately, but let the HTTP end arrive so the pool can reuse the connection.
            // Cancel on the first trailing chunk or the deadline, whichever comes first.
            return source.takeUntilOther(decoder.terminalMarker.asMono().then(Mono.delay(HTTP_END_GRACE)))
                    .takeWhile(bytes -> !decoder.done)
                    .onErrorComplete(error -> decoder.done)
                    .concatMapIterable(decoder::accept, 1)
                    .concatWith(Flux.defer(() -> Flux.fromIterable(decoder.finish())))
                    .doOnError(ignored -> decoder.framing(AiStreamCompletion.Framing.NONE))
                    .doOnCancel(() -> {
                        if (!decoder.done) {
                            decoder.framing(AiStreamCompletion.Framing.NONE);
                        }
                    });
        });
    }

    private Iterable<byte[]> accept(final byte[] bytes) {
        return () -> new EventIterator(bytes);
    }

    private byte[] readLine() {
        String text = line.toString(StandardCharsets.UTF_8);
        line.reset();
        if (text.isEmpty()) {
            eventBytes = 0;
            return dispatch();
        } else if ("data".equals(text) || text.startsWith("data:")) {
            String value = "data".equals(text) ? "" : text.substring(5);
            if (value.startsWith(" ")) {
                value = value.substring(1);
            }
            data.append(value).append('\n');
        }
        return null;
    }

    private byte[] dispatch() {
        if (data.isEmpty()) {
            return null;
        }
        String payload = data.substring(0, data.length() - 1);
        data.setLength(0);
        if ("[DONE]".equals(payload)) {
            done = true;
            framing(AiStreamCompletion.Framing.PASSTHROUGH_MARKER);
            terminalMarker.tryEmitEmpty();
        } else {
            try (JsonParser parser = JSON.createParser(payload)) {
                if (parser.nextToken() != JsonToken.START_OBJECT) {
                    throw new IllegalArgumentException("Expected a JSON object");
                }
                // Validate the whole event, including nested values, without building a tree for data we forward unchanged.
                parser.skipChildren();
                if (Objects.nonNull(parser.nextToken())) {
                    throw new IllegalArgumentException("Unexpected trailing content");
                }
            } catch (IOException | IllegalArgumentException error) {
                throw new AiProxyException(AiProxyException.Kind.PROTOCOL, "Malformed AI stream event", error);
            }
        }
        // Use one data line per payload line to retain valid SSE framing for multiline JSON.
        return ("data: " + payload.replace("\n", "\ndata: ") + "\n\n").getBytes(StandardCharsets.UTF_8);
    }

    private List<byte[]> finish() {
        if (done) {
            return List.of();
        }
        if (mode == AiStreamCompletionProperties.Mode.STRICT) {
            framing(AiStreamCompletion.Framing.NONE);
            throw new AiProxyException(AiProxyException.Kind.PROTOCOL, "AI stream ended without a terminal marker", null);
        }
        if (line.size() > 0) {
            readLine();
        }
        byte[] tail = dispatch();
        if (done) {
            return List.of(tail);
        }
        framing(AiStreamCompletion.Framing.SYNTHESIZED_MARKER);
        byte[] marker = "data: [DONE]\n\n".getBytes(StandardCharsets.UTF_8);
        return Objects.isNull(tail) ? List.of(marker) : List.of(tail, marker);
    }

    private void framing(final AiStreamCompletion.Framing value) {
        if (Objects.nonNull(observation)) {
            observation.streamFraming(value);
        }
    }

    private final class EventIterator implements Iterator<byte[]> {

        private final byte[] bytes;

        private int index;

        private byte[] next;

        private EventIterator(final byte[] bytes) {
            this.bytes = bytes;
        }

        @Override
        public boolean hasNext() {
            if (Objects.nonNull(next)) {
                return true;
            }
            while (index < bytes.length && !done) {
                byte value = bytes[index++];
                if (carriageReturn && value == '\n') {
                    carriageReturn = false;
                    continue;
                }
                carriageReturn = false;
                if (++eventBytes > MAX_EVENT_BYTES) {
                    throw new AiProxyException(AiProxyException.Kind.PROTOCOL, "AI stream event exceeds the size limit", null);
                }
                if (value == '\r' || value == '\n') {
                    next = readLine();
                    carriageReturn = value == '\r';
                    if (Objects.nonNull(next)) {
                        return true;
                    }
                } else {
                    line.write(value);
                }
            }
            return false;
        }

        @Override
        public byte[] next() {
            if (!hasNext()) {
                throw new NoSuchElementException();
            }
            byte[] event = next;
            next = null;
            return event;
        }
    }
}
