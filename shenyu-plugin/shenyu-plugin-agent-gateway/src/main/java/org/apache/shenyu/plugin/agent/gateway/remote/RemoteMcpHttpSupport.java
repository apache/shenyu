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

package org.apache.shenyu.plugin.agent.gateway.remote;

import com.fasterxml.jackson.core.JsonParser;
import com.fasterxml.jackson.core.JsonProcessingException;
import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ObjectNode;
import io.modelcontextprotocol.common.McpTransportContext;
import org.apache.shenyu.plugin.agent.gateway.AgentGatewayDeadlines;
import reactor.core.publisher.Mono;
import reactor.core.publisher.SignalType;
import reactor.core.publisher.Sinks;

import javax.net.ssl.SSLContext;
import java.io.ByteArrayOutputStream;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.ByteBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.CodingErrorAction;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.time.Instant;
import java.util.Base64;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CompletionException;
import java.util.concurrent.CompletionStage;
import java.util.concurrent.Flow;
import java.util.concurrent.TimeoutException;
import java.util.function.Function;

/** Bounded HTTP exchanges and JSON/SSE framing shared by the upstream protocol adapters. */
final class RemoteMcpHttpSupport {

    static final ObjectMapper JSON = new ObjectMapper().enable(JsonParser.Feature.STRICT_DUPLICATE_DETECTION)
            .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS, DeserializationFeature.USE_BIG_DECIMAL_FOR_FLOATS);

    static final Duration DEFAULT_REQUEST_TIMEOUT = Duration.ofSeconds(4);

    private static final int MAX_IN_FLIGHT = 64;

    private static final String ENCODED_PREFIX = "=?base64?";

    private static final String ENCODED_SUFFIX = "?=";

    private static final int BYTE_ORDER_MARK = 0xFEFF;

    private final RemoteServerBinding.Config config;

    private final HttpClient http;

    private final Set<CompletableFuture<?>> inFlight = new HashSet<>();

    private volatile boolean closed;

    RemoteMcpHttpSupport(final HttpClient http, final RemoteServerBinding.Config config) {
        this.config = config;
        this.http = http;
    }

    static HttpClient newHttpClient(final SSLContext testContext) {
        HttpClient.Builder builder = HttpClient.newBuilder().version(HttpClient.Version.HTTP_1_1).proxy(RemoteTransportPolicy.directOnly())
                .followRedirects(HttpClient.Redirect.NEVER).connectTimeout(Duration.ofSeconds(2));
        if (Objects.nonNull(testContext)) {
            builder.sslContext(testContext);
        }
        return builder.build();
    }

    Mono<HttpResponse<byte[]>> post(final HttpRequest.Builder builder, final ObjectNode message, final McpTransportContext context,
                                    final Function<byte[], HttpRequest.BodyPublisher> publisher) {
        return post(builder, message, context, publisher, ignored -> new BoundedBody(config.responseBytes()));
    }

    Mono<HttpResponse<byte[]>> post(final HttpRequest.Builder builder, final ObjectNode message, final McpTransportContext context,
                                    final Function<byte[], HttpRequest.BodyPublisher> publisher, final HttpResponse.BodyHandler<byte[]> handler) {
        Instant deadline = context.get("deadline") instanceof Instant value ? value : Instant.now().plus(DEFAULT_REQUEST_TIMEOUT);
        Duration budget = AgentGatewayDeadlines.remainingTimerDuration(deadline);
        if (budget.isNegative() || budget.isZero()) {
            return Mono.error(new TimeoutException("Deadline expired before upstream side effect"));
        }
        byte[] bytes = message.toString().getBytes(StandardCharsets.UTF_8);
        if (bytes.length > config.requestBytes()) {
            return Mono.error(new IllegalArgumentException("Request byte limit"));
        }
        HttpRequest request = builder.timeout(budget)
                .header("Content-Type", "application/json")
                .header("Accept", "application/json, text/event-stream")
                .POST(publisher.apply(bytes)).build();
        return Mono.defer(() -> {
            CompletableFuture<HttpResponse<byte[]>> future;
            synchronized (inFlight) {
                if (closed) {
                    return Mono.error(new IllegalStateException("Client closed"));
                }
                if (inFlight.size() >= MAX_IN_FLIGHT) {
                    return Mono.error(new IllegalStateException("Client concurrency limit"));
                }
                future = http.sendAsync(request, info -> {
                    String reason = responseRejection(info.headers().allValues("Content-Encoding"),
                            info.headers().allValues("Content-Length"), config.responseBytes());
                    return Objects.isNull(reason) ? handler.apply(info) : BoundedBody.rejecting(reason);
                });
                inFlight.add(future);
            }
            return requestSignal(future).timeout(budget).doFinally(ignored -> {
                future.cancel(true);
                synchronized (inFlight) {
                    inFlight.remove(future);
                }
            });
        });
    }

    int pending() {
        synchronized (inFlight) {
            return inFlight.size();
        }
    }

    boolean isClosed() {
        return closed;
    }

    void closeRequests() {
        List<CompletableFuture<?>> pending;
        synchronized (inFlight) {
            closed = true;
            pending = List.copyOf(inFlight);
        }
        pending.forEach(future -> future.cancel(true));
    }

    static String encodeMirroredName(final String value) {
        if (Objects.isNull(value) || value.isEmpty()) {
            throw new IllegalArgumentException("Missing upstream tool name");
        }
        boolean padded = value.charAt(0) <= ' ' || value.charAt(value.length() - 1) <= ' ';
        boolean reserved = value.startsWith(ENCODED_PREFIX) && value.endsWith(ENCODED_SUFFIX);
        if (padded || reserved || value.chars().anyMatch(RemoteMcpHttpSupport::requiresEncoding)) {
            if (!StandardCharsets.UTF_8.newEncoder().canEncode(value)) {
                throw new IllegalArgumentException("Invalid upstream tool name");
            }
            return ENCODED_PREFIX + Base64.getEncoder().encodeToString(value.getBytes(StandardCharsets.UTF_8)) + ENCODED_SUFFIX;
        }
        return value;
    }

    private static boolean requiresEncoding(final int character) {
        return character > '~' || (character < ' ' && character != '\t');
    }

    /**
     * Parse and validate a single HTTP {@code Content-Type} header list for supported JSON/SSE responses.
     * Enforces RFC 9110 parameter syntax, rejects duplicate headers or duplicate parameters,
     * and accepts only {@code utf-8} when a {@code charset} parameter is supplied.
     *
     * @param headerValues all values received for the {@code Content-Type} header
     * @return normalized lowercase media type ({@code application/json} or {@code text/event-stream})
     */
    static String parseMediaType(final List<String> headerValues) {
        if (Objects.isNull(headerValues) || headerValues.size() != 1 || Objects.isNull(headerValues.get(0))) {
            throw new IllegalArgumentException("Expected exactly one Content-Type header");
        }
        return parseMediaType(headerValues.get(0));
    }

    /**
     * Parse and validate a single HTTP {@code Content-Type} header value.
     *
     * @param headerValue raw header value
     * @return normalized lowercase media type ({@code application/json} or {@code text/event-stream})
     */
    static String parseMediaType(final String headerValue) {
        if (Objects.isNull(headerValue)) {
            throw new IllegalArgumentException("Missing upstream content type");
        }
        int length = headerValue.length();
        int index = skipOws(headerValue, 0);
        int typeStart = index;
        while (index < length && isTokenChar(headerValue.charAt(index))) {
            index++;
        }
        if (index == typeStart || index >= length || headerValue.charAt(index) != '/') {
            throw new IllegalArgumentException("Invalid upstream content type");
        }
        index++;
        int subtypeStart = index;
        while (index < length && isTokenChar(headerValue.charAt(index))) {
            index++;
        }
        if (index == subtypeStart) {
            throw new IllegalArgumentException("Invalid upstream content type");
        }
        String mediaType = headerValue.substring(typeStart, index).toLowerCase(Locale.ROOT);
        if (!"application/json".equals(mediaType) && !"text/event-stream".equals(mediaType)) {
            throw new IllegalArgumentException("Unsupported upstream content type");
        }
        index = skipOws(headerValue, index);
        Set<String> seenParameters = new HashSet<>();
        while (index < length) {
            if (headerValue.charAt(index) != ';') {
                throw new IllegalArgumentException("Invalid Content-Type parameter delimiter");
            }
            index = skipOws(headerValue, index + 1);
            int nameStart = index;
            while (index < length && isTokenChar(headerValue.charAt(index))) {
                index++;
            }
            if (index == nameStart || index >= length || headerValue.charAt(index) != '=') {
                throw new IllegalArgumentException("Invalid Content-Type parameter");
            }
            String name = headerValue.substring(nameStart, index).toLowerCase(Locale.ROOT);
            if (!seenParameters.add(name)) {
                throw new IllegalArgumentException("Duplicate Content-Type parameter");
            }
            index++;
            String value;
            if (index < length && headerValue.charAt(index) == '"') {
                ParsedQuoted parsed = readQuotedString(headerValue, index);
                value = parsed.value();
                index = parsed.nextIndex();
            } else {
                int valueStart = index;
                while (index < length && isTokenChar(headerValue.charAt(index))) {
                    index++;
                }
                if (index == valueStart) {
                    throw new IllegalArgumentException("Invalid Content-Type parameter value");
                }
                value = headerValue.substring(valueStart, index);
            }
            if ("charset".equals(name) && !"utf-8".equals(value.toLowerCase(Locale.ROOT))) {
                throw new IllegalArgumentException("Unsupported Content-Type charset");
            }
            index = skipOws(headerValue, index);
        }
        return mediaType;
    }

    static void validateRawToolMetadata(final JsonNode tool) {
        if (Objects.isNull(tool) || !tool.isObject()) {
            throw new IllegalArgumentException("Invalid upstream tool definition");
        }
        JsonNode description = tool.get("description");
        if (!tool.path("name").isTextual()
                || Objects.nonNull(description) && !description.isNull() && !description.isTextual()
                || !"object".equals(tool.path("inputSchema").path("type").textValue())) {
            throw new IllegalArgumentException("Invalid upstream tool definition");
        }
    }

    private static int skipOws(final String text, final int start) {
        int index = start;
        while (index < text.length() && (text.charAt(index) == ' ' || text.charAt(index) == '\t')) {
            index++;
        }
        return index;
    }

    private static boolean isTokenChar(final char ch) {
        return (ch >= 'A' && ch <= 'Z') || (ch >= 'a' && ch <= 'z') || (ch >= '0' && ch <= '9')
                || "!#$%&'*+-.^_`|~".indexOf(ch) >= 0;
    }

    private static ParsedQuoted readQuotedString(final String text, final int start) {
        StringBuilder value = new StringBuilder();
        int index = start + 1;
        while (index < text.length()) {
            char ch = text.charAt(index);
            if (ch == '"') {
                return new ParsedQuoted(value.toString(), index + 1);
            }
            if (ch == '\\') {
                if (index + 1 >= text.length()) {
                    throw new IllegalArgumentException("Unterminated quoted escape in Content-Type");
                }
                char escaped = text.charAt(index + 1);
                if (escaped != '\t' && (escaped < 0x20 || escaped == 0x7F || escaped > 0xFF)) {
                    throw new IllegalArgumentException("Invalid quoted escape in Content-Type");
                }
                value.append(escaped);
                index += 2;
            } else {
                if (ch != '\t' && (ch < 0x20 || ch == 0x7F || ch > 0xFF)) {
                    throw new IllegalArgumentException("Invalid character in quoted Content-Type parameter");
                }
                value.append(ch);
                index++;
            }
        }
        throw new IllegalArgumentException("Unterminated quoted string in Content-Type");
    }

    /**
     * Decode a UTF-8 JSON-RPC envelope.
     * Callers must pass the media type ({@code application/json} or {@code text/event-stream},
     * matched ASCII case-insensitively), with parameters such as {@code ;charset=...} already stripped.
     *
     * @param bytes response body bytes
     * @param contentType media type without parameters
     * @param requireMessageEvent whether SSE frames must be complete message events
     * @return decoded JSON-RPC envelope
     */
    static ObjectNode decodeEnvelope(final byte[] bytes, final String contentType, final boolean requireMessageEvent) {
        try {
            String text = StandardCharsets.UTF_8.newDecoder()
                .onMalformedInput(CodingErrorAction.REPORT)
                .onUnmappableCharacter(CodingErrorAction.REPORT)
                .decode(ByteBuffer.wrap(bytes))
                .toString();
            String mediaType = Objects.isNull(contentType) ? "" : contentType.toLowerCase(Locale.ROOT);
            if ("text/event-stream".equals(mediaType)) {
                text = sseData(text, requireMessageEvent);
            } else if (!"application/json".equals(mediaType)) {
                throw new IllegalArgumentException("Unsupported upstream content type");
            }
            JsonNode result = JSON.readTree(text);
            if (Objects.isNull(result) || !result.isObject()) {
                throw new IllegalArgumentException("Invalid envelope");
            }
            return (ObjectNode) result;
        } catch (JsonProcessingException | CharacterCodingException | IllegalArgumentException error) {
            throw new IllegalArgumentException("Invalid upstream response");
        }
    }

    private static String sseData(final String text, final boolean requireMessageEvent) {
        String stream = text.replace("\r\n", "\n").replace('\r', '\n');
        if (!stream.isEmpty() && stream.charAt(0) == BYTE_ORDER_MARK) {
            stream = stream.substring(1);
        }
        String[] blocks = stream.split("\n\n", -1);
        String result = null;
        for (int i = 0; i < blocks.length; i++) {
            String data = eventData(blocks[i], i < blocks.length - 1, requireMessageEvent);
            if (Objects.nonNull(data)) {
                if (Objects.nonNull(result)) {
                    throw new IllegalArgumentException("Only one final response supported");
                }
                result = data;
            }
        }
        if (Objects.isNull(result)) {
            throw new IllegalArgumentException("Missing final SSE response");
        }
        return result;
    }

    static ObjectNode progressEnvelope(final byte[] frame, final boolean first) {
        try {
            String block = StandardCharsets.UTF_8.newDecoder().decode(ByteBuffer.wrap(frame)).toString();
            if (!block.isEmpty() && block.charAt(0) == BYTE_ORDER_MARK) {
                if (!first) {
                    throw new IllegalArgumentException("Unexpected byte order mark inside progress stream");
                }
                block = block.substring(1);
            }
            if (Objects.isNull(eventData(block, true, true))) {
                return null;
            }
            return decodeEnvelope(frame, "text/event-stream", true);
        } catch (CharacterCodingException error) {
            throw new IllegalArgumentException("Invalid upstream progress encoding");
        }
    }

    private static String eventData(final String block, final boolean terminated, final boolean requireMessageEvent) {
        StringBuilder data = new StringBuilder();
        String event = "";
        boolean hasData = false;
        for (String line : block.split("\n")) {
            if (sseField(line, "data", requireMessageEvent)) {
                if (hasData) {
                    data.append('\n');
                }
                data.append(sseValue(line));
                hasData = requireMessageEvent || data.length() > 0;
            } else if (requireMessageEvent && sseField(line, "event", true)) {
                event = sseValue(line);
            }
        }
        if (!hasData) {
            return null;
        }
        if (requireMessageEvent) {
            requireCompleteMessage(terminated, event);
        }
        return data.toString();
    }

    private static boolean sseField(final String line, final String field, final boolean allowBareField) {
        return line.startsWith(field + ':') || (allowBareField && field.equals(line));
    }

    private static void requireCompleteMessage(final boolean terminated, final String event) {
        if (!terminated || (!event.isEmpty() && !"message".equals(event))) {
            throw new IllegalArgumentException("Expected a complete SSE message event");
        }
    }

    private static String sseValue(final String line) {
        int colon = line.indexOf(':');
        if (colon < 0) {
            return "";
        }
        return line.substring(colon + (line.startsWith(" ", colon + 1) ? 2 : 1));
    }

    static <T> Mono<T> requestSignal(final CompletableFuture<T> request) {
        Sinks.One<T> signal = Sinks.one();
        request.whenComplete((response, error) -> {
            Throwable failure = error;
            while (failure instanceof CompletionException && Objects.nonNull(failure.getCause())) {
                failure = failure.getCause();
            }
            if (Objects.nonNull(failure)) {
                // Retain active errors, but a detached request has no subscriber to receive late failures.
                signal.tryEmitError(failure);
            } else {
                signal.tryEmitValue(response);
            }
        });
        return signal.asMono().doFinally(type -> {
            if (type == SignalType.CANCEL) {
                request.cancel(true);
            }
        });
    }

    /** Check every header occurrence before either transport requests body data. */
    static String responseRejection(final List<String> encodings, final List<String> lengths, final int limit) {
        if (hasNonIdentityEncoding(encodings)) {
            return "Unsupported upstream content encoding";
        }
        for (String value : lengths) {
            try {
                int length = Integer.parseInt(value.trim());
                if (length < 0 || length > limit) {
                    return "Response byte limit";
                }
            } catch (NumberFormatException error) {
                return "Response byte limit";
            }
        }
        return null;
    }

    private static boolean hasNonIdentityEncoding(final List<String> values) {
        for (String value : values) {
            for (String token : value.split(",", -1)) {
                String encoding = token.trim();
                if (!"identity".equalsIgnoreCase(encoding)) {
                    return true;
                }
            }
        }
        return false;
    }

    private static final class BoundedBody implements HttpResponse.BodySubscriber<byte[]> {

        private final int limit;

        private final String rejection;

        private final ByteArrayOutputStream bytes = new ByteArrayOutputStream();

        private final CompletableFuture<byte[]> result = new CompletableFuture<>();

        private Flow.Subscription subscription;

        private BoundedBody(final int limit) {
            this(limit, null);
        }

        private BoundedBody(final int limit, final String rejection) {
            this.limit = limit;
            this.rejection = rejection;
        }

        private static BoundedBody rejecting(final String reason) {
            return new BoundedBody(0, reason);
        }

        @Override
        public CompletionStage<byte[]> getBody() {
            return result;
        }

        @Override
        public void onSubscribe(final Flow.Subscription value) {
            subscription = value;
            if (Objects.nonNull(rejection)) {
                // Release the upstream body without requesting a single part.
                value.cancel();
                result.completeExceptionally(new IllegalArgumentException(rejection));
                return;
            }
            value.request(1);
        }

        @Override
        public void onNext(final List<ByteBuffer> parts) {
            long incoming = parts.stream().mapToLong(ByteBuffer::remaining).sum();
            if (incoming > limit - bytes.size()) {
                subscription.cancel();
                result.completeExceptionally(new IllegalArgumentException("Response byte limit"));
                return;
            }
            for (ByteBuffer part : parts) {
                byte[] chunk = new byte[part.remaining()];
                part.get(chunk);
                bytes.writeBytes(chunk);
            }
            subscription.request(1);
        }

        @Override
        public void onError(final Throwable error) {
            result.completeExceptionally(error);
        }

        @Override
        public void onComplete() {
            result.complete(bytes.toByteArray());
        }
    }

    private record ParsedQuoted(String value, int nextIndex) {
    }
}
