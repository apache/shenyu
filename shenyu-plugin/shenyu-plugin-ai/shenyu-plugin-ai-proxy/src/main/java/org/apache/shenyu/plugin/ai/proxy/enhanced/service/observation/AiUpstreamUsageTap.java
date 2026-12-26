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

package org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation;

import com.fasterxml.jackson.core.JsonParser;
import com.fasterxml.jackson.core.JsonToken;
import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.common.metrics.AiUsage;
import org.apache.shenyu.common.metrics.AiStreamCompletion;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;

import java.nio.ByteBuffer;
import java.nio.charset.CharsetDecoder;
import java.nio.charset.CodingErrorAction;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * Bounded raw upstream side tap. Never subscribes, changes bytes, estimates tokens,
 * logs payloads or treats protocol-conversion defaults as provider-reported usage.
 */
public final class AiUpstreamUsageTap {

    public static final int MAX_BYTES = 64 * 1024;

    private static final int INITIAL_BUFFER_SIZE = 256;

    private static final String PROTOCOL_OPENAI_CHAT = "openai-chat";

    private static final String PROTOCOL_OPENAI_RESPONSES = "openai-responses";

    private static final String PROTOCOL_ANTHROPIC_MESSAGES = "anthropic-messages";

    private static final String DATA_FIELD = "data";

    private static final String EVENT_FIELD = "event";

    private static final String CACHE_CREATION_INPUT_TOKENS = "cache_creation_input_tokens";

    private static final String CACHED_TOKENS = "cached_tokens";

    private static final String CACHE_WRITE_TOKENS = "cache_write_tokens";

    private static final byte[] DONE_BYTES = "[DONE]".getBytes(StandardCharsets.US_ASCII);

    private static final Set<String> SUPPORTED_PROTOCOLS = Set.of(PROTOCOL_OPENAI_CHAT, PROTOCOL_OPENAI_RESPONSES, PROTOCOL_ANTHROPIC_MESSAGES);

    private static final Set<String> RESPONSES_TERMINAL_TYPES = Set.of("response.completed", "response.incomplete", "response.failed");

    private static final Set<String> SERVER_TOOL_FIELDS = Set.of("web_search_requests", "web_fetch_requests", "code_execution_requests");

    private static final List<String> CACHE_CREATION_FIELDS = List.of("ephemeral_5m_input_tokens", "ephemeral_1h_input_tokens");

    private static final Set<String> KNOWN_TOKEN_FIELDS = Set.of("prompt_tokens", "completion_tokens", "input_tokens", "output_tokens",
            "total_tokens", CACHED_TOKENS, "prompt_cache_hit_tokens", "cache_read_input_tokens", CACHE_CREATION_INPUT_TOKENS);

    private static final String[] CHAT_USAGE_FIELDS = {"prompt_tokens", "completion_tokens", "total_tokens",
            "cache_read_input_tokens", CACHE_CREATION_INPUT_TOKENS, CACHED_TOKENS, "prompt_cache_hit_tokens"};

    private static final String[] NATIVE_USAGE_FIELDS = {"input_tokens", "output_tokens", "total_tokens",
            "cache_read_input_tokens", CACHE_CREATION_INPUT_TOKENS, CACHED_TOKENS, "prompt_cache_hit_tokens"};

    private static final ObjectMapper MAPPER = new ObjectMapper().enable(JsonParser.Feature.STRICT_DUPLICATE_DETECTION)
            .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS);

    private final AiRequestObservation.Attempt observation;

    private final boolean streaming;

    private final String protocol;

    private AiUsage snapshot = AiUsage.UNKNOWN;

    private final boolean inspectCompletion;

    private byte[] lineBuf = new byte[INITIAL_BUFFER_SIZE];

    private int lineLen;

    private boolean lineAscii = true;

    private byte[] dataBuf = new byte[INITIAL_BUFFER_SIZE];

    private int dataLen;

    private boolean dataAscii = true;

    private boolean hasData;

    private CharsetDecoder utf8Decoder;

    private String eventType = "";

    private boolean carriageReturn;

    private boolean stopped;

    private int eventBytes;

    AiUpstreamUsageTap(final AiRequestObservation.Attempt observation, final Map<String, List<String>> headers, final boolean stream) {
        this(observation, headers, stream, PROTOCOL_OPENAI_CHAT, true);
    }

    AiUpstreamUsageTap(final AiRequestObservation.Attempt observation, final Map<String, List<String>> headers, final boolean stream, final String protocol) {
        this(observation, headers, stream, protocol, PROTOCOL_OPENAI_CHAT.equals(protocol));
    }

    public AiUpstreamUsageTap(final AiRequestObservation.Attempt observation, final Map<String, List<String>> headers, final boolean stream, final boolean nativeChat) {
        this(observation, headers, stream, PROTOCOL_OPENAI_CHAT, nativeChat);
    }

    public AiUpstreamUsageTap(final AiRequestObservation.Attempt observation, final Map<String, List<String>> headers,
                              final boolean stream, final String protocol, final boolean nativeChat) {
        this.observation = observation;
        this.protocol = protocol;
        String rawContentType = header(headers, "Content-Type");
        int semicolon = rawContentType.indexOf(';');
        String contentType = (semicolon >= 0 ? rawContentType.substring(0, semicolon) : rawContentType).trim().toLowerCase(Locale.ROOT);
        streaming = contentType.isEmpty() ? stream : "text/event-stream".equals(contentType);
        inspectCompletion = nativeChat && streaming;
        if (inspectCompletion) {
            observation.streamEvidence(AiStreamCompletion.Evidence.PENDING);
        }
        String encoding = header(headers, "Content-Encoding");
        if (!encoding.isEmpty() && !"identity".equalsIgnoreCase(encoding)
                || !contentType.isEmpty() && !"text/event-stream".equals(contentType) && !"application/json".equals(contentType) && !contentType.endsWith("+json")) {
            unavailable(AiUsage.Status.UNSUPPORTED);
        }
        if (!SUPPORTED_PROTOCOLS.contains(protocol)) {
            unavailable(AiUsage.Status.UNSUPPORTED);
        }
    }

    public AiUpstreamResponse attach(final AiUpstreamResponse response) {
        return new AiUpstreamResponse(response.getStatusCode(), response.getHeaders(), response.getBody()
                .doOnNext(this::accept).doOnComplete(this::complete)
                .doOnError(ignored -> evidence(AiStreamCompletion.Evidence.TRANSPORT_FAILURE))
                .doOnCancel(() -> {
                    if (!stopped) {
                        evidence(AiStreamCompletion.Evidence.SOURCE_CANCELLED);
                    }
                }).doFinally(ignored -> clear()));
    }

    synchronized void accept(final byte[] bytes) {
        if (stopped || bytes.length == 0) {
            return;
        }
        try {
            if (!streaming) {
                acceptNonStreaming(bytes);
                return;
            }
            acceptStreaming(bytes);
        } catch (Exception ignored) {
            unavailable(AiUsage.Status.INVALID);
        }
    }

    private void acceptNonStreaming(final byte[] bytes) {
        if (bytes.length > MAX_BYTES - lineLen) {
            unavailable(AiUsage.Status.LIMIT_EXCEEDED);
            return;
        }
        appendLine(bytes, 0, bytes.length, false);
    }

    private void acceptStreaming(final byte[] bytes) throws java.io.IOException {
        int i = 0;
        final int len = bytes.length;
        while (i < len && !stopped) {
            if (carriageReturn && bytes[i] == '\n') {
                carriageReturn = false;
                i++;
                continue;
            }
            carriageReturn = false;
            final int start = i;
            boolean sliceAscii = true;
            while (i < len && bytes[i] != '\r' && bytes[i] != '\n') {
                if (bytes[i] < 0) {
                    sliceAscii = false;
                }
                i++;
            }
            final int sliceLen = i - start;
            if (i < len) {
                consumeCompletedLine(bytes, start, sliceLen, sliceAscii);
                carriageReturn = bytes[i++] == '\r';
            } else {
                consumePartialLine(bytes, start, sliceLen, sliceAscii);
            }
        }
    }

    private void consumeCompletedLine(final byte[] bytes, final int start, final int sliceLen, final boolean sliceAscii) throws java.io.IOException {
        if (eventBytes + sliceLen + 1 > MAX_BYTES) {
            unavailable(AiUsage.Status.LIMIT_EXCEEDED);
            return;
        }
        eventBytes += sliceLen + 1;
        if (lineLen == 0) {
            processLine(bytes, start, sliceLen, sliceAscii);
            return;
        }
        appendLine(bytes, start, sliceLen, sliceAscii);
        processLine(lineBuf, 0, lineLen, lineAscii);
        lineLen = 0;
        lineAscii = true;
    }

    private void consumePartialLine(final byte[] bytes, final int start, final int sliceLen, final boolean sliceAscii) {
        if (eventBytes + sliceLen > MAX_BYTES) {
            unavailable(AiUsage.Status.LIMIT_EXCEEDED);
            return;
        }
        eventBytes += sliceLen;
        appendLine(bytes, start, sliceLen, sliceAscii);
    }

    private void appendLine(final byte[] src, final int offset, final int length, final boolean ascii) {
        if (length == 0) {
            return;
        }
        if (lineLen + length > lineBuf.length) {
            lineBuf = grow(lineBuf, lineLen + length);
        }
        System.arraycopy(src, offset, lineBuf, lineLen, length);
        lineLen += length;
        if (!ascii) {
            lineAscii = false;
        }
    }

    private void appendData(final byte[] src, final int offset, final int length, final boolean ascii) {
        final int needed = dataLen + (hasData ? 1 : 0) + length;
        if (needed > dataBuf.length) {
            dataBuf = grow(dataBuf, needed);
        }
        if (hasData) {
            dataBuf[dataLen++] = '\n';
        }
        if (length > 0) {
            System.arraycopy(src, offset, dataBuf, dataLen, length);
            dataLen += length;
        }
        if (!ascii) {
            dataAscii = false;
        }
        hasData = true;
    }

    private static byte[] grow(final byte[] current, final int minCapacity) {
        int next = current.length;
        while (next < minCapacity) {
            next = next << 1;
        }
        return Arrays.copyOf(current, next);
    }

    private void processLine(final byte[] buf, final int offset, final int len, final boolean ascii) throws java.io.IOException {
        if (len == 0) {
            dispatch();
            eventType = "";
            eventBytes = 0;
            return;
        }
        if (!ascii) {
            validateUtf8(buf, offset, len);
        }
        if (matchesField(buf, offset, len, DATA_FIELD)) {
            final int fieldLen = DATA_FIELD.length();
            int valueOff = offset + (len == fieldLen ? fieldLen : fieldLen + 1);
            int valueLen = offset + len - valueOff;
            if (valueLen > 0 && buf[valueOff] == ' ') {
                valueOff++;
                valueLen--;
            }
            appendData(buf, valueOff, valueLen, ascii);
        } else if (matchesField(buf, offset, len, EVENT_FIELD)) {
            final int fieldLen = EVENT_FIELD.length();
            int valueOff = offset + (len == fieldLen ? fieldLen : fieldLen + 1);
            int valueLen = offset + len - valueOff;
            if (valueLen > 0 && buf[valueOff] == ' ') {
                valueOff++;
                valueLen--;
            }
            eventType = valueLen == 0 ? "" : decodeString(buf, valueOff, valueLen, ascii);
        }
    }

    private static boolean matchesField(final byte[] buf, final int offset, final int len, final String field) {
        final int fieldLen = field.length();
        if (len < fieldLen) {
            return false;
        }
        for (int i = 0; i < fieldLen; i++) {
            if (buf[offset + i] != (byte) field.charAt(i)) {
                return false;
            }
        }
        return len == fieldLen || buf[offset + fieldLen] == ':';
    }

    private String decodeString(final byte[] buf, final int offset, final int len, final boolean ascii) throws java.io.IOException {
        if (ascii) {
            return new String(buf, offset, len, StandardCharsets.ISO_8859_1);
        }
        return utf8Decoder().decode(ByteBuffer.wrap(buf, offset, len)).toString();
    }

    private void validateUtf8(final byte[] buf, final int offset, final int len) throws java.io.IOException {
        utf8Decoder().decode(ByteBuffer.wrap(buf, offset, len));
    }

    private CharsetDecoder utf8Decoder() {
        if (Objects.isNull(utf8Decoder)) {
            utf8Decoder = StandardCharsets.UTF_8.newDecoder()
                    .onMalformedInput(CodingErrorAction.REPORT)
                    .onUnmappableCharacter(CodingErrorAction.REPORT);
        } else {
            utf8Decoder.reset();
        }
        return utf8Decoder;
    }

    private void dispatch() throws java.io.IOException {
        if (!hasData) {
            return;
        }
        final int payloadLen = dataLen;
        dataLen = 0;
        dataAscii = true;
        hasData = false;
        if (isDoneMarker(dataBuf, payloadLen)) {
            evidence(AiStreamCompletion.Evidence.UPSTREAM_MARKER);
            stopped = true;
        } else if (!PROTOCOL_OPENAI_CHAT.equals(protocol) || needsChatCapture(dataBuf, payloadLen)) {
            capture(MAPPER.readTree(dataBuf, 0, payloadLen));
        }
    }

    private static boolean isDoneMarker(final byte[] buf, final int len) {
        if (len != DONE_BYTES.length) {
            return false;
        }
        for (int i = 0; i < len; i++) {
            if (buf[i] != DONE_BYTES[i]) {
                return false;
            }
        }
        return true;
    }

    // Most Chat deltas have no usage or finish reason. Validate those without allocating a tree.
    // A possible match still goes through capture so nested fields cannot be mistaken for provider metadata.
    private boolean needsChatCapture(final byte[] payload, final int length) throws java.io.IOException {
        try (JsonParser parser = MAPPER.createParser(payload, 0, length)) {
            if (parser.nextToken() != JsonToken.START_OBJECT) {
                return true;
            }
            while (Objects.nonNull(parser.nextToken())) {
                if (parser.getParsingContext().inRoot()) {
                    return Objects.nonNull(parser.nextToken());
                }
                if (parser.currentToken() == JsonToken.FIELD_NAME && isChatMetadata(parser.currentName())
                        && parser.nextToken() != JsonToken.VALUE_NULL) {
                    return true;
                }
            }
            return true;
        }
    }

    private boolean isChatMetadata(final String name) {
        return "usage".equals(name) || inspectCompletion && "finish_reason".equals(name);
    }

    synchronized void complete() {
        if (stopped) {
            return;
        }
        try {
            if (inspectCompletion) {
                if (lineLen > 0 || hasData) {
                    evidence(AiStreamCompletion.Evidence.INCOMPLETE);
                } else if (observation.streamCompletion().evidence() == AiStreamCompletion.Evidence.PENDING) {
                    evidence(AiStreamCompletion.Evidence.UNKNOWN);
                }
            }
            if (!streaming && lineLen > 0) {
                capture(MAPPER.readTree(lineBuf, 0, lineLen));
            }
        } catch (Exception ignored) {
            unavailable(AiUsage.Status.INVALID);
        } finally {
            clear();
        }
    }

    private void capture(final JsonNode root) {
        if (Objects.isNull(root) || !root.isObject()) {
            unavailable(AiUsage.Status.INVALID);
            return;
        }
        JsonNode envelope = root;
        boolean patch = false;
        if (PROTOCOL_OPENAI_RESPONSES.equals(protocol) && streaming) {
            if (!RESPONSES_TERMINAL_TYPES.contains(root.path("type").asText(eventType))) {
                return;
            }
            envelope = root.path("response");
        } else if (PROTOCOL_ANTHROPIC_MESSAGES.equals(protocol) && streaming) {
            String type = root.path("type").asText();
            if ("message_start".equals(type)) {
                envelope = root.path("message");
            } else if ("message_delta".equals(type)) {
                patch = true;
            } else {
                return;
            }
        }
        if (inspectCompletion && root.path("choices").isArray()) {
            for (JsonNode choice : root.path("choices")) {
                JsonNode finish = choice.get("finish_reason");
                if (Objects.nonNull(finish) && finish.isTextual() && !finish.textValue().isBlank()) {
                    evidence(AiStreamCompletion.Evidence.FINISH_REASON);
                    break;
                }
            }
        }
        JsonNode usage = envelope.get("usage");
        if (Objects.isNull(usage) || usage.isNull()) {
            if (PROTOCOL_OPENAI_RESPONSES.equals(protocol) || PROTOCOL_ANTHROPIC_MESSAGES.equals(protocol) && !patch) {
                snapshot = AiUsage.UNKNOWN;
                observation.usage(snapshot);
            }
            return;
        }
        if (!usage.isObject()) {
            unavailable(AiUsage.Status.INVALID);
            return;
        }
        captureUsage(usage, patch);
    }

    private void captureUsage(final JsonNode usage, final boolean patch) {
        final boolean chat = PROTOCOL_OPENAI_CHAT.equals(protocol);
        final String details = chat ? "prompt_tokens_details" : "input_tokens_details";
        for (String field : chat ? CHAT_USAGE_FIELDS : NATIVE_USAGE_FIELDS) {
            if (invalid(usage.get(field))) {
                unavailable(AiUsage.Status.INVALID);
                return;
            }
        }
        JsonNode breakdown = usage.get(details);
        if (Objects.nonNull(breakdown) && !breakdown.isNull() && (!breakdown.isObject() || invalid(breakdown.get(CACHED_TOKENS)))) {
            unavailable(AiUsage.Status.INVALID);
            return;
        }
        Map<String, Long> categories = categories(usage, breakdown, patch);
        if (Objects.isNull(categories)) {
            return;
        }
        final String input = chat ? "prompt_tokens" : "input_tokens";
        final String output = chat ? "completion_tokens" : "output_tokens";
        Long prompt = patch && !usage.has(input) ? snapshot.promptTokens() : count(usage.get(input));
        Long completion = patch && !usage.has(output) ? snapshot.completionTokens() : count(usage.get(output));
        Long total = patch && !usage.has("total_tokens") ? snapshot.totalTokens() : count(usage.get("total_tokens"));
        Long cached = PROTOCOL_ANTHROPIC_MESSAGES.equals(protocol) ? patch && !usage.has("cache_read_input_tokens")
                ? snapshot.cachedPromptTokens() : count(usage.get("cache_read_input_tokens")) : cached(usage, details);
        AiUsage.Status quality = Objects.isNull(prompt) && Objects.isNull(completion) && Objects.isNull(total)
                && Objects.isNull(cached) && categories.isEmpty() ? AiUsage.Status.UNKNOWN : AiUsage.Status.REPORTED;
        // OpenAI snapshots replace. Anthropic sparse cumulative patches replace present fields, never add counters.
        snapshot = new AiUsage(prompt, completion, total, cached, categories, quality);
        observation.usage(snapshot);
    }

    private Map<String, Long> categories(final JsonNode usage, final JsonNode breakdown, final boolean patch) {
        Map<String, Long> categories = patch ? new LinkedHashMap<>(snapshot.providerCounts()) : new LinkedHashMap<>();
        if (usage.has(CACHE_CREATION_INPUT_TOKENS)) {
            categories.remove(CACHE_CREATION_INPUT_TOKENS);
            Long value = count(usage.get(CACHE_CREATION_INPUT_TOKENS));
            if (Objects.nonNull(value)) {
                categories.put(CACHE_CREATION_INPUT_TOKENS, value);
            }
        }
        // Other billable provider units remain visible; a fixed input/output price cannot silently absorb them.
        JsonNode serverTools = usage.get("server_tool_use");
        if (Objects.nonNull(serverTools) && !serverTools.isNull()) {
            if (!serverTools.isObject()) {
                unavailable(AiUsage.Status.INVALID);
                return null;
            }
            var fields = serverTools.fields();
            while (fields.hasNext()) {
                var field = fields.next();
                if (!SERVER_TOOL_FIELDS.contains(field.getKey())) {
                    unavailable(AiUsage.Status.UNSUPPORTED);
                    return null;
                }
                if (invalid(field.getValue()) || categories.size() >= 32) {
                    unavailable(AiUsage.Status.INVALID);
                    return null;
                }
                Long value = count(field.getValue());
                if (Objects.nonNull(value)) {
                    categories.put("server_tool_use." + field.getKey(), value);
                }
            }
        }
        JsonNode cacheCreation = usage.get("cache_creation");
        if (Objects.nonNull(cacheCreation) && !cacheCreation.isNull()) {
            if (!cacheCreation.isObject()) {
                unavailable(AiUsage.Status.INVALID);
                return null;
            }
            for (String field : CACHE_CREATION_FIELDS) {
                if (invalid(cacheCreation.get(field))) {
                    unavailable(AiUsage.Status.INVALID);
                    return null;
                }
                Long value = count(cacheCreation.get(field));
                if (Objects.nonNull(value)) {
                    categories.put("cache_creation." + field, value);
                }
            }
        }
        if (Objects.nonNull(breakdown) && invalid(breakdown.get(CACHE_WRITE_TOKENS))) {
            unavailable(AiUsage.Status.INVALID);
            return null;
        }
        if (Objects.nonNull(breakdown)) {
            Long cacheWrite = count(breakdown.get(CACHE_WRITE_TOKENS));
            if (Objects.nonNull(cacheWrite)) {
                categories.put(CACHE_WRITE_TOKENS, cacheWrite);
            }
        }
        return extras(usage, categories);
    }

    private Map<String, Long> extras(final JsonNode usage, final Map<String, Long> categories) {
        var extra = usage.fields();
        while (extra.hasNext()) {
            var field = extra.next();
            if (field.getKey().endsWith("_tokens") && !KNOWN_TOKEN_FIELDS.contains(field.getKey())) {
                if (invalid(field.getValue()) || field.getKey().length() > 128 || categories.size() >= 32) {
                    unavailable(AiUsage.Status.INVALID);
                    return null;
                }
                Long value = count(field.getValue());
                if (Objects.nonNull(value)) {
                    categories.put(field.getKey(), value);
                }
            }
        }
        return categories;
    }

    private Long cached(final JsonNode usage, final String details) {
        Long result = count(usage.path(details).get(CACHED_TOKENS));
        if (Objects.nonNull(result)) {
            return result;
        }
        result = count(usage.get(CACHED_TOKENS));
        if (Objects.nonNull(result)) {
            return result;
        }
        return count(usage.get("prompt_cache_hit_tokens"));
    }

    private Long count(final JsonNode node) {
        return Objects.nonNull(node) && node.isIntegralNumber() && node.canConvertToLong() && node.longValue() >= 0 ? node.longValue() : null;
    }

    private boolean invalid(final JsonNode node) {
        return Objects.nonNull(node) && !node.isNull() && Objects.isNull(count(node));
    }

    private void unavailable(final AiUsage.Status status) {
        evidence(AiStreamCompletion.Evidence.UNKNOWN);
        observation.usage(new AiUsage(null, null, null, status));
        clear();
    }

    private void evidence(final AiStreamCompletion.Evidence value) {
        if (inspectCompletion) {
            observation.streamEvidence(value);
        }
    }

    private synchronized void clear() {
        stopped = true;
        eventType = "";
        lineLen = 0;
        lineAscii = true;
        dataLen = 0;
        dataAscii = true;
        hasData = false;
    }

    private String header(final Map<String, List<String>> headers, final String key) {
        for (Map.Entry<String, List<String>> entry : headers.entrySet()) {
            if (key.equalsIgnoreCase(entry.getKey())) {
                List<String> values = entry.getValue();
                if (Objects.nonNull(values) && !values.isEmpty()) {
                    return values.get(0);
                }
            }
        }
        return "";
    }
}
