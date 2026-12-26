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

package org.apache.shenyu.plugin.mcp.server.response;

import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.apache.shenyu.common.utils.GsonUtils;
import org.reactivestreams.Publisher;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatusCode;
import org.springframework.http.ResponseCookie;
import org.springframework.http.server.reactive.ServerHttpResponse;
import org.springframework.http.server.reactive.ServerHttpResponseDecorator;
import org.springframework.util.LinkedMultiValueMap;
import org.springframework.util.MultiValueMap;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.io.ByteArrayOutputStream;
import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;
import java.util.Objects;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.function.Supplier;

/**
 * Non-committing MCP response decorator for MCP server tool call execution.
 * Intercepts response body, headers, status code, cookies, and commit callbacks without
 * mutating or committing the original response, avoiding premature response commitment
 * for both SSE and Streamable HTTP transports while preserving each transport's
 * {@code responseTemplate} behavior.
 *
 * @since 2.7.0.2
 */
public class NonCommittingMcpResponseDecorator extends ServerHttpResponseDecorator {

    private static final Logger LOG = LoggerFactory.getLogger(NonCommittingMcpResponseDecorator.class);

    /**
     * Template placeholder pattern for variable substitution.
     */
    private static final String PLACEHOLDER_PREFIX = "${";

    private static final String PLACEHOLDER_SUFFIX = "}";

    private static final String CONTENT_TEMPLATE_KEY = "content";

    private static final String BODY_TEMPLATE_KEY = "body";

    private static final String BODY_ALL_PLACEHOLDER = "{{.}}";

    private static final String BODY_FIELD_PREFIX = "{{.";

    private static final String BODY_FIELD_SUFFIX = "}}";

    private static final int BODY_FIELD_PREFIX_LENGTH = BODY_FIELD_PREFIX.length();

    private static final int BODY_FIELD_SUFFIX_LENGTH = BODY_FIELD_SUFFIX.length();

    /**
     * Upper bound, in bytes, of the captured backend response for a single MCP tool result.
     * The captured result must be retained in full because the response future and the
     * template contract both require a complete result, so the budget keeps memory bounded
     * instead of growing with the upstream body.
     */
    private static final int MAX_CAPTURE_BYTES = 1024 * 1024;

    private final String sessionId;

    private final CompletableFuture<String> responseFuture;

    private final JsonObject responseTemplate;

    private final ResponseTemplateMode responseTemplateMode;

    /**
     * Accumulates the raw response bytes instead of per-chunk strings, so multi-byte UTF-8
     * sequences that span chunk boundaries are decoded correctly exactly once at completion.
     */
    private final ByteArrayOutputStream body = new ByteArrayOutputStream();

    private final HttpHeaders isolatedHeaders = new HttpHeaders();

    private final MultiValueMap<String, ResponseCookie> isolatedCookies = new LinkedMultiValueMap<>();

    private final AtomicBoolean committed = new AtomicBoolean(false);

    private volatile HttpStatusCode statusCode;

    /**
     * Set when the accumulated response exceeds {@link #MAX_CAPTURE_BYTES}; further chunks are
     * dropped and the response future is completed exceptionally with a deterministic error.
     */
    private volatile boolean captureLimitExceeded;

    /**
     * Constructs a new non-committing MCP response decorator using the Streamable HTTP
     * {@link ResponseTemplateMode#CONTENT} template contract.
     *
     * @param delegate         the underlying HTTP response delegate
     * @param sessionId        the MCP session identifier for correlation
     * @param responseFuture   the future to complete with processed response data
     * @param responseTemplate the JSON template for response transformation (nullable)
     */
    public NonCommittingMcpResponseDecorator(final ServerHttpResponse delegate,
                                             final String sessionId,
                                             final CompletableFuture<String> responseFuture,
                                             final JsonObject responseTemplate) {
        this(delegate, sessionId, responseFuture, responseTemplate, ResponseTemplateMode.CONTENT);
    }

    /**
     * Constructs a new non-committing MCP response decorator with an explicit template mode.
     *
     * @param delegate             the underlying HTTP response delegate
     * @param sessionId            the MCP session identifier for correlation
     * @param responseFuture       the future to complete with processed response data
     * @param responseTemplate     the JSON template for response transformation (nullable)
     * @param responseTemplateMode the template evaluation mode for this transport
     */
    public NonCommittingMcpResponseDecorator(final ServerHttpResponse delegate,
                                             final String sessionId,
                                             final CompletableFuture<String> responseFuture,
                                             final JsonObject responseTemplate,
                                             final ResponseTemplateMode responseTemplateMode) {
        super(delegate);
        this.sessionId = sessionId;
        this.responseFuture = responseFuture;
        this.responseTemplate = responseTemplate;
        this.responseTemplateMode = Objects.nonNull(responseTemplateMode)
                ? responseTemplateMode
                : ResponseTemplateMode.CONTENT;
        LOG.debug("Created non-committing MCP response decorator for session: {}, mode: {}",
                sessionId, this.responseTemplateMode);
    }

    @Override
    public Mono<Void> writeWith(final Publisher<? extends DataBuffer> body) {
        LOG.debug("Processing writeWith for session: {}", sessionId);

        return Flux.from(body)
                .doOnDiscard(DataBuffer.class, DataBufferUtils::release)
                .doOnNext(this::appendBuffer)
                .doOnComplete(this::finishResponse)
                .then()
                .doOnSuccess(aVoid -> LOG.debug("Successfully completed writeWith for session: {}", sessionId))
                .doOnError(error -> handleProcessingError("writeWith", error));
    }

    @Override
    public Mono<Void> writeAndFlushWith(final Publisher<? extends Publisher<? extends DataBuffer>> body) {
        LOG.debug("Processing writeAndFlushWith for session: {}", sessionId);

        return Flux.from(body)
                .concatMap(Flux::from)
                .doOnDiscard(DataBuffer.class, DataBufferUtils::release)
                .doOnNext(this::appendBuffer)
                .doOnComplete(this::finishResponse)
                .then()
                .doOnSuccess(aVoid -> LOG.debug("Successfully completed writeAndFlushWith for session: {}", sessionId))
                .doOnError(error -> handleProcessingError("writeAndFlushWith", error));
    }

    /**
     * Returns an isolated header map so downstream writers never mutate the caller response.
     *
     * @return the isolated response headers
     */
    @Override
    public HttpHeaders getHeaders() {
        return isolatedHeaders;
    }

    /**
     * Returns an isolated cookie map so downstream writers never mutate the caller response.
     *
     * @return the isolated response cookies
     */
    @Override
    public MultiValueMap<String, ResponseCookie> getCookies() {
        return isolatedCookies;
    }

    /**
     * Records a cookie in the isolated cookie map while capture is still open.
     *
     * @param cookie the cookie to add
     */
    @Override
    public void addCookie(final ResponseCookie cookie) {
        if (Objects.nonNull(cookie) && !committed.get()) {
            isolatedCookies.add(cookie.getName(), cookie);
        }
    }

    /**
     * Records a status code on this isolated decorator while capture is still open.
     * Null status values are rejected to preserve {@link ServerHttpResponse} semantics.
     *
     * @param status the status code to set
     * @return true if accepted, false if null or capture has already finished
     */
    @Override
    public boolean setStatusCode(final HttpStatusCode status) {
        if (Objects.isNull(status) || committed.get()) {
            return false;
        }
        this.statusCode = status;
        return true;
    }

    @Override
    public HttpStatusCode getStatusCode() {
        return statusCode;
    }

    /**
     * Records a raw status code on this isolated decorator while capture is still open.
     * Null values are rejected to preserve {@link ServerHttpResponse} semantics.
     *
     * @param value the HTTP status code integer
     * @return true if accepted, false if null or capture has already finished
     * @deprecated in favor of {@link #setStatusCode(HttpStatusCode)}
     */
    @Override
    @Deprecated
    @SuppressWarnings("deprecation")
    public boolean setRawStatusCode(final Integer value) {
        if (Objects.isNull(value) || committed.get()) {
            return false;
        }
        this.statusCode = HttpStatusCode.valueOf(value);
        return true;
    }

    /**
     * Returns the isolated HTTP status code value if set.
     *
     * @return the HTTP status code value or null
     * @deprecated in favor of {@link #getStatusCode()}
     */
    @Override
    @Deprecated
    @SuppressWarnings("deprecation")
    public Integer getRawStatusCode() {
        return Objects.nonNull(statusCode) ? statusCode.value() : null;
    }

    /**
     * Ignores downstream commit hooks so the underlying HTTP response remains uncommitted
     * for {@code McpServerPlugin} to finalize independently.
     *
     * @param action the ignored commit hook
     */
    @Override
    public void beforeCommit(final Supplier<? extends Mono<Void>> action) {
        // Non-committing: ignore commit hooks so the caller response stays untouched.
    }

    /**
     * Reports whether this decorator has completed capturing the tool response body
     * (after {@code writeWith}, {@code writeAndFlushWith}, or {@code setComplete}).
     * Once true, further status and cookie updates on this decorator are ignored while
     * the underlying delegate response remains uncommitted.
     *
     * @return true once response capture has completed on this decorator
     */
    @Override
    public boolean isCommitted() {
        return committed.get();
    }

    @Override
    public Mono<Void> setComplete() {
        LOG.debug("Completing response for session: {}", sessionId);
        finishResponse();
        // Non-committing: do not write to the underlying response.
        return Mono.empty();
    }

    /**
     * Appends a data buffer chunk to the accumulated response bytes as it is emitted,
     * so that chunks are processed incrementally instead of being buffered as a list first.
     *
     * <p>The raw bytes are retained (never decoded per chunk) so that multi-byte UTF-8
     * sequences spanning chunk boundaries stay intact until the single decode at completion.
     * Once {@link #MAX_CAPTURE_BYTES} would be exceeded, remaining chunks are dropped and the
     * over-limit state is recorded for deterministic failure. The buffer is always released.
     *
     * @param buffer the emitted data buffer chunk
     */
    private void appendBuffer(final DataBuffer buffer) {
        try {
            synchronized (body) {
                if (captureLimitExceeded) {
                    return;
                }
                try (DataBuffer.ByteBufferIterator iterator = buffer.readableByteBuffers()) {
                    while (iterator.hasNext()) {
                        final ByteBuffer byteBuffer = iterator.next().asReadOnlyBuffer();
                        final int remainingCapacity = MAX_CAPTURE_BYTES - body.size();
                        if (byteBuffer.remaining() > remainingCapacity) {
                            captureLimitExceeded = true;
                            LOG.warn("Response body for session {} exceeds the {} byte capture limit",
                                    sessionId, MAX_CAPTURE_BYTES);
                            return;
                        }
                        final byte[] bytes = new byte[byteBuffer.remaining()];
                        byteBuffer.get(bytes);
                        body.write(bytes, 0, bytes.length);
                    }
                }
            }
        } finally {
            DataBufferUtils.release(buffer);
        }
    }

    /**
     * Completes the response future with the accumulated response data after all chunks have
     * been received. Decodes the accumulated bytes exactly once, applies the response template
     * and completes the response future. Completing is idempotent: if the future is already
     * done, this is a no-op. When the capture limit was exceeded the future is completed
     * exceptionally with a deterministic error instead of returning a truncated result.
     */
    private void finishResponse() {
        committed.compareAndSet(false, true);
        if (responseFuture.isDone()) {
            return;
        }
        if (captureLimitExceeded) {
            responseFuture.completeExceptionally(
                    new IllegalStateException("MCP response exceeds the 1 MiB capture limit"));
            return;
        }
        final byte[] responseBytes;
        synchronized (body) {
            responseBytes = body.toByteArray();
        }
        // Single decode across the whole payload preserves UTF-8 sequences split across chunks.
        final String responseBody = new String(responseBytes, StandardCharsets.UTF_8);
        LOG.debug("Captured response data for session {}, length: {} chars", sessionId, responseBody.length());

        try {
            final String processedResponse = processResponse(responseBody);
            LOG.debug("Processed response for session {}, final length: {} chars", sessionId, processedResponse.length());

            // Complete the future with processed response without writing to original response
            responseFuture.complete(processedResponse);

        } catch (Exception e) {
            LOG.error("Error processing response data for session {}: {}", sessionId, e.getMessage(), e);
            responseFuture.completeExceptionally(e);
        }
    }

    /**
     * Handles processing errors by logging and completing the future exceptionally.
     *
     * @param operation the operation that failed
     * @param error     the error that occurred
     */
    private void handleProcessingError(final String operation, final Throwable error) {
        LOG.error("Error in {} operation for session {}: {}", operation, sessionId, error.getMessage(), error);
        responseFuture.completeExceptionally(error);
    }

    /**
     * Processes response data by applying response template transformations.
     * If no response template is configured, returns the original response body unchanged.
     * If a template is provided, attempts to parse the response as JSON and apply template
     * transformations including placeholder substitution.
     *
     * @param responseBody the original response body to process
     * @return the processed response body
     */
    private String processResponse(final String responseBody) {
        try {
            if (Objects.isNull(responseTemplate) || responseTemplate.size() == 0) {
                return responseBody;
            }
            if (ResponseTemplateMode.BODY == responseTemplateMode) {
                return responseTemplate.has(BODY_TEMPLATE_KEY)
                        ? applyBodyTemplate(responseBody)
                        : responseBody;
            }

            // Attempt to parse response as JSON for template processing
            final JsonObject responseJson = parseResponseAsJson(responseBody);
            if (Objects.isNull(responseJson)) {
                LOG.debug("Response is not valid JSON for session: {}, returning unchanged", sessionId);
                return responseBody;
            }

            // Apply response template transformations
            return applyResponseTemplate(responseJson);

        } catch (Exception e) {
            LOG.error("Error applying response template for session {}: {}", sessionId, e.getMessage());
            return responseBody;
        }
    }

    /**
     * Attempts to parse the response body as JSON.
     *
     * @param responseBody the response body to parse
     * @return the parsed JSON object, or null if parsing fails
     */
    private JsonObject parseResponseAsJson(final String responseBody) {
        try {
            return GsonUtils.getInstance().fromJson(responseBody, JsonObject.class);
        } catch (Exception e) {
            LOG.debug("Failed to parse response as JSON for session: {}", sessionId);
            return null;
        }
    }

    /**
     * Applies response template transformations to the parsed JSON response.
     *
     * @param responseJson the parsed JSON response data
     * @return the transformed response as JSON string
     */
    private String applyResponseTemplate(final JsonObject responseJson) {
        final JsonObject processedResponse = new JsonObject();

        if (responseTemplate.has(CONTENT_TEMPLATE_KEY)) {
            final JsonObject contentTemplate = responseTemplate.getAsJsonObject(CONTENT_TEMPLATE_KEY);
            final JsonObject content = buildContentFromTemplate(contentTemplate, responseJson);
            processedResponse.add(CONTENT_TEMPLATE_KEY, content);
        } else {
            // If no specific template structure, return original response
            return GsonUtils.getInstance().toJson(responseJson);
        }

        return GsonUtils.getInstance().toJson(processedResponse);
    }

    /**
     * Applies body template transformations supporting {@code {{.}}} and {@code {{.field}}}.
     *
     * @param responseBody the raw response body
     * @return the transformed response body or original body on fallback
     */
    private String applyBodyTemplate(final String responseBody) {
        final JsonElement bodyTemplate = responseTemplate.get(BODY_TEMPLATE_KEY);
        if (Objects.isNull(bodyTemplate) || !bodyTemplate.isJsonPrimitive()) {
            return responseBody;
        }
        final String template = bodyTemplate.getAsString();
        if (BODY_ALL_PLACEHOLDER.equals(template)) {
            return responseBody;
        }
        if (!template.startsWith(BODY_FIELD_PREFIX) || !template.endsWith(BODY_FIELD_SUFFIX)) {
            return responseBody;
        }
        final String field = template.substring(
                BODY_FIELD_PREFIX_LENGTH, template.length() - BODY_FIELD_SUFFIX_LENGTH).trim();
        if (field.isEmpty()) {
            return responseBody;
        }
        final JsonElement parsed = JsonParser.parseString(responseBody);
        if (parsed.isJsonObject() && parsed.getAsJsonObject().has(field)) {
            return parsed.getAsJsonObject().get(field).toString();
        }
        return responseBody;
    }

    /**
     * Builds content object from template and response data.
     *
     * @param contentTemplate the content template configuration
     * @param responseData    the response data for placeholder substitution
     * @return the built content JSON object
     */
    private JsonObject buildContentFromTemplate(final JsonObject contentTemplate, final JsonObject responseData) {
        final JsonObject content = new JsonObject();

        if (contentTemplate.has("type")) {
            content.addProperty("type", contentTemplate.get("type").getAsString());
        }

        if (contentTemplate.has("text")) {
            final String textTemplate = contentTemplate.get("text").getAsString();
            final String processedText = applyPlaceholderSubstitution(textTemplate, responseData);
            content.addProperty("text", processedText);
        }

        return content;
    }

    /**
     * Applies placeholder substitution to a text template using response data.
     * Supports simple placeholder format: ${fieldName}
     *
     * @param template     the text template containing placeholders
     * @param responseData the JSON object containing substitution values
     * @return the text with placeholders replaced by actual values
     */
    private String applyPlaceholderSubstitution(final String template, final JsonObject responseData) {
        if (Objects.isNull(responseData)) {
            return template;
        }

        String result = template;

        for (String key : responseData.keySet()) {
            final String placeholder = PLACEHOLDER_PREFIX + key + PLACEHOLDER_SUFFIX;
            if (result.contains(placeholder)) {
                final String value = responseData.get(key).isJsonPrimitive()
                        ? responseData.get(key).getAsString()
                        : responseData.get(key).toString();
                result = result.replace(placeholder, value);
            }
        }

        return result;
    }

    /**
     * Template evaluation mode selecting the legacy per-transport {@code responseTemplate} contract.
     */
    public enum ResponseTemplateMode {

        /**
         * Streamable HTTP contract: applies {@code content} templates only.
         */
        CONTENT,

        /**
         * SSE contract: applies {@code body} templates only.
         */
        BODY
    }
} 
