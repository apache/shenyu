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

package org.apache.shenyu.plugin.api.utils;

import org.apache.shenyu.common.utils.ObjectTypeUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.failure.GatewayFailure;
import org.apache.shenyu.plugin.api.failure.GatewayFailureMapping;
import org.apache.shenyu.plugin.api.failure.GatewayFailurePresentation;
import org.apache.shenyu.plugin.api.exception.ResponsiveException;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResultEnum;
import org.apache.shenyu.plugin.api.result.ShenyuResultWrap;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.http.HttpHeaders;
import org.springframework.http.InvalidMediaTypeException;
import org.springframework.http.MediaType;
import org.springframework.http.HttpStatusCode;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.nio.ByteBuffer;
import java.nio.CharBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.Charset;
import java.nio.charset.StandardCharsets;
import java.util.Objects;
import java.util.Optional;
import java.util.regex.Pattern;

/**
 * The type Shenyu result utils.
 */
public final class WebFluxResultUtils {

    public static final String OUTPUT_STARTED_ATTRIBUTE = WebFluxResultUtils.class.getName() + ".outputStarted";

    /**
     * result utils log.
     */
    private static final Logger LOG = LoggerFactory.getLogger(WebFluxResultUtils.class);

    // Match charset parameters outside quoted values when Spring cannot resolve the declared charset.
    private static final Pattern CHARSET_PARAMETER = Pattern.compile("(?i)(;\\s*charset\\s*=\\s*)(\"[^\"]*\"|[^;\"]*)(?=(?:[^\"]*\"[^\"]*\")*[^\"]*$)");

    private WebFluxResultUtils() {
    }

    /**
     * Response result.
     * An existing response content type takes precedence over the result's default.
     * Set the response content type before calling this method and do not change it afterward.
     * Text responses use the declared charset when it can encode the entire result without loss.
     * Missing, unsupported or unsuitable charsets fall back to UTF-8 with a matching content type.
     * Other responses, including JSON, use UTF-8 with a matching charset parameter.
     * Pre-encoded byte arrays and their existing content types are written unchanged.
     * Malformed Unicode that cannot be encoded as UTF-8 produces a reactive error.
     *
     * @param exchange the exchange
     * @param result   the result
     * @return the result
     */
    public static Mono<Void> result(final ServerWebExchange exchange, final Object result) {
        return result(exchange, result, true);
    }

    private static Mono<Void> result(final ServerWebExchange exchange, final Object result, final boolean inheritContentType) {
        if (Objects.isNull(result)) {
            return Mono.empty();
        }
        return Mono.defer(() -> {
            if (exchange.getResponse().isCommitted() || !claim(exchange)) {
                return Mono.error(new IllegalStateException("Response output already started"));
            }
            return writeClaimedResult(exchange, () -> result, inheritContentType);
        });
    }

    /**
     * Writes a body rewritten by a response decorator that intercepted the claimed write.
     * @param exchange the exchange whose write is already claimed
     * @param result the rewritten result
     * @return the response write
     */
    public static Mono<Void> rewrittenResult(final ServerWebExchange exchange, final Object result) {
        if (Objects.isNull(result)) {
            return Mono.empty();
        }
        return Mono.defer(() -> {
            if (exchange.getResponse().isCommitted()) {
                return Mono.error(new IllegalStateException("Response output already started"));
            }
            if (!exchange.getAttributes().containsKey(OUTPUT_STARTED_ATTRIBUTE) && !claim(exchange)) {
                return Mono.error(new IllegalStateException("Response output already started"));
            }
            return writeClaimedResult(exchange, () -> result, true);
        });
    }

    /**
     * Write a rewritten upstream body as bytes using the final response headers.
     * Unlike gateway-generated JSON, upstream bodies can have an explicit non-UTF-8 encoding.
     *
     * @param exchange the current exchange
     * @param body the rewritten upstream body
     * @param inheritContentType whether to supply a default when the header is missing
     * @return completion of the response write
     */
    public static Mono<Void> rewrittenResult(final ServerWebExchange exchange, final String body, final boolean inheritContentType) {
        return Mono.defer(() -> {
            if (exchange.getResponse().isCommitted()) {
                return Mono.error(new IllegalStateException("Response output already started"));
            }
            if (!exchange.getAttributes().containsKey(OUTPUT_STARTED_ATTRIBUTE) && !claim(exchange)) {
                return Mono.error(new IllegalStateException("Response output already started"));
            }
            return writeClaimedResult(exchange, () -> encodeResponse(exchange.getResponse().getHeaders(), body, true), inheritContentType);
        });
    }

    private static Mono<Void> writeClaimedResult(final ServerWebExchange exchange, final BodySupplier factory, final boolean inheritContentType) {
        final byte[] bytes;
        try {
            Object result = factory.get();
            if (Objects.isNull(result)) {
                return Mono.empty();
            }
            bytes = prepareBody(exchange, result, inheritContentType);
        } catch (RuntimeException | CharacterCodingException exception) {
            if (!exchange.getResponse().isCommitted()) {
                exchange.getAttributes().remove(OUTPUT_STARTED_ATTRIBUTE, Boolean.TRUE);
            }
            return Mono.error(exception);
        }
        // A write failure may follow partial output. Only preparation failures can release the claim.
        return exchange.getResponse().writeWith(Mono.just(exchange.getResponse()
                .bufferFactory().wrap(bytes))
                .doOnNext(data -> exchange.getResponse().getHeaders().setContentLength(data.readableByteCount())));
    }

    private static boolean claim(final ServerWebExchange exchange) {
        return Objects.isNull(exchange.getAttributes().putIfAbsent(OUTPUT_STARTED_ATTRIBUTE, Boolean.TRUE));
    }

    private static byte[] prepareBody(final ServerWebExchange exchange, final Object result, final boolean inheritContentType) throws CharacterCodingException {
        final ShenyuResult<?> shenyuResult = ShenyuResultWrap.shenyuResult();
        Object resultData = shenyuResult.format(exchange, result);
        if (inheritContentType && Objects.isNull(exchange.getResponse().getHeaders().getFirst(HttpHeaders.CONTENT_TYPE))) {
            // basic data use text/plain
            MediaType mediaType = MediaType.TEXT_PLAIN;
            if (!ObjectTypeUtils.isBasicType(result)) {
                mediaType = shenyuResult.contentType(exchange, resultData);
            }
            exchange.getResponse().getHeaders().setContentType(mediaType);
        }
        final Object responseData = shenyuResult.result(exchange, resultData);
        Objects.requireNonNull(responseData);
        return responseData instanceof byte[] ? (byte[]) responseData
                : encodeResponse(exchange.getResponse().getHeaders(), responseData.toString(), false);
    }

    private static byte[] encodeResponse(final HttpHeaders headers, final String body, final boolean rewritten) throws CharacterCodingException {
        MediaType contentType = resolveContentType(headers);
        // Gateway-generated JSON stays UTF-8 (RFC 8259).
        Charset charset = Optional.ofNullable(contentType)
                .filter(mediaType -> rewritten || MediaType.TEXT_PLAIN.getType().equalsIgnoreCase(mediaType.getType()))
                .map(MediaType::getCharset).orElse(StandardCharsets.UTF_8);
        ByteBuffer encoded;
        try {
            // CharsetEncoder reports unmappable and malformed input instead of silently replacing it.
            encoded = charset.newEncoder().encode(CharBuffer.wrap(body));
        } catch (CharacterCodingException | UnsupportedOperationException ex) {
            charset = StandardCharsets.UTF_8;
            encoded = charset.newEncoder().encode(CharBuffer.wrap(body));
        }
        if (Objects.nonNull(contentType) && !charset.equals(contentType.getCharset())
                && (!rewritten || Objects.nonNull(contentType.getCharset()))) {
            headers.setContentType(new MediaType(contentType, charset));
        }
        byte[] bytes = new byte[encoded.remaining()];
        encoded.get(bytes);
        return bytes;
    }

    private static MediaType resolveContentType(final HttpHeaders headers) {
        try {
            return headers.getContentType();
        } catch (InvalidMediaTypeException ex) {
            // Repair only charset values; Spring still validates the media type and all other parameters.
            String value = headers.getFirst(HttpHeaders.CONTENT_TYPE);
            MediaType contentType = MediaType.parseMediaType(CHARSET_PARAMETER.matcher(value).replaceAll("$1UTF-8"));
            headers.setContentType(contentType);
            return contentType;
        }
    }

    /**
     * get no selector result.
     *
     * @param pluginName the plugin name
     * @param exchange   the exchange
     * @return the mono
     */
    public static Mono<Void> noSelectorResult(final String pluginName, final ServerWebExchange exchange) {
        LOG.error("can not match selector data: {} , path is {}", pluginName, exchange.getRequest().getURI().getRawPath());
        return failureResult(exchange, failure(exchange, GatewayFailure.Reason.SELECTOR_MISS, GatewayFailure.Stage.SELECTOR_MATCH, pluginName),
                null, ShenyuResultEnum.SELECTOR_NOT_FOUND.getCode(), pluginName + ":" + ShenyuResultEnum.SELECTOR_NOT_FOUND.getMsg(), null);
    }

    /**
     * get no rule result.
     *
     * @param pluginName the plugin name
     * @param exchange   the exchange
     * @return the mono
     */
    public static Mono<Void> noRuleResult(final String pluginName, final ServerWebExchange exchange) {
        LOG.error("can not match rule data: {} , path is {}", pluginName, exchange.getRequest().getURI().getRawPath());
        return failureResult(exchange, failure(exchange, GatewayFailure.Reason.RULE_MISS, GatewayFailure.Stage.RULE_MATCH, pluginName),
                null, ShenyuResultEnum.RULE_NOT_FOUND.getCode(), pluginName + ":" + ShenyuResultEnum.RULE_NOT_FOUND.getMsg(), null);
    }

    /**
     * Construct HTTP-facing facts from an adopted local owner, never from request headers or payloads.
     * @param exchange current response ownership
     * @param reason explicit reason
     * @param stage adopted owner
     * @param plugin local plugin identity
     * @return immutable classification
     */
    public static GatewayFailure failure(final ServerWebExchange exchange, final GatewayFailure.Reason reason,
                                         final GatewayFailure.Stage stage, final String plugin) {
        ShenyuContext context = exchange.getAttribute(Constants.CONTEXT);
        GatewayFailure.Protocol protocol = Objects.isNull(context) ? GatewayFailure.Protocol.UNKNOWN
                : "http".equals(context.getRpcType()) ? GatewayFailure.Protocol.HTTP : GatewayFailure.Protocol.HTTP_BRIDGE;
        boolean started = exchange.getResponse().isCommitted() || exchange.getAttributes().containsKey(OUTPUT_STARTED_ATTRIBUTE);
        return new GatewayFailure(reason, stage, protocol, started ? GatewayFailure.Output.STARTED_OR_COMMITTED : GatewayFailure.Output.BEFORE_ERROR_WRITE, plugin);
    }

    /**
     * Claim the existing result writer once before applying a presentation. Internal causes never enter mapper facts.
     * @param exchange error response
     * @param facts body-free classification
     * @param legacyStatus old status assignment, null preserves the historical unset status
     * @param legacyCode old result code
     * @param legacyMessage old public message, retained only for compatibility
     * @param cause internal propagation when output already started, nullable for a direct rejection
     * @return the existing error write, or original error after commitment/cancellation
     */
    public static Mono<Void> failureResult(final ServerWebExchange exchange, final GatewayFailure facts, final HttpStatusCode legacyStatus,
                                           final int legacyCode, final String legacyMessage, final Throwable cause) {
        return Mono.defer(() -> {
            exchange.getAttributes().put(GatewayFailureMapping.FACTS_ATTRIBUTE, facts);
            if (facts.reason() == GatewayFailure.Reason.CANCELLATION || exchange.getResponse().isCommitted() || !claim(exchange)) {
                return Objects.isNull(cause) ? Mono.empty() : Mono.error(cause);
            }
            Optional<GatewayFailurePresentation> selected = GatewayFailureMapping.current().select(facts);
            if (selected.isPresent()) {
                var presentation = selected.get();
                exchange.getResponse().setStatusCode(HttpStatusCode.valueOf(presentation.status()));
                return presentation.emptyBody() ? exchange.getResponse().setComplete()
                        : writeClaimedResult(exchange, () -> ShenyuResultWrap.error(exchange, presentation.code(), presentation.message(), null), true);
            }
            if (Objects.nonNull(legacyStatus)) {
                exchange.getResponse().setStatusCode(legacyStatus);
            }
            return writeClaimedResult(exchange, () -> ShenyuResultWrap.error(exchange, legacyCode, legacyMessage, null), true);
        });
    }

    /**
     * get failed result.
     *
     * @param responsiveException responsiveException
     * @return the mono.
     */
    public static Mono<Void> failedResult(final ResponsiveException responsiveException) {
        return failedResult(responsiveException.getCode(),
                responsiveException.getMessage(),
                responsiveException.getWebExchange());
    }

    /**
     * get failed result.
     *
     * @param code     code
     * @param reason   reason
     * @param exchange exchange
     * @return the mono.
     */
    public static Mono<Void> failedResult(final int code, final String reason, final ServerWebExchange exchange) {
        Object error = ShenyuResultWrap.error(exchange, code, reason, null);
        return WebFluxResultUtils.result(exchange, error);
    }

    @FunctionalInterface
    private interface BodySupplier {

        Object get() throws CharacterCodingException;
    }

}
