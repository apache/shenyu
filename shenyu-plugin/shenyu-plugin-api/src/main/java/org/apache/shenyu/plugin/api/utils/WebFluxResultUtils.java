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
import org.apache.shenyu.plugin.api.exception.ResponsiveException;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResultEnum;
import org.apache.shenyu.plugin.api.result.ShenyuResultWrap;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.http.HttpHeaders;
import org.springframework.http.InvalidMediaTypeException;
import org.springframework.http.MediaType;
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
        final byte[] bytes;
        try {
            bytes = responseData instanceof byte[] ? (byte[]) responseData
                    : encodeResponse(exchange.getResponse().getHeaders(), responseData.toString(), false);
        } catch (CharacterCodingException ex) {
            return Mono.error(ex);
        }
        return exchange.getResponse().writeWith(Mono.just(exchange.getResponse()
                .bufferFactory().wrap(bytes))
                .doOnNext(data -> exchange.getResponse().getHeaders().setContentLength(data.readableByteCount())));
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
        try {
            byte[] bytes = encodeResponse(exchange.getResponse().getHeaders(), body, true);
            return result(exchange, bytes, inheritContentType);
        } catch (CharacterCodingException ex) {
            return Mono.error(ex);
        }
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
        Object error = ShenyuResultWrap.error(exchange, ShenyuResultEnum.SELECTOR_NOT_FOUND.getCode(), pluginName + ":" + ShenyuResultEnum.SELECTOR_NOT_FOUND.getMsg(), null);
        return WebFluxResultUtils.result(exchange, error);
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
        Object error = ShenyuResultWrap.error(exchange, ShenyuResultEnum.RULE_NOT_FOUND.getCode(), pluginName + ":" + ShenyuResultEnum.RULE_NOT_FOUND.getMsg(), null);
        return WebFluxResultUtils.result(exchange, error);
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

}
