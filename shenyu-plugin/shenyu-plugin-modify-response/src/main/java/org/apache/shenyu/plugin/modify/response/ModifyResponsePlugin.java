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

package org.apache.shenyu.plugin.modify.response;

import com.jayway.jsonpath.DocumentContext;
import com.jayway.jsonpath.JsonPath;
import com.jayway.jsonpath.PathNotFoundException;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.collections4.MapUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.impl.ModifyResponseRuleHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.utils.WebFluxResultUtils;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.modify.response.handler.ModifyResponsePluginDataHandler;
import org.reactivestreams.Publisher;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferLimitException;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.HttpStatusCode;
import org.springframework.http.MediaType;
import org.springframework.http.server.reactive.ServerHttpResponseDecorator;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.util.annotation.NonNull;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.nio.ByteBuffer;
import java.nio.charset.Charset;
import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.concurrent.atomic.AtomicLong;
import java.util.zip.GZIPInputStream;

/**
 * ModifyResponse plugin.
 */
public class ModifyResponsePlugin extends AbstractShenyuPlugin {

    /**
     * A rejected oversized response is logged at most once per interval, so a rule that
     * matches every request cannot flood the log.
     */
    private static final long REJECT_LOG_INTERVAL_MS = 60_000L;

    private static final AtomicLong LAST_REJECT_LOG_MS = new AtomicLong();

    private static final Logger LOG = LoggerFactory.getLogger(ModifyResponsePlugin.class);

    @Override
    protected Mono<Void> doExecute(final ServerWebExchange exchange, final ShenyuPluginChain chain, final SelectorData selector, final RuleData rule) {
        ShenyuContext shenyuContext = exchange.getAttribute(Constants.CONTEXT);
        Objects.requireNonNull(shenyuContext);
        ModifyResponseRuleHandle ruleHandle = ModifyResponsePluginDataHandler.CACHED_HANDLE.get().obtainHandle(CacheKeyUtils.INST.getKey(rule));
        if (Objects.isNull(ruleHandle)) {
            return chain.execute(exchange);
        }
        return chain.execute(exchange.mutate()
                .response(new ModifyResponseDecorator(exchange, ruleHandle, CacheKeyUtils.INST.getKey(rule))).build());
    }

    @Override
    public int getOrder() {
        return PluginEnum.MODIFY_RESPONSE.getCode();
    }

    @Override
    public String named() {
        return PluginEnum.MODIFY_RESPONSE.getName();
    }

    static class ModifyResponseDecorator extends ServerHttpResponseDecorator {

        private final ServerWebExchange exchange;

        private final ModifyResponseRuleHandle ruleHandle;

        private final String ruleKey;

        ModifyResponseDecorator(final ServerWebExchange exchange,
                                final ModifyResponseRuleHandle ruleHandle) {
            this(exchange, ruleHandle, null);
        }

        ModifyResponseDecorator(final ServerWebExchange exchange,
                                final ModifyResponseRuleHandle ruleHandle,
                                final String ruleKey) {
            super(exchange.getResponse());
            this.exchange = exchange;
            this.ruleHandle = ruleHandle;
            this.ruleKey = ruleKey;
        }

        @Override
        @NonNull
        public Mono<Void> writeWith(@NonNull final Publisher<? extends DataBuffer> body) {
            // Header rules can replace the charset before the first upstream buffer arrives.
            final String upstreamType = getHeaders().getFirst(HttpHeaders.CONTENT_TYPE);
            final boolean gzip = "gzip".equalsIgnoreCase(getHeaders().getFirst(HttpHeaders.CONTENT_ENCODING));
            modifyResponseHeadersAndStatus();
            if (!hasBodyModifications()) {
                return super.writeWith(body);
            }
            // Server-sent events stream forever, so buffering them would prevent the client from ever seeing a frame.
            if (isEventStream(upstreamType)) {
                LOG.debug("Bypassing body rewriting for an event-stream response");
                return super.writeWith(body);
            }
            // Flux.from forces the bounded collect path; DataBufferUtils.join skips the limit for a Mono body.
            final long maxBodySize = this.ruleHandle.getMaxBodySize();
            final Mono<DataBuffer> joined = maxBodySize > 0
                    ? DataBufferUtils.join(Flux.from(body), (int) Math.min(maxBodySize, Integer.MAX_VALUE))
                    : DataBufferUtils.join(body);
            return joined.flatMap(buffer -> {
                byte[] bytes = new byte[buffer.readableByteCount()];
                try {
                    buffer.read(bytes);
                } finally {
                    DataBufferUtils.release(buffer);
                }
                return rewriteBody(bytes, upstreamType, gzip);
            }).onErrorResume(DataBufferLimitException.class, error -> rejectOversizedBody());
        }

        private Mono<Void> rejectOversizedBody() {
            final long now = System.currentTimeMillis();
            final long previous = LAST_REJECT_LOG_MS.get();
            if (now - previous >= REJECT_LOG_INTERVAL_MS && LAST_REJECT_LOG_MS.compareAndSet(previous, now)) {
                LOG.warn("Response body exceeds the {} byte rewrite limit, rejecting it (rule {})",
                        this.ruleHandle.getMaxBodySize(), this.ruleKey);
            }
            // The upstream entity headers describe the body that is no longer written.
            final HttpHeaders responseHeaders = this.getDelegate().getHeaders();
            responseHeaders.remove(HttpHeaders.CONTENT_LENGTH);
            responseHeaders.remove(HttpHeaders.TRANSFER_ENCODING);
            responseHeaders.remove(HttpHeaders.CONTENT_ENCODING);
            if (!setStatusCode(HttpStatus.PAYLOAD_TOO_LARGE)) {
                LOG.debug("Response is already committed, keeping its status for an oversized rewrite");
            }
            return super.writeWith(Flux.empty());
        }

        private static boolean isEventStream(final String contentType) {
            if (Objects.isNull(contentType)) {
                return false;
            }
            try {
                return MediaType.TEXT_EVENT_STREAM.isCompatibleWith(MediaType.parseMediaType(contentType));
            } catch (IllegalArgumentException ex) {
                return false;
            }
        }

        private Mono<Void> rewriteBody(final byte[] bytes, final String upstreamType, final boolean gzip) {
            final String modified;
            try {
                String input = inputCharset(upstreamType).newDecoder().decode(ByteBuffer.wrap(gzip ? gunzip(bytes) : bytes)).toString();
                modified = modifyBody(input);
            } catch (Exception ex) {
                if (isJsonResponse()) {
                    return Mono.error(new ShenyuException("response modify failure. " + ex.getLocalizedMessage(), ex));
                }
                return super.writeWith(Mono.just(bufferFactory().wrap(bytes)));
            }
            if (gzip) {
                // The rewritten body is sent without compression.
                getHeaders().remove(HttpHeaders.CONTENT_ENCODING);
            }
            // Removing an absent header must still allow the framework default.
            return WebFluxResultUtils.rewrittenResult(exchange, modified, Objects.isNull(upstreamType));
        }

        private static byte[] gunzip(final byte[] bytes) throws IOException {
            try (GZIPInputStream input = new GZIPInputStream(new ByteArrayInputStream(bytes))) {
                return input.readAllBytes();
            }
        }

        private Charset inputCharset(final String upstreamType) {
            try {
                return Optional.ofNullable(upstreamType).map(MediaType::parseMediaType)
                        .map(MediaType::getCharset).orElse(StandardCharsets.UTF_8);
            } catch (IllegalArgumentException ex) {
                // A header rule may be repairing an unsupported or empty upstream charset.
                return StandardCharsets.UTF_8;
            }
        }

        @Override
        @NonNull
        public Mono<Void> writeAndFlushWith(@NonNull final Publisher<? extends Publisher<? extends DataBuffer>> body) {
            modifyResponseHeadersAndStatus();
            return super.writeAndFlushWith(body);
        }

        private void modifyResponseHeadersAndStatus() {
            HttpHeaders httpHeaders = new HttpHeaders();
            // add origin headers
            httpHeaders.addAll(this.getHeaders());

            // add new headers
            if (MapUtils.isNotEmpty(this.ruleHandle.getAddHeaders())) {
                Map<String, String> addHeaderMap = this.ruleHandle.getAddHeaders();
                addHeaderMap.forEach(httpHeaders::add);
            }

            // set new headers
            if (MapUtils.isNotEmpty(this.ruleHandle.getSetHeaders())) {
                Map<String, String> setHeaderMap = this.ruleHandle.getSetHeaders();
                setHeaderMap.forEach(httpHeaders::set);
            }

            // replace headers
            if (MapUtils.isNotEmpty(this.ruleHandle.getReplaceHeaderKeys())) {
                Map<String, String> replaceHeaderMap = this.ruleHandle.getReplaceHeaderKeys();
                replaceHeaderMap.forEach((key, value) -> {
                    List<String> values = httpHeaders.get(key);
                    // HttpHeaders is case-insensitive, so an equal or case-only-different
                    // target key would make the trailing remove drop the header entirely
                    if (Objects.nonNull(values) && !key.equalsIgnoreCase(value)) {
                        httpHeaders.addAll(value, values);
                        httpHeaders.remove(key);
                    }
                });
            }

            // remove headers
            if (CollectionUtils.isNotEmpty(this.ruleHandle.getRemoveHeaderKeys())) {
                Set<String> removeHeaderList = this.ruleHandle.getRemoveHeaderKeys();
                removeHeaderList.forEach(httpHeaders::remove);
            }

            // reset http status
            if (this.ruleHandle.getStatusCode() > 0) {
                this.setStatusCode(HttpStatusCode.valueOf(this.ruleHandle.getStatusCode()));
            }

            // reset http headers
            this.getDelegate().getHeaders().clear();
            this.getDelegate().getHeaders().putAll(httpHeaders);
        }

        private boolean hasBodyModifications() {
            return CollectionUtils.isNotEmpty(this.ruleHandle.getAddBodyKeys())
                    || CollectionUtils.isNotEmpty(this.ruleHandle.getReplaceBodyKeys())
                    || CollectionUtils.isNotEmpty(this.ruleHandle.getRemoveBodyKeys());
        }

        private boolean isJsonResponse() {
            String value = getHeaders().getFirst(HttpHeaders.CONTENT_TYPE);
            if (Objects.isNull(value)) {
                return false;
            }
            // Charset errors must not hide a malformed JSON response.
            MediaType contentType = MediaType.parseMediaType(value.split(";", 2)[0]);
            return MediaType.APPLICATION_JSON.isCompatibleWith(contentType)
                    || contentType.getSubtype().endsWith("+json");
        }

        private String modifyBody(final String jsonValue) {
            DocumentContext context = JsonPath.parse(jsonValue);
            if (CollectionUtils.isNotEmpty(this.ruleHandle.getAddBodyKeys())) {
                this.ruleHandle.getAddBodyKeys().forEach(info -> applyIfPathExists(() -> context.put(info.getPath(), info.getKey(), info.getValue())));
            }
            if (CollectionUtils.isNotEmpty(this.ruleHandle.getReplaceBodyKeys())) {
                this.ruleHandle.getReplaceBodyKeys().forEach(info -> applyIfPathExists(() -> context.renameKey(info.getPath(), info.getKey(), info.getValue())));
            }
            if (CollectionUtils.isNotEmpty(this.ruleHandle.getRemoveBodyKeys())) {
                this.ruleHandle.getRemoveBodyKeys().forEach(path -> applyIfPathExists(() -> context.delete(path)));
            }
            return context.jsonString();
        }

        private static void applyIfPathExists(final Runnable change) {
            try {
                change.run();
            } catch (PathNotFoundException ignored) {
                // Leave the body as it is, as a header rule does for a missing header.
            }
        }
    }
}
