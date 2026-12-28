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

package org.apache.shenyu.plugin.logging.common.body;

import org.apache.commons.lang3.StringUtils;
import org.apache.commons.lang3.math.NumberUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.common.utils.DateUtils;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResultWrap;
import org.apache.shenyu.plugin.base.utils.MediaTypeUtils;
import org.apache.shenyu.plugin.logging.common.collector.LogCollector;
import org.apache.shenyu.plugin.logging.common.config.GenericGlobalConfig;
import org.apache.shenyu.plugin.logging.common.constant.GenericLoggingConstant;
import org.apache.shenyu.plugin.logging.common.entity.ShenyuRequestLog;
import org.apache.shenyu.plugin.logging.common.utils.LogCollectUtils;
import org.apache.shenyu.plugin.logging.desensitize.api.matcher.KeyWordMatch;
import org.reactivestreams.Publisher;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.HttpStatusCode;
import org.springframework.http.MediaType;
import org.springframework.http.server.reactive.ServerHttpResponse;
import org.springframework.http.server.reactive.ServerHttpResponseDecorator;
import org.springframework.web.server.ResponseStatusException;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.SignalType;
import reactor.util.annotation.NonNull;

import java.net.URI;
import java.net.URL;
import java.nio.charset.StandardCharsets;
import java.time.LocalDateTime;
import java.time.format.DateTimeFormatter;
import java.util.List;
import java.util.Objects;
import java.util.Set;

/**
 * decorate ServerHttpResponse for read body.
 */
public class LoggingServerHttpResponse<L extends ShenyuRequestLog> extends ServerHttpResponseDecorator {

    private static final Logger LOG = LoggerFactory.getLogger(LoggingServerHttpResponse.class);

    private static final DateTimeFormatter DATE_TIME_FORMATTER = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss.SSS");

    private final L logInfo;

    private ServerWebExchange exchange;

    private final LogCollector<L> logCollector;

    private final boolean desensitized;

    private final String dataDesensitizeAlg;

    private final KeyWordMatch keyWordMatch;

    private final int maxResponseBody;

    private final Set<String> maskedHeaders;

    /**
     * Constructor LoggingServerHttpResponse.
     *
     * @param delegate delegate ServerHttpResponse
     * @param logInfo access log
     * @param logCollector LogCollector instance
     * @param desensitized desensitize flag
     * @param keyWordSet user keyword set
     * @param dataDesensitizeAlg desensitize function
     */
    public LoggingServerHttpResponse(final ServerHttpResponse delegate, final L logInfo,
                                     final LogCollector<L> logCollector, final boolean desensitized,
                                     final Set<String> keyWordSet, final String dataDesensitizeAlg) {
        this(delegate, logInfo, logCollector, desensitized, new KeyWordMatch(keyWordSet), dataDesensitizeAlg);
    }

    /**
     * Constructor LoggingServerHttpResponse.
     *
     * @param delegate delegate ServerHttpResponse
     * @param logInfo access log
     * @param logCollector LogCollector instance
     * @param desensitized desensitize flag
     * @param keyWordMatch compiled keyword matcher
     * @param dataDesensitizeAlg desensitize function
     */
    public LoggingServerHttpResponse(final ServerHttpResponse delegate, final L logInfo,
                                     final LogCollector<L> logCollector, final boolean desensitized,
                                     final KeyWordMatch keyWordMatch, final String dataDesensitizeAlg) {
        this(delegate, logInfo, logCollector, desensitized, keyWordMatch, dataDesensitizeAlg, GenericGlobalConfig.DEFAULT_MAX_RESPONSE_BODY);
    }

    /**
     * Create a response decorator using the body limit captured for this request.
     *
     * @param delegate delegate response
     * @param logInfo access log
     * @param logCollector LogCollector instance
     * @param desensitized desensitize flag
     * @param keyWordMatch compiled keyword matcher
     * @param dataDesensitizeAlg desensitize function
     * @param maxResponseBody maximum logged response body size in bytes
     */
    public LoggingServerHttpResponse(final ServerHttpResponse delegate, final L logInfo,
                                     final LogCollector<L> logCollector, final boolean desensitized,
                                     final KeyWordMatch keyWordMatch, final String dataDesensitizeAlg, final int maxResponseBody) {
        this(delegate, logInfo, logCollector, desensitized, keyWordMatch, dataDesensitizeAlg, maxResponseBody,
                LogCollectUtils.getMaskedHeaders(new GenericGlobalConfig()));
    }

    /**
     * Create a decorator with a captured body limit and header masking policy.
     *
     * @param delegate delegate response
     * @param logInfo access log
     * @param logCollector collector
     * @param desensitized keyword masking enabled
     * @param keyWordMatch keyword matcher
     * @param dataDesensitizeAlg keyword masking algorithm
     * @param maxResponseBody body limit
     * @param maskedHeaders lowercase header names to mask
     */
    public LoggingServerHttpResponse(final ServerHttpResponse delegate, final L logInfo,
                                     final LogCollector<L> logCollector, final boolean desensitized,
                                     final KeyWordMatch keyWordMatch, final String dataDesensitizeAlg,
                                     final int maxResponseBody, final Set<String> maskedHeaders) {
        super(delegate);
        this.maskedHeaders = Set.copyOf(maskedHeaders);
        this.logInfo = logInfo;
        this.logCollector = logCollector;
        this.desensitized = desensitized;
        this.dataDesensitizeAlg = dataDesensitizeAlg;
        this.keyWordMatch = keyWordMatch;
        this.maxResponseBody = maxResponseBody;
    }

    /**
     * set relevant ServerWebExchange.
     *
     * @param exchange ServerWebExchange
     */
    public void setExchange(final ServerWebExchange exchange) {
        this.exchange = exchange;
    }

    /**
     * write with a publisher.
     *
     * @param body response body
     * @return Mono
     */
    @Override
    @NonNull
    public Mono<Void> writeWith(@NonNull final Publisher<? extends DataBuffer> body) {
        return super.writeWith(appendResponse(body));
    }

    @Override
    @NonNull
    public Mono<Void> writeAndFlushWith(@NonNull final Publisher<? extends Publisher<? extends DataBuffer>> body) {
        // Let the delegate flush each group as it arrives. Do not retain a streamed response body.
        return super.writeAndFlushWith(body).doFinally(signal -> {
            if (signal == SignalType.ON_COMPLETE) {
                logInfo.omitRequestBody();
                logResponse(prepareLog(), null);
            }
        });
    }

    /**
     * append response.
     *
     * @param body publisher
     * @return wrap Flux
     */
    @NonNull
    private Flux<? extends DataBuffer> appendResponse(final Publisher<? extends DataBuffer> body) {
        ShenyuContext shenyuContext = prepareLog();
        final MediaType mediaType = exchange.getResponse().getHeaders().getContentType();
        if (MediaTypeUtils.isByteType(mediaType)) {
            logInfo.setResponseBody("[bytes]");
            return Flux.from(body).doFinally(signal -> logResponse(shenyuContext, null));
        }
        BodyWriter writer = new BodyWriter(maxResponseBody);
        return Flux.from(body).doOnNext(buffer -> {
            if (LogCollectUtils.isNotBinaryType(getHeaders())) {
                try (DataBuffer.ByteBufferIterator bufferIterator = buffer.readableByteBuffers()) {
                    bufferIterator.forEachRemaining(byteBuffer -> writer.write(byteBuffer.asReadOnlyBuffer()));
                }
            }
        }).doFinally(signal -> logResponse(shenyuContext, writer));
    }

    private ShenyuContext prepareLog() {
        if (Objects.nonNull(getStatusCode())) {
            logInfo.setStatus(getStatusCode().value());
        }
        logInfo.setResponseHeader(() -> LogCollectUtils.getHeaders(getHeaders(), maskedHeaders));
        logInfo.setTraceId(getTraceId());
        logInfo.setRequestId(getRequestId());
        return Objects.requireNonNull(exchange.getAttribute(Constants.CONTEXT));
    }

    /**
     * record response log.
     *
     * @param shenyuContext request context
     * @param writer        bodyWriter
     */
    private void logResponse(final ShenyuContext shenyuContext, final BodyWriter writer) {
        final List<String> lengths = getHeaders().getOrEmpty(HttpHeaders.CONTENT_LENGTH);
        final String value = lengths.size() == 1 ? lengths.get(0) : null;
        // Only a single unsigned decimal length is usable. A parse error in doFinally would drop the access log.
        final long contentLength = StringUtils.containsOnly(value, "0123456789") ? NumberUtils.toLong(value, -1L) : -1L;
        if (contentLength >= 0) {
            logInfo.setResponseContentLength((int) Math.min(contentLength, Integer.MAX_VALUE));
        } else if (Objects.nonNull(writer)) {
            logInfo.setResponseContentLength(writer.size());
        }
        logInfo.setTimeLocal(shenyuContext.getStartDateTime().format(DATE_TIME_FORMATTER));
        logInfo.setModule(shenyuContext.getModule());
        long costTime = DateUtils.acquireMillisBetween(shenyuContext.getStartDateTime(), LocalDateTime.now());
        logInfo.setUpstreamResponseTime(costTime);
        logInfo.setMethod(shenyuContext.getMethod());
        logInfo.setRpcType(shenyuContext.getRpcType());
        if (StringUtils.isNotBlank(shenyuContext.getRpcType())) {
            logInfo.setUpstreamIp(getUpstreamIp());
        }
        if (Objects.nonNull(writer)) {
            // use the writer's overflow state: size() saturates at Integer.MAX_VALUE
            if (!writer.isEmpty() && !writer.isLimitExceeded()) {
                String body = writer.output();
                logInfo.setResponseBody(body);
            }
        }

        // collect log
        if (Objects.nonNull(logCollector)) {
            // desensitize log
            if (desensitized) {
                logCollector.desensitize(logInfo, keyWordMatch, dataDesensitizeAlg);
            }
            logCollector.collect(logInfo);
        }
    }

    /**
     * get upstream ip.
     *
     * @return upstream ip
     */
    private String getUpstreamIp() {
        ShenyuContext shenyuContext = exchange.getAttribute(Constants.CONTEXT);
        Objects.requireNonNull(shenyuContext);
        if (RpcTypeEnum.HTTP.getName().equals(shenyuContext.getRpcType())) {
            URI uri = exchange.getAttribute(Constants.HTTP_URI);
            if (Objects.nonNull(uri)) {
                return uri.getHost();
            } else {
                return getUpstreamIpFromHttpDomain();
            }
        } else {
            String domain = (String) exchange.getAttributes().get(Constants.HTTP_DOMAIN);
            if (StringUtils.isNotBlank(domain)) {
                return getUpstreamIpFromHttpDomain();
            }
            // The current context is difficult to obtain the upstream IP of grpc and Dubbo. need change plugin code.
        }
        return "";
    }

    /**
     * Encourage developers to provide plugins to upstream like SkyWalking, ZipKin and OpenTelemetry
     * to implement the tracing features. These plug-ins can set a traceId to the context.
     *
     * @return traceId
     */
    private String getTraceId() {
        return (String) exchange.getAttributes().get(GenericLoggingConstant.SHENYU_AGENT_TRACE_ID);
    }

    /**
     * Read the AI request id installed by the AI request id plugin. This is read at response time
     * because access-logging plugins may run before the ingress plugin in the sorted chain.
     *
     * @return AI request id, or null when the request is not matched by the plugin
     */
    private String getRequestId() {
        Object value = exchange.getAttributes().get(AgentRequestContext.EXCHANGE_ATTRIBUTE);
        return value instanceof AgentRequestContext context ? context.getRequestId() : null;
    }

    /**
     * collect access error.
     *
     * @param throwable Exception occurred.
     */
    public void logError(final Throwable throwable) {
        HttpStatusCode httpStatus = HttpStatus.INTERNAL_SERVER_ERROR;
        if (throwable instanceof ResponseStatusException) {
            httpStatus = ((ResponseStatusException) throwable).getStatusCode();
        }
        final int statusCode = httpStatus.value();
        logInfo.setStatus(statusCode);
        logInfo.setTraceId(getTraceId());
        logInfo.setRequestId(getRequestId());
        final HttpStatus resolvedStatus = HttpStatus.resolve(statusCode);
        final String reasonPhrase = Objects.isNull(resolvedStatus)
                ? String.valueOf(statusCode)
                : resolvedStatus.getReasonPhrase();
        // Do not collect stack
        Object result = ShenyuResultWrap.error(exchange, statusCode,
                reasonPhrase, throwable.getMessage());
        final ShenyuResult<?> shenyuResult = ShenyuResultWrap.shenyuResult();
        Object resultData = shenyuResult.format(exchange, result);
        final Object responseData = shenyuResult.result(exchange, resultData);
        Objects.requireNonNull(responseData);
        final byte[] bytes = (responseData instanceof byte[])
                ? (byte[]) responseData
                : responseData.toString().getBytes(StandardCharsets.UTF_8);
        logInfo.setResponseContentLength(bytes.length);
        ShenyuContext shenyuContext = exchange.getAttribute(Constants.CONTEXT);
        Objects.requireNonNull(shenyuContext);
        logInfo.setTimeLocal(shenyuContext.getStartDateTime().format(DATE_TIME_FORMATTER));
        logInfo.setModule(shenyuContext.getModule());
        long costTime = DateUtils.acquireMillisBetween(shenyuContext.getStartDateTime(), LocalDateTime.now());
        logInfo.setUpstreamResponseTime(costTime);
        logInfo.setResponseHeader(() -> LogCollectUtils.getHeaders(exchange.getResponse().getHeaders(), maskedHeaders));
        logInfo.setRpcType(shenyuContext.getRpcType());
        logInfo.setMethod(shenyuContext.getMethod());
        if (StringUtils.isNotBlank(shenyuContext.getRpcType())) {
            logInfo.setUpstreamIp(getUpstreamIp());
        }

        int size = bytes.length;
        if (size > 0 && size <= maxResponseBody) {
            String body = new String(bytes, StandardCharsets.UTF_8);
            logInfo.setResponseBody(body);
        }
        // collect log
        if (Objects.nonNull(logCollector)) {
            // desensitize log
            if (desensitized) {
                logCollector.desensitize(logInfo, keyWordMatch, dataDesensitizeAlg);
            }
            logCollector.collect(logInfo);
        }
    }

    private String getUpstreamIpFromHttpDomain() {
        String domain = (String) exchange.getAttributes().get(Constants.HTTP_DOMAIN);
        try {
            if (StringUtils.isNotBlank(domain)) {
                URL url = new URL(domain);
                return url.getHost();
            }
        } catch (Exception e) {
            LOG.error("get upstream ip error");
        }
        return "";
    }
}
