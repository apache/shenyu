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

package org.apache.shenyu.plugin.logging.console;

import com.google.common.collect.Lists;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.base.utils.MediaTypeUtils;
import org.apache.shenyu.plugin.logging.common.config.GenericGlobalConfig;
import org.apache.shenyu.plugin.logging.common.constant.GenericLoggingConstant;
import org.apache.shenyu.plugin.logging.common.utils.LogCollectConfigUtils;
import org.apache.shenyu.plugin.logging.common.utils.LogCollectUtils;
import org.apache.shenyu.plugin.logging.console.entity.LoggingConsoleRuleHandle;
import org.apache.shenyu.plugin.logging.console.handler.LoggingConsolePluginDataHandler;
import org.apache.shenyu.plugin.logging.desensitize.api.enums.DataDesensitizeEnum;
import org.apache.shenyu.plugin.logging.desensitize.api.matcher.KeyWordMatch;
import org.apache.shenyu.plugin.logging.desensitize.api.utils.DataDesensitizeUtils;
import org.reactivestreams.Publisher;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.HttpStatusCode;
import org.springframework.http.MediaType;
import org.springframework.http.server.reactive.ServerHttpRequest;
import org.springframework.http.server.reactive.ServerHttpRequestDecorator;
import org.springframework.http.server.reactive.ServerHttpResponse;
import org.springframework.http.server.reactive.ServerHttpResponseDecorator;
import org.springframework.util.MultiValueMap;
import org.springframework.web.server.ResponseStatusException;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.SignalType;
import reactor.util.annotation.NonNull;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.nio.ByteBuffer;
import java.nio.channels.Channels;
import java.nio.channels.WritableByteChannel;
import java.nio.charset.StandardCharsets;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.zip.GZIPInputStream;

/**
 * Shenyu logging console plugin. it can print request info(include request headers, request params, request body ...etc) and
 * response info(include response headers and response body).
 */
public class LoggingConsolePlugin extends AbstractShenyuPlugin {
    
    private static final Logger LOG = LoggerFactory.getLogger(LoggingConsolePlugin.class);

    private static final KeyWordMatch EMPTY_KEY_WORD_MATCH = new KeyWordMatch(Collections.emptySet());
    
    @Override
    protected Mono<Void> doExecute(final ServerWebExchange exchange, final ShenyuPluginChain chain,
                                   final SelectorData selector, final RuleData rule) {
        String cacheKey = CacheKeyUtils.INST.getKey(rule);
        LoggingConsoleRuleHandle ruleHandle = LoggingConsolePluginDataHandler.CACHED_HANDLE.get().obtainHandle(cacheKey);
        boolean desensitized = Boolean.FALSE;
        KeyWordMatch keyWordMatch = EMPTY_KEY_WORD_MATCH;
        String dataDesensitizeAlg = DataDesensitizeEnum.CHARACTER_REPLACE.getDataDesensitizeAlg();
        if (Objects.nonNull(ruleHandle) && ruleHandle.isDesensitized()) {
            desensitized = true;
            dataDesensitizeAlg = ruleHandle.getDataDesensitizeAlg();
            keyWordMatch = ruleHandle.getKeyWordMatch();
            LOG.info("current plugin:{}, keyword:{}, dataDesensitizedAlg:{}", this.named(), ruleHandle.getKeyword(), dataDesensitizeAlg);
        }
        Set<String> maskedHeaders = LogCollectUtils.getMaskedHeaders(LogCollectConfigUtils.getGlobalConfig(selector.getPluginId()));
        ServerHttpRequest request = exchange.getRequest();
        //"Print Request Info: "
        StringBuilder requestInfo = new StringBuilder().append(System.lineSeparator());
        requestInfo.append(getRequestUri(request, desensitized, keyWordMatch, dataDesensitizeAlg))
                .append(getRequestMethod(request, desensitized, keyWordMatch, dataDesensitizeAlg)).append(System.lineSeparator())
                .append(getRequestHeaders(request, desensitized, keyWordMatch, dataDesensitizeAlg, maskedHeaders)).append(System.lineSeparator())
                .append(getQueryParams(request, desensitized, keyWordMatch, dataDesensitizeAlg)).append(System.lineSeparator());
        final LoggingServerHttpResponse loggingServerHttpResponse = new LoggingServerHttpResponse(exchange.getResponse(), requestInfo,
                desensitized, keyWordMatch, dataDesensitizeAlg, maskedHeaders);
        try {
            return chain.execute(exchange.mutate().request(new LoggingServerHttpRequest(request, requestInfo,
                            desensitized, keyWordMatch, dataDesensitizeAlg))
                            .response(loggingServerHttpResponse).build())
                    .doOnError(loggingServerHttpResponse::logError);
        } catch (Exception e) {
            loggingServerHttpResponse.logError(e);
            throw e;
        }
    }
    
    @Override
    public int getOrder() {
        return PluginEnum.LOGGING_CONSOLE.getCode();
    }
    
    @Override
    public String named() {
        return PluginEnum.LOGGING_CONSOLE.getName();
    }
    
    private String getRequestMethod(final ServerHttpRequest request, final Boolean desensitized,
                                    final KeyWordMatch keyWordMatch, final String dataDesensitizeAlg) {
        // desensitize request method
        String requestMethod = "";
        if (Objects.nonNull(request.getMethod())) {
            requestMethod = DataDesensitizeUtils.desensitizeSingleKeyword(desensitized, GenericLoggingConstant.REQUEST_METHOD,
                    request.getMethod().toString(), keyWordMatch, dataDesensitizeAlg);
        }
        return "Request Method: " + requestMethod + System.lineSeparator();
    }
    
    private String getRequestUri(final ServerHttpRequest request, final Boolean desensitized,
                                 final KeyWordMatch keyWordMatch, final String dataDesensitizeAlg) {
        // desensitize request uri
        String requestUri = DataDesensitizeUtils.desensitizeSingleKeyword(desensitized, GenericLoggingConstant.REQUEST_URI,
                request.getURI().toString(), keyWordMatch, dataDesensitizeAlg);
        return "Request Uri: " + requestUri + System.lineSeparator();
    }
    
    private String getQueryParams(final ServerHttpRequest request, final Boolean desensitized,
                                  final KeyWordMatch keyWordMatch, final String dataDesensitizeAlg) {
        MultiValueMap<String, String> params = request.getQueryParams();
        StringBuilder logInfo = new StringBuilder();
        if (!params.isEmpty()) {
            logInfo.append("[Query Params Start]").append(System.lineSeparator());
            params.forEach((key, value) -> {
                // desensitized query parameters
                List<String> list = Lists.newArrayList(value);
                DataDesensitizeUtils.desensitizeList(desensitized, key, list, keyWordMatch, dataDesensitizeAlg);
                logInfo.append(key).append(": ")
                        .append(StringUtils.join(list, ",")).append(System.lineSeparator());
            });
            logInfo.append("[Query Params End]").append(System.lineSeparator());
        }
        return logInfo.toString();
    }
    
    private String getRequestHeaders(final ServerHttpRequest request, final Boolean desensitized,
                                     final KeyWordMatch keyWordMatch, final String dataDesensitizeAlg, final Set<String> maskedHeaders) {
        HttpHeaders headers = request.getHeaders();
        final StringBuilder logInfo = new StringBuilder();
        if (!headers.isEmpty()) {
            logInfo.append("[Request Headers Start]").append(System.lineSeparator());
            logInfo.append(getHeaders(headers, desensitized, keyWordMatch, dataDesensitizeAlg, maskedHeaders));
            logInfo.append("[Request Headers End]").append(System.lineSeparator());
        }
        return logInfo.toString();
    }
    
    private void print(final String info) {
        LOG.info(info);
    }
    
    private String getHeaders(final HttpHeaders headers, final Boolean desensitized,
                              final KeyWordMatch keyWordMatch, final String dataDesensitizeAlg, final Set<String> maskedHeaders) {
        StringBuilder logInfo = new StringBuilder();
        Set<Map.Entry<String, List<String>>> entrySet = headers.headerSet();
        entrySet.forEach(entry -> {
            String key = entry.getKey();
            List<String> value = entry.getValue();
            // desensitize headers
            boolean masked = LogCollectUtils.isMaskedHeader(key, maskedHeaders);
            value = masked ? Lists.newArrayList("***") : Lists.newArrayList(value);
            if (!masked) {
                DataDesensitizeUtils.desensitizeList(desensitized, key, value, keyWordMatch, dataDesensitizeAlg);
            }
            logInfo.append(key).append(": ").append(StringUtils.join(value, ",")).append(System.lineSeparator());
        });
        return logInfo.toString();
    }
    
    static class LoggingServerHttpRequest extends ServerHttpRequestDecorator {
        
        private final StringBuilder logInfo;
        
        private final Boolean desensitized;
        
        private final KeyWordMatch keyWordMatch;

        private final String dataDesensitizeAlg;
        
        LoggingServerHttpRequest(final ServerHttpRequest delegate, final StringBuilder logInfo,
                                 final Boolean desensitized, final KeyWordMatch keyWordMatch, final String dataDesensitizeAlg) {
            super(delegate);
            this.logInfo = logInfo;
            this.desensitized = desensitized;
            this.keyWordMatch = keyWordMatch;
            this.dataDesensitizeAlg = dataDesensitizeAlg;
        }
        
        @Override
        @NonNull
        public Flux<DataBuffer> getBody() {
            BodyWriter writer = new BodyWriter();
            return super.getBody().doOnNext(dataBuffer -> {
                try (DataBuffer.ByteBufferIterator bufferIterator = dataBuffer.readableByteBuffers()) {
                    bufferIterator.forEachRemaining(byteBuffer -> writer.write(byteBuffer.asReadOnlyBuffer()));
                }
            }).doFinally(signal -> {
                if (!writer.isEmpty()) {
                    logInfo.append("[Request Body Start]").append(System.lineSeparator());
                    // desensitize data
                    String requestBody = DataDesensitizeUtils.desensitizeBody(desensitized, writer.output(), keyWordMatch, dataDesensitizeAlg);
                    logInfo.append(requestBody).append(System.lineSeparator());
                    logInfo.append("[Request Body End]").append(System.lineSeparator());
                } else {
                    // close writer when output.
                    writer.output();
                }
            });
        }
    }
    
    class LoggingServerHttpResponse extends ServerHttpResponseDecorator {
        
        private final StringBuilder logInfo;

        private final String requestMetadata;
        
        private final ServerHttpResponse serverHttpResponse;
        
        private final Boolean desensitized;
        
        private final KeyWordMatch keyWordMatch;

        private final String dataDesensitizeAlg;
        
        private final Set<String> maskedHeaders;

        LoggingServerHttpResponse(final ServerHttpResponse delegate, final StringBuilder logInfo,
                                  final Boolean desensitized, final KeyWordMatch keyWordMatch, final String dataDesensitizeAlg) {
            this(delegate, logInfo, desensitized, keyWordMatch, dataDesensitizeAlg,
                    LogCollectUtils.getMaskedHeaders(new GenericGlobalConfig()));
        }

        LoggingServerHttpResponse(final ServerHttpResponse delegate, final StringBuilder logInfo,
                                  final Boolean desensitized, final KeyWordMatch keyWordMatch,
                                  final String dataDesensitizeAlg, final Set<String> maskedHeaders) {
            super(delegate);
            this.maskedHeaders = Set.copyOf(maskedHeaders);
            this.logInfo = logInfo;
            this.serverHttpResponse = delegate;
            this.desensitized = desensitized;
            this.keyWordMatch = keyWordMatch;
            this.dataDesensitizeAlg = dataDesensitizeAlg;
            this.logInfo.append(System.lineSeparator());
            this.requestMetadata = this.logInfo.toString();
        }
        
        @Override
        @NonNull
        public Mono<Void> writeWith(@NonNull final Publisher<? extends DataBuffer> body) {
            return super.writeWith(appendResponse(body));
        }
        
        @Override
        @NonNull
        public Mono<Void> writeAndFlushWith(@NonNull final Publisher<? extends Publisher<? extends DataBuffer>> body) {
            return super.writeAndFlushWith(body).doFinally(signal -> {
                if (signal == SignalType.ON_COMPLETE) {
                    print(requestMetadata + responseMetadata());
                }
            });
        }

        @NonNull
        private Flux<? extends DataBuffer> appendResponse(final Publisher<? extends DataBuffer> body) {
            logInfo.append(responseMetadata());
            final MediaType mediaType = serverHttpResponse.getHeaders().getContentType();
            if (MediaTypeUtils.isByteType(mediaType)) {
                return Flux.from(body).doFinally(signal -> {
                    logInfo.append("[Response Body Start]").append(System.lineSeparator());
                    logInfo.append("[bytes]").append(System.lineSeparator());
                    logInfo.append("[Response Body End]").append(System.lineSeparator());
                    // when response, print all request info.
                    print(logInfo.toString());
                });
            }
            BodyWriter writer = new BodyWriter();
            final ByteArrayOutputStream gzipBuffer = new ByteArrayOutputStream();
            final boolean gzipEncoded = serverHttpResponse.getHeaders().containsHeader(Constants.CONTENT_ENCODING)
                    && serverHttpResponse.getHeaders().getFirst(Constants.CONTENT_ENCODING).contains("gzip");
            return Flux.from(body).doOnNext(buffer -> {
                try (DataBuffer.ByteBufferIterator bufferIterator = buffer.readableByteBuffers()) {
                    bufferIterator.forEachRemaining(byteBuffer -> {
                        ByteBuffer readOnlyBuffer = byteBuffer.asReadOnlyBuffer();
                        if (gzipEncoded) {
                            // a gzip stream can only be decompressed as a whole, so the raw
                            // chunks are assembled first and decompressed once at the end
                            byte[] chunk = new byte[readOnlyBuffer.remaining()];
                            readOnlyBuffer.get(chunk);
                            gzipBuffer.writeBytes(chunk);
                        } else {
                            writer.write(readOnlyBuffer);
                        }
                    });
                }
            }).doFinally(signal -> {
                logInfo.append("[Response Body Start]").append(System.lineSeparator());
                // desensitize data
                final String assembledBody = gzipEncoded ? decompressAssembledGzip(gzipBuffer) : writer.output();
                String responseBody = DataDesensitizeUtils.desensitizeBody(desensitized, assembledBody, keyWordMatch, dataDesensitizeAlg);
                logInfo.append(responseBody).append(System.lineSeparator());
                logInfo.append("[Response Body End]").append(System.lineSeparator());
                // when response, print all request info.
                print(logInfo.toString());
            });
        }

        private String responseMetadata() {
            return System.lineSeparator() + "Response Code: " + serverHttpResponse.getStatusCode() + System.lineSeparator()
                    + getResponseHeaders() + System.lineSeparator();
        }

        private String decompressAssembledGzip(final ByteArrayOutputStream gzipBuffer) {
            final byte[] compressed = gzipBuffer.toByteArray();
            try {
                return new String(decompressGzip(compressed), StandardCharsets.UTF_8);
            } catch (IOException e) {
                LOG.error("Failed to decompress gzipped response", e);
                return new String(compressed, StandardCharsets.UTF_8);
            }
        }
        
        private byte[] decompressGzip(final byte[] compressed) throws IOException {
            try (GZIPInputStream gzipInputStream = new GZIPInputStream(new ByteArrayInputStream(compressed));
                 ByteArrayOutputStream outputStream = new ByteArrayOutputStream()) {
                byte[] buffer = new byte[1024];
                int len;
                while ((len = gzipInputStream.read(buffer)) > 0) {
                    outputStream.write(buffer, 0, len);
                }
                return outputStream.toByteArray();
            }
        }
        
        /**
         * access error.
         *
         * @param throwable Exception occurred。
         */
        public void logError(final Throwable throwable) {
            HttpStatusCode httpStatus = HttpStatus.INTERNAL_SERVER_ERROR;
            if (throwable instanceof ResponseStatusException) {
                httpStatus = ((ResponseStatusException) throwable).getStatusCode();
            }
            logInfo.append("Response Code: ").append(httpStatus).append(System.lineSeparator());
            logInfo.append(getResponseHeaders()).append(System.lineSeparator());
            logInfo.append("ERROR: ").append(System.lineSeparator());
            logInfo.append(throwable.getMessage()).append(System.lineSeparator());
        }
        
        private String getResponseHeaders() {
            return System.lineSeparator() + "[Response Headers Start]" + System.lineSeparator()
                    + LoggingConsolePlugin.this.getHeaders(serverHttpResponse.getHeaders(), desensitized, keyWordMatch, dataDesensitizeAlg, maskedHeaders)
                    + "[Response Headers End]" + System.lineSeparator();
        }
    }
    
    static class BodyWriter {
        
        private final ByteArrayOutputStream stream = new ByteArrayOutputStream();
        
        private final WritableByteChannel channel = Channels.newChannel(stream);
        
        private final AtomicBoolean isClosed = new AtomicBoolean(false);
        
        void write(final ByteBuffer buffer) {
            if (!isClosed.get()) {
                try {
                    channel.write(buffer);
                } catch (IOException e) {
                    isClosed.compareAndSet(false, true);
                    LOG.error("Parse Failed.", e);
                }
            }
        }
        
        boolean isEmpty() {
            return stream.size() == 0;
        }
        
        String output() {
            try {
                isClosed.compareAndSet(false, true);
                return stream.toString(StandardCharsets.UTF_8);
            } catch (Exception e) {
                LOG.error("Write failed: ", e);
                return "Write failed: " + e.getMessage();
            } finally {
                try {
                    stream.close();
                } catch (IOException e) {
                    LOG.error("Close stream error: ", e);
                }
                try {
                    channel.close();
                } catch (IOException e) {
                    LOG.error("Close channel error: ", e);
                }
            }
        }
    }
}
