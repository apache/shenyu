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

package org.apache.shenyu.plugin.agent.gateway.protocol;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ObjectNode;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.AgentGatewayMcpConfig;
import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.metrics.AgentMcpCallObserver;
import org.apache.shenyu.common.metrics.AgentMcpTerminalObserver;
import org.apache.shenyu.common.metrics.AgentRuntimeMetrics;
import org.apache.shenyu.plugin.agent.gateway.AgentTrafficContext;
import org.apache.shenyu.plugin.agent.gateway.security.AgentMcpSecurityResolver;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentHttpToolInvoker;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferLimitException;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpMethod;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.util.MimeTypeUtils;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.OutputStream;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.time.Instant;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;
import java.util.regex.Pattern;

/**
 * Bounded MCP transport used only by a matched gateway rule.
 */
public final class AgentMcpHttpHandler {

    private static final Pattern QUALITY = Pattern.compile("[qQ]=(?:0(?:\\.[0-9]{0,3})?|1(?:\\.0{0,3})?)");

    private static final byte[] SSE_PREFIX = "event: message\ndata: ".getBytes(StandardCharsets.UTF_8);

    private static final byte[] SSE_SUFFIX = "\n\n".getBytes(StandardCharsets.UTF_8);

    private final AgentMcpDispatcher dispatcher;

    private final AgentMcpSecurityResolver securityResolver;

    private final AgentMcpCallTracer tracer;

    private final AgentMcpTerminalObserver terminalObserver;

    private final AgentMcpRequestParser parser = new AgentMcpRequestParser();

    private final ObjectMapper mapper = new ObjectMapper();

    public AgentMcpHttpHandler(final AgentMcpDispatcher dispatcher, final AgentMcpSecurityResolver securityResolver) {
        this(dispatcher, securityResolver, null);
    }

    public AgentMcpHttpHandler(final AgentMcpDispatcher dispatcher, final AgentMcpSecurityResolver securityResolver, final AgentMcpCallTracer tracer) {
        this(dispatcher, securityResolver, tracer, null);
    }

    public AgentMcpHttpHandler(final AgentMcpDispatcher dispatcher, final AgentMcpSecurityResolver securityResolver,
                              final AgentMcpCallTracer tracer, final AgentMcpTerminalObserver terminalObserver) {
        this.dispatcher = Objects.requireNonNull(dispatcher, "dispatcher");
        this.securityResolver = Objects.requireNonNull(securityResolver, "securityResolver");
        this.tracer = tracer;
        this.terminalObserver = terminalObserver;
    }

    /**
     * Handle one matched rule with an immutable configuration and traffic context.
     *
     * @param exchange matched exchange
     * @param config configuration captured at subscription
     * @param traffic per-subscription server request identity
     * @param configurationVersion node-local rule snapshot generation, not an Admin revision
     * @return request execution and response writing linked to downstream cancellation
     */
    public Mono<Void> handle(final ServerWebExchange exchange, final AgentGatewayMcpConfig config,
                             final AgentTrafficContext traffic, final long configurationVersion) {
        return handle(exchange, config, traffic, configurationVersion, null);
    }

    /**
     * Handle a rule with an optional request-owned internal HTTP executor.
     * @param exchange matched MCP exchange
     * @param config captured rule
     * @param traffic request identity
     * @param configurationVersion rule generation
     * @param httpInvoker isolated gateway dispatch, never a client-supplied callback
     * @return completion linked to cancellation
     */
    public Mono<Void> handle(final ServerWebExchange exchange, final AgentGatewayMcpConfig config,
                             final AgentTrafficContext traffic, final long configurationVersion, final AgentHttpToolInvoker httpInvoker) {
        return Mono.deferContextual(parentContext -> {
            Object runtimeCallback = exchange.getAttribute(AgentRuntimeMetrics.KEY);
            final AgentRuntimeMetrics metrics = runtimeCallback instanceof AgentRuntimeMetrics value ? value : AgentRuntimeMetrics.NOOP;
            final AgentMcpTerminalObservation terminal = Objects.isNull(terminalObserver) && metrics == AgentRuntimeMetrics.NOOP ? null
                    : new AgentMcpTerminalObservation(terminalObserver, traffic, configurationVersion, metrics);
            final Instant deadline = Instant.now().plusMillis(config.getTimeoutMs());
            Object callback = exchange.getAttribute(Constants.METRICS_AGENT_MCP_CALL);
            final AgentMcpCallObservation observation = new AgentMcpCallObservation(callback instanceof AgentMcpCallObserver observer ? observer : null,
                    tracer, parentContext);
            AtomicBoolean delegated = new AtomicBoolean();
            AtomicReference<JsonNode> rpcId = new AtomicReference<>();
            return Mono.fromRunnable(() -> preflight(exchange, config))
                    .then(Mono.defer(() -> securityResolver.resolve(exchange))
                            .switchIfEmpty(Mono.error(failure(401, "Trusted identity is required", null))))
                    .doOnNext(identity -> {
                        if (Objects.nonNull(terminal)) {
                            terminal.identified(identity.getTenant().orElse(null), identity.getSubject());
                        }
                    })
                    .flatMap(identity -> read(exchange, config).map(body -> parser.parse(body, exchange.getRequest().getHeaders(), config.getMaxRequestBytes()))
                            .flatMap(request -> {
                                rpcId.set(request.getId());
                                if (Objects.nonNull(terminal)) {
                                    terminal.parsed(request);
                                }
                                observation.parsed(request);
                                Mono<ObjectNode> dispatched = dispatcher.dispatch(request, () -> new AgentMcpExecutionContext(traffic.getRequestId(),
                                                identity.getSubject(), traffic.getRuleId(), configurationVersion, config.getAllowedTools(),
                                                identity.getToolGrants(), deadline, config.getResultFilters(), config.getAllowedResources(),
                                                identity.getResourceGrants(), config.getHttpTools(), observeDelegation(httpInvoker, delegated),
                                                identity.getTenant().orElse(null), () -> {
                                                    if (Objects.nonNull(terminal)) {
                                                        terminal.attempted();
                                                    }
                                                }).withPromptPermissions(config.getAllowedPrompts(), identity.getPromptGrants()))
                                        .contextWrite(observation::traceContext)
                                        .contextWrite(context -> context.put(AgentRuntimeMetrics.KEY, metrics))
                                        .contextWrite(context -> context.put(AgentRequestContext.REACTOR_KEY,
                                                traffic.toRequestContext(configurationVersion)
                                                        .withIdentity(identity.getTenant().orElse(null), identity.getSubject())
                                                        .withTarget(("tools/call".equals(request.getMethod()) || "prompts/get".equals(request.getMethod()))
                                                                ? request.getParams().path("name").textValue() : null,
                                                                request.getMethod(), AgentMcpRequestParser.VERSION)));
                                Mono<ObjectNode> observed = dispatched.doOnNext(response -> {
                                    observation.response(response);
                                    if (Objects.nonNull(terminal)) {
                                        terminal.response(response.path("result").path("isError").asBoolean(false));
                                    }
                                });
                                AgentMcpProgress progress = AgentMcpProgress.forRequest(request, config, identity.getToolGrants());
                                if (Objects.nonNull(progress)) {
                                    return writeProgress(exchange, progress, observed, config);
                                }
                                return observed.flatMap(response -> write(exchange, response, config, "sse".equals(config.getResponseMode()), HttpStatus.OK.value()));
                            }))
                    .timeout(Duration.ofMillis(config.getTimeoutMs()), Mono.error(() -> delegated.get()
                            ? AgentMcpProtocolException.httpToolDeadline(rpcId.get()) : new TimeoutException("Request deadline exceeded")))
                    .onErrorResume(error -> {
                        observation.failure(error);
                        recordFailure(terminal, error);
                        return handleFailure(exchange, config, rpcId.get(), error, terminal);
                    })
                    // Recovery writes can fail independently of the execution error classified above.
                    .doOnError(error -> {
                        observation.failure(error);
                        recordFailure(terminal, error);
                    })
                    .doFinally(signal -> {
                        observation.finish(signal);
                        if (Objects.nonNull(terminal)) {
                            terminal.finish(signal, Objects.isNull(exchange.getResponse().getStatusCode()) ? null : exchange.getResponse().getStatusCode().value());
                        }
                    });
        });
    }

    private AgentHttpToolInvoker observeDelegation(final AgentHttpToolInvoker invoker, final AtomicBoolean delegated) {
        if (Objects.isNull(invoker)) {
            return null;
        }
        return (tool, input) -> {
            delegated.set(tool.getIdentityDelegation().isPresent());
            return invoker.invoke(tool, input);
        };
    }

    private void recordFailure(final AgentMcpTerminalObservation terminal, final Throwable error) {
        if (Objects.nonNull(terminal)) {
            terminal.failure(error, error instanceof TransportFailure ? ((TransportFailure) error).status : null);
        }
    }

    private void preflight(final ServerWebExchange exchange, final AgentGatewayMcpConfig config) {
        HttpHeaders headers = exchange.getRequest().getHeaders();
        List<String> origins = headers.get(HttpHeaders.ORIGIN);
        if (Objects.nonNull(origins) && (origins.size() != 1 || !config.getAllowedOrigins().contains(origins.get(0)))) {
            throw failure(403, "Origin is not allowed", null);
        }
        if (exchange.getRequest().getMethod() != HttpMethod.POST) {
            exchange.getResponse().getHeaders().set(HttpHeaders.ALLOW, "POST");
            throw failure(405, "Only POST is supported", null);
        }
        try {
            List<String> contentTypes = headers.get(HttpHeaders.CONTENT_TYPE);
            if (Objects.nonNull(contentTypes) && contentTypes.size() != 1) {
                throw failure(400, "Ambiguous content type", null);
            }
            MediaType contentType = headers.getContentType();
            if (Objects.isNull(contentType) || !"application".equalsIgnoreCase(contentType.getType()) || !"json".equalsIgnoreCase(contentType.getSubtype())
                    || Objects.nonNull(contentType.getCharset()) && !StandardCharsets.UTF_8.equals(contentType.getCharset())) {
                throw failure(415, "UTF-8 application/json is required", null);
            }
            // Spring merges duplicate parameters and drops bare names when building MediaType.
            headers.getOrEmpty(HttpHeaders.ACCEPT).forEach(line -> MimeTypeUtils.tokenize(line).forEach(this::validateQuality));
            List<MediaType> accepted = headers.getAccept();
            // The 2026-07-28 client contract requires both response types. responseMode
            // chooses server output; it does not relax this entry's strict Accept policy.
            if (!accepts(accepted, MediaType.APPLICATION_JSON) || !accepts(accepted, MediaType.TEXT_EVENT_STREAM)) {
                throw failure(406, "Both JSON and SSE must be accepted", null);
            }
        } catch (IllegalArgumentException error) {
            throw failure(400, "Invalid media headers", null);
        }
        try {
            List<String> lengths = headers.get(HttpHeaders.CONTENT_LENGTH);
            if (Objects.nonNull(lengths) && (lengths.size() != 1 || headers.getContentLength() < 0)) {
                throw failure(400, "Invalid content length", null);
            }
            if (headers.getContentLength() > config.getMaxRequestBytes()) {
                throw failure(413, "Request body exceeds the configured limit", null);
            }
        } catch (NumberFormatException error) {
            throw failure(400, "Invalid content length", null);
        }
    }

    private void validateQuality(final String range) {
        boolean seen = false;
        boolean quoted = false;
        int start = 0;
        int i = 0;
        while (i <= range.length()) {
            char ch = i == range.length() ? ';' : range.charAt(i);
            i++;
            if (ch == '\\' && quoted) {
                i++;
            } else if (ch == '"') {
                quoted = !quoted;
            } else if (ch == ';' && !quoted) {
                seen = checkQuality(range.substring(start, i - 1).trim(), seen);
                start = i;
            }
        }
        if (quoted) {
            throw new IllegalArgumentException("Unterminated quoted parameter");
        }
    }

    private boolean checkQuality(final String parameter, final boolean seen) {
        int equals = parameter.indexOf('=');
        String name = equals < 0 ? parameter : parameter.substring(0, equals).trim();
        if (!"q".equalsIgnoreCase(name)) {
            return seen;
        }
        if (seen || !QUALITY.matcher(parameter).matches()) {
            throw new IllegalArgumentException("Invalid Accept quality");
        }
        return true;
    }

    private boolean accepts(final List<MediaType> accepted, final MediaType required) {
        return accepted.stream().anyMatch(type -> required.getType().equalsIgnoreCase(type.getType())
                && required.getSubtype().equalsIgnoreCase(type.getSubtype()) && type.getQualityValue() > 0);
    }

    private Mono<byte[]> read(final ServerWebExchange exchange, final AgentGatewayMcpConfig config) {
        return DataBufferUtils.join(exchange.getRequest().getBody(), config.getMaxRequestBytes())
                .map(buffer -> {
                    try {
                        byte[] bytes = new byte[buffer.readableByteCount()];
                        buffer.read(bytes);
                        return bytes;
                    } finally {
                        DataBufferUtils.release(buffer);
                    }
                }).defaultIfEmpty(new byte[0]);
    }

    private Mono<Void> handleFailure(final ServerWebExchange exchange, final AgentGatewayMcpConfig config, final JsonNode id,
                                     final Throwable error, final AgentMcpTerminalObservation terminal) {
        if (exchange.getResponse().isCommitted()) {
            return Mono.error(error);
        }
        ObjectNode response;
        int status;
        if (error instanceof AgentMcpProtocolException) {
            AgentMcpProtocolException protocol = (AgentMcpProtocolException) error;
            response = protocol.toResponse();
            status = protocol.getHttpStatus();
        } else if (error instanceof TransportFailure) {
            TransportFailure transport = (TransportFailure) error;
            response = mapper.createObjectNode().put("error", transport.getMessage());
            status = transport.status;
        } else if (error instanceof DataBufferLimitException) {
            response = mapper.createObjectNode().put("error", "Request body exceeds the configured limit");
            status = 413;
        } else if (error instanceof TimeoutException) {
            response = mapper.createObjectNode().put("error", "Request deadline exceeded");
            status = 504;
        } else {
            response = new AgentMcpProtocolException(500, -32603, "Internal error", id, null).toResponse();
            status = 500;
        }
        // Execution is already terminated. Bound the best-effort terminal error write too.
        return write(exchange, response, config, false, status)
                .onErrorResume(writeFailure -> {
                    recordFailure(terminal, writeFailure);
                    if (exchange.getResponse().isCommitted()) {
                        return Mono.error(writeFailure);
                    }
                    exchange.getResponse().setStatusCode(HttpStatus.INTERNAL_SERVER_ERROR);
                    return exchange.getResponse().setComplete();
                }).timeout(Duration.ofMillis(Math.min(1000, config.getTimeoutMs())));
    }

    private Mono<Void> write(final ServerWebExchange exchange, final ObjectNode response, final AgentGatewayMcpConfig config, final boolean sse, final int status) {
        return Mono.defer(() -> {
            byte[] bytes = encode(response, config.getMaxResponseBytes(), sse);
            exchange.getResponse().setStatusCode(HttpStatus.valueOf(status));
            HttpHeaders headers = exchange.getResponse().getHeaders();
            headers.remove(HttpHeaders.CONTENT_LENGTH);
            headers.remove("X-Accel-Buffering");
            headers.setContentType(sse ? MediaType.TEXT_EVENT_STREAM : MediaType.APPLICATION_JSON);
            headers.setCacheControl("no-store");
            if (sse) {
                headers.set("X-Accel-Buffering", "no");
            } else {
                headers.setContentLength(bytes.length);
            }
            return exchange.getResponse().writeWith(Mono.fromSupplier(() -> exchange.getResponse().bufferFactory().wrap(bytes))
                    .doOnDiscard(DataBuffer.class, DataBufferUtils::release));
        });
    }

    private Mono<Void> writeProgress(final ServerWebExchange exchange, final AgentMcpProgress progress, final Mono<ObjectNode> result,
                                     final AgentGatewayMcpConfig config) {
        HttpHeaders headers = exchange.getResponse().getHeaders();
        headers.remove(HttpHeaders.CONTENT_LENGTH);
        headers.setContentType(MediaType.TEXT_EVENT_STREAM);
        headers.setCacheControl("no-store");
        headers.set("X-Accel-Buffering", "no");
        return exchange.getResponse().writeAndFlushWith(progress.responses(result)
                .map(event -> Mono.fromSupplier(() -> exchange.getResponse().bufferFactory().wrap(encode(event, config.getMaxResponseBytes(), true)))
                        .doOnDiscard(DataBuffer.class, DataBufferUtils::release)));
    }

    private byte[] encode(final ObjectNode response, final int limit, final boolean sse) {
        LimitedOutput output = new LimitedOutput(limit);
        try {
            if (sse) {
                output.write(SSE_PREFIX);
            }
            // Do not let ObjectMapper close this output before the SSE suffix is written.
            mapper.writer().without(com.fasterxml.jackson.core.JsonGenerator.Feature.AUTO_CLOSE_TARGET).writeValue(output, response);
            if (sse) {
                output.write(SSE_SUFFIX);
            }
            return output.bytes();
        } catch (IOException error) {
            throw new AgentMcpProtocolException(500, -32603, "Response exceeds the configured limit or cannot be encoded", response.get("id"), null);
        }
    }

    private TransportFailure failure(final int status, final String message, final JsonNode id) {
        return new TransportFailure(status, message);
    }

    private static final class TransportFailure extends RuntimeException {

        private final int status;

        private TransportFailure(final int status, final String message) {
            super(message);
            this.status = status;
        }
    }

    private static final class LimitedOutput extends OutputStream {

        private final int limit;

        private final ByteArrayOutputStream bytes = new ByteArrayOutputStream();

        private LimitedOutput(final int limit) {
            this.limit = limit;
        }

        @Override
        public void write(final int value) throws IOException {
            check(1);
            bytes.write(value);
        }

        @Override
        public void write(final byte[] source, final int offset, final int length) throws IOException {
            check(length);
            bytes.write(source, offset, length);
        }

        private void check(final int length) throws IOException {
            if (length > limit - bytes.size()) {
                throw new IOException("Response limit exceeded");
            }
        }

        private byte[] bytes() {
            return bytes.toByteArray();
        }
    }
}
