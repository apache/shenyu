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
import com.fasterxml.jackson.databind.node.JsonNodeFactory;
import com.fasterxml.jackson.databind.node.ObjectNode;
import org.apache.shenyu.common.dto.AgentGatewayMcpConfig;
import org.springframework.http.HttpStatus;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;

import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ArrayBlockingQueue;
import java.util.concurrent.atomic.AtomicReference;

/** A bounded progress channel owned exclusively by one authorized tool invocation. */
public final class AgentMcpProgress {

    static final int INVALID_PARAMS = -32602;

    private static final int QUEUE_SIZE = 8;

    private static final int MAX_TOKEN_LENGTH = 128;

    private static final String TOKEN = "progressToken";

    private final JsonNode token;

    private final Sinks.Many<ObjectNode> updates = Sinks.many().unicast().onBackpressureBuffer(new ArrayBlockingQueue<>(QUEUE_SIZE));

    private AgentMcpProgress(final JsonNode token) {
        this.token = token;
    }

    static AgentMcpProgress forRequest(final AgentMcpRequest request, final AgentGatewayMcpConfig config, final Set<String> grants) {
        ObjectNode params = request.getParams();
        String name = params.path("name").textValue();
        if (!"tools/call".equals(request.getMethod()) || !grants.contains(name) || !config.getProgressTools().contains(name)) {
            return null;
        }
        JsonNode token = params.path("_meta").get(TOKEN);
        if (Objects.isNull(token)) {
            return null;
        }
        boolean validString = token.isTextual() && token.textValue().length() <= MAX_TOKEN_LENGTH;
        if (!validString && !(token.isIntegralNumber() && token.canConvertToLong())) {
            throw new AgentMcpProtocolException(HttpStatus.BAD_REQUEST.value(), INVALID_PARAMS, "Invalid progress token", request.getId(), null);
        }
        return new AgentMcpProgress(token);
    }

    /**
     * Publish only validated numeric fields to the caller owning this invocation.
     * @param progress current amount
     * @param total optional total
     */
    public void publish(final JsonNode progress, final JsonNode total) {
        ObjectNode event = JsonNodeFactory.instance.objectNode().put("jsonrpc", "2.0").put("method", "notifications/progress");
        ObjectNode params = event.putObject("params");
        params.set(TOKEN, token);
        params.set("progress", progress);
        if (Objects.nonNull(total)) {
            params.set("total", total);
        }
        if (updates.tryEmitNext(event).isFailure()) {
            throw new IllegalStateException("Progress consumer unavailable");
        }
    }

    Flux<ObjectNode> responses(final Mono<ObjectNode> execution) {
        AtomicReference<ObjectNode> result = new AtomicReference<>();
        Mono<ObjectNode> run = execution.contextWrite(context -> context.put(AgentMcpProgress.class, this))
                .switchIfEmpty(Mono.error(() -> new IllegalStateException("Missing terminal tool response")))
                .doOnNext(result::set).doOnSuccess(ignored -> updates.tryEmitComplete()).then(Mono.empty());
        return Flux.merge(1, updates.asFlux(), run).concatWith(Mono.fromSupplier(result::get));
    }

    /** A progress-enabled remote call must return an HTTP 200 event stream. */
    public static final class UpstreamStreamException extends IllegalStateException {

        static final String MESSAGE = "Upstream did not return a progress stream";

        private static final long serialVersionUID = 1L;

        /** Report the protocol mismatch without disclosing the upstream response. */
        public UpstreamStreamException() {
            super(MESSAGE);
        }
    }

    /** A legacy adapter must reject progress before starting any upstream handshake. */
    public static final class UnsupportedProfileException extends IllegalArgumentException {

        private static final long serialVersionUID = 1L;

        /** Reject calls on a non-streaming binding. */
        public UnsupportedProfileException() {
            super("Legacy tools do not support progress");
        }
    }
}
