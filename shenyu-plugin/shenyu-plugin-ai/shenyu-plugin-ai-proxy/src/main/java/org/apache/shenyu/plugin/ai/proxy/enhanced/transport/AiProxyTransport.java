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

package org.apache.shenyu.plugin.ai.proxy.enhanced.transport;

import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.springframework.core.io.buffer.DataBuffer;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

/**
 * Reactive transport for protocol-independent AI upstream requests.
 */
public interface AiProxyTransport {

    /**
     * Execute an upstream request.
     *
     * @param request upstream request
     * @return upstream response
     */
    Mono<AiUpstreamResponse> execute(AiUpstreamRequest request);

    /**
     * Check transport prerequisites before the forwarding attempt is registered.
     *
     * <p>A refusal from this check does not start an attempt. The default implementation
     * performs no checks. Failures detected after registration, such as DNS or connection
     * failures, remain part of the attempt.</p>
     *
     * <p>The gateway calls this before {@link #execute(AiUpstreamRequest)}. The streaming
     * path instead calls {@link #prepareStreaming(AiUpstreamRequest, Flux)} before it
     * registers the attempt.</p>
     *
     * @param request upstream request
     * @throws AiTransportException when the transport refuses the request before sending it
     * @throws AiProxyException when the request cannot be sent at all
     */
    default void precheck(final AiUpstreamRequest request) {
        // Existing transports can opt in to prechecking.
    }

    /**
     * Prepare a one-shot upload and return a cold publisher that starts it on subscription.
     *
     * <p>The gateway registers the attempt after preparation and before subscription.
     * A refusal during preparation does not start an attempt. Failures reported on the
     * returned publisher, such as an upload exceeding its budget while streaming, remain
     * part of the attempt.</p>
     *
     * @param request destination, method and end-to-end headers
     * @param body original upload
     * @return a single-use publisher of the upstream response
     * @throws AiProxyException when streaming uploads are unsupported or request metadata is invalid
     * @throws AiTransportException when the declared size exceeds the upload budget
     */
    default Mono<AiUpstreamResponse> prepareStreaming(final AiUpstreamRequest request, final Flux<DataBuffer> body) {
        throw new AiProxyException(AiProxyException.Kind.PROVIDER, "AI transport does not support passthrough uploads", null);
    }
}
