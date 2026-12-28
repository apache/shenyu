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

import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;

/**
 * Observes the upstream body boundary independently of any usage inspection.
 *
 * <p>The first upstream body byte is a transport fact: it happens whether or not the response can
 * be inspected for usage. Keeping it out of the usage tap means a binary response, an unsupported
 * content type and a response of an unknown protocol all report the boundary, and an empty chunk
 * never reports one because no byte arrived.</p>
 */
public final class AiUpstreamBodyObserver {

    /**
     * Create an observer.
     */
    private AiUpstreamBodyObserver() {
    }

    /**
     * Decorate an upstream response so the first non-empty body chunk records the boundary.
     *
     * <p>The body is decorated, not resubscribed: the returned response keeps the original
     * subscription, so the observation never reads the upstream twice and never changes the
     * backpressure of the existing chain.</p>
     *
     * @param response upstream response
     * @param observation current attempt observation
     * @return the same response with an observed body
     */
    public static AiUpstreamResponse observe(final AiUpstreamResponse response, final AiRequestObservation.Attempt observation) {
        return new AiUpstreamResponse(response.getStatusCode(), response.getHeaders(),
                response.getBody().doOnNext(chunk -> {
                    if (chunk.length > 0) {
                        observation.firstUpstreamByte();
                    }
                }));
    }
}
