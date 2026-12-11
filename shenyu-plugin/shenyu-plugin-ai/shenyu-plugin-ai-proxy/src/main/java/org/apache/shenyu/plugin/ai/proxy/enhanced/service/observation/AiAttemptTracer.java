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

import org.apache.shenyu.common.metrics.AiCallOutcome;
import reactor.util.context.ContextView;

import java.util.Objects;

/**
 * Optional tracing bridge; one span per actually started upstream attempt.
 *
 * <p>The AI Proxy does not depend on a tracing implementation. A deployment that traces the
 * gateway supplies one tracer, and the AI Proxy asks it for the span of each attempt it
 * starts. A deployment without tracing supplies nothing, and the AI Proxy then creates no
 * span at all.</p>
 *
 * <p>The span of an attempt follows the shared AI profile: it is named {@code llm.call}, it is
 * a child of the gateway server span rather than a new trace root, and it ends when the
 * upstream body was consumed, completed, failed or was cancelled. It covers the whole upstream
 * exchange, so it ends later than the arrival of the response headers.</p>
 *
 * <p>Every attribute of such a span is bounded and carries no prompt, no response content, no
 * credential and no raw user identifier. A value the gateway did not observe is left out
 * rather than reported as a placeholder.</p>
 */
@FunctionalInterface
public interface AiAttemptTracer {

    /**
     * Start the span of one attempt.
     *
     * @param identity the identity of the attempt
     * @param parentContext the reactor context that carries the explicitly propagated parent
     * @return exclusively owned trace, never null
     */
    Trace start(AiAttemptIdentity identity, ContextView parentContext);

    /**
     * A tracer that creates no trace, used when the deployment does not trace the gateway.
     *
     * @return the inert tracer
     */
    static AiAttemptTracer noop() {
        return (identity, parentContext) -> (outcome, httpStatus) -> {
        };
    }

    /**
     * Guard a tracer that a deployment supplied.
     *
     * @param tracer the supplied tracer, or null
     * @return the supplied tracer, or the inert one
     */
    static AiAttemptTracer orNoop(final AiAttemptTracer tracer) {
        return Objects.isNull(tracer) ? noop() : tracer;
    }

    /**
     * A request-local trace, independent of shared remote clients.
     */
    interface Trace {

        /**
         * End the trace with the outcome of the attempt.
         *
         * @param outcome the semantic outcome of the attempt
         * @param httpStatus the upstream status, or null when no response was received
         */
        void finish(AiCallOutcome outcome, Integer httpStatus);
    }
}
