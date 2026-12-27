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

package org.apache.shenyu.springboot.starter.plugin.ai.proxy;

import io.opentelemetry.api.OpenTelemetry;
import io.opentelemetry.api.trace.Span;
import io.opentelemetry.api.trace.SpanKind;
import io.opentelemetry.api.trace.StatusCode;
import io.opentelemetry.api.trace.Tracer;
import org.apache.shenyu.common.metrics.AiCallOutcome;
import org.apache.shenyu.common.tracing.AgentTraceContext;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiAttemptIdentity;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiAttemptTracer;
import reactor.util.context.ContextView;

import java.util.Locale;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicBoolean;

/**
 * Bounded {@code llm.call} spans using explicitly propagated Reactor context, without
 * thread-local scopes.
 *
 * <p>Each span is a child of the gateway server span when one was propagated, so an attempt
 * joins the trace of the request that caused it. When no trace context was propagated the
 * span is rooted at the OpenTelemetry root context and starts a new trace. Only the parent
 * span identity is carried over: baggage and unrelated application data never reach the
 * attempt span.</p>
 *
 * <p>Every attribute is bounded and carries no prompt, no response content, no credential and
 * no raw user identifier. A value the gateway did not observe is left out rather than reported
 * as a placeholder.</p>
 */
final class OpenTelemetryAiAttemptTracer implements AiAttemptTracer {

    private static final String SPAN_NAME = "llm.call";

    private final Tracer tracer;

    OpenTelemetryAiAttemptTracer(final OpenTelemetry telemetry) {
        this(telemetry.getTracer("org.apache.shenyu.plugin.ai.proxy"));
    }

    OpenTelemetryAiAttemptTracer(final Tracer tracer) {
        this.tracer = Objects.requireNonNull(tracer, "tracer must not be null");
    }

    @Override
    public Trace start(final AiAttemptIdentity identity, final ContextView parentContext) {
        final Span span = tracer.spanBuilder(SPAN_NAME)
                .setSpanKind(SpanKind.CLIENT)
                .setParent(parent(parentContext))
                .startSpan();
        record(span, identity);
        final AtomicBoolean ended = new AtomicBoolean();
        return (outcome, httpStatus) -> {
            if (!ended.compareAndSet(false, true)) {
                return;
            }
            try {
                record(span, outcome, httpStatus);
            } finally {
                span.end();
            }
        };
    }

    private void record(final Span span, final AiAttemptIdentity identity) {
        try {
            span.setAttribute("shenyu.ai.request_id", identity.request().getRequestId());
            // The tenant is a trusted deployment scope, not a user identity. The subject and the
            // api key identify a user or a credential and stay out of the default profile.
            if (Objects.nonNull(identity.request().getTenant())) {
                span.setAttribute("shenyu.ai.tenant", identity.request().getTenant());
            }
            span.setAttribute("shenyu.ai.attempt", identity.attemptNumber());
            span.setAttribute("shenyu.ai.kind", identity.kind().name().toLowerCase(Locale.ROOT));
            span.setAttribute("shenyu.ai.streaming", identity.streaming());
            span.setAttribute("shenyu.ai.provider", identity.route().provider());
            span.setAttribute("shenyu.ai.client_protocol", identity.route().clientProtocol());
            if (Objects.nonNull(identity.route().targetProtocol())) {
                span.setAttribute("shenyu.ai.target_protocol", identity.route().targetProtocol());
            }
            if (Objects.nonNull(identity.route().requestedModel())) {
                span.setAttribute("shenyu.ai.requested_model", identity.route().requestedModel());
            }
            if (Objects.nonNull(identity.route().resolvedModel())) {
                span.setAttribute("shenyu.ai.resolved_model", identity.route().resolvedModel());
            }
        } catch (RuntimeException ignored) {
            // An attribute the tracer rejects must not fail the upstream attempt.
        }
    }

    private void record(final Span span, final AiCallOutcome outcome, final Integer httpStatus) {
        try {
            if (Objects.nonNull(httpStatus)) {
                span.setAttribute("shenyu.ai.status", httpStatus);
            }
            if (Objects.nonNull(outcome)) {
                span.setAttribute("shenyu.ai.outcome", outcome.name().toLowerCase(Locale.ROOT));
            }
            if (AiCallOutcome.ERROR == outcome || AiCallOutcome.TIMEOUT == outcome || AiCallOutcome.CANCELLED == outcome) {
                span.setStatus(StatusCode.ERROR);
            }
        } catch (RuntimeException ignored) {
            // A rejected attribute must not fail the upstream attempt.
        }
    }

    /**
     * Resolve the parent of the attempt span from the explicitly propagated Reactor context.
     *
     * @param parentContext the reactor context of the request
     * @return the parent context, or the root context when the deployment propagates none
     */
    private static io.opentelemetry.context.Context parent(final ContextView parentContext) {
        Object value = parentContext.getOrDefault(AgentTraceContext.GATEWAY_REACTOR_CONTEXT_KEY, null);
        if (!(value instanceof io.opentelemetry.context.Context gateway) || !Span.fromContext(gateway).getSpanContext().isValid()) {
            value = parentContext.getOrDefault(io.opentelemetry.context.Context.class, null);
        }
        io.opentelemetry.context.Context parent = io.opentelemetry.context.Context.root();
        if (value instanceof io.opentelemetry.context.Context context) {
            // Keep only the parent span identity, never baggage or unrelated application data.
            parent = parent.with(Span.wrap(Span.fromContext(context).getSpanContext()));
        }
        return parent;
    }
}
