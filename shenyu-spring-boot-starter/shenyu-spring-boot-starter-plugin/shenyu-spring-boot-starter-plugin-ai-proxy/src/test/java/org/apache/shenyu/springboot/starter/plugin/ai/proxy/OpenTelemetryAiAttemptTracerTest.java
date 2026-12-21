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

import io.opentelemetry.api.common.AttributeKey;
import io.opentelemetry.api.trace.Span;
import io.opentelemetry.api.trace.SpanId;
import io.opentelemetry.api.trace.SpanKind;
import io.opentelemetry.api.trace.StatusCode;
import io.opentelemetry.sdk.OpenTelemetrySdk;
import io.opentelemetry.sdk.testing.exporter.InMemorySpanExporter;
import io.opentelemetry.sdk.trace.SdkTracerProvider;
import io.opentelemetry.sdk.trace.data.SpanData;
import io.opentelemetry.sdk.trace.export.SimpleSpanProcessor;
import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AiAttemptRoute;
import org.apache.shenyu.common.metrics.AiCallOutcome;
import org.apache.shenyu.common.tracing.AgentTraceContext;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiAttemptIdentity;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiAttemptTracer;
import org.junit.jupiter.api.Test;
import reactor.util.context.Context;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * The {@code llm.call} span of an upstream AI attempt.
 */
class OpenTelemetryAiAttemptTracerTest {

    @Test
    void theSpanIsNamedLlmCallAndIsAClientSpan() {
        try (Fixture fixture = new Fixture()) {
            fixture.tracer.start(identity(context(), 1, AiAttemptEvent.Kind.PRIMARY, false), Context.empty())
                    .finish(AiCallOutcome.SUCCESS, 200);

            SpanData span = fixture.single();
            assertEquals("llm.call", span.getName());
            assertEquals(SpanKind.CLIENT, span.getKind());
        }
    }

    @Test
    void theSpanCarriesTheBoundedAttemptAttributes() {
        try (Fixture fixture = new Fixture()) {
            fixture.tracer.start(identity(context(), 3, AiAttemptEvent.Kind.FALLBACK, true), Context.empty())
                    .finish(AiCallOutcome.SUCCESS, 200);

            SpanData span = fixture.single();
            assertEquals("request", span.getAttributes().get(AttributeKey.stringKey("shenyu.ai.request_id")));
            assertEquals(3, span.getAttributes().get(AttributeKey.longKey("shenyu.ai.attempt")));
            assertEquals("fallback", span.getAttributes().get(AttributeKey.stringKey("shenyu.ai.kind")));
            assertEquals(true, span.getAttributes().get(AttributeKey.booleanKey("shenyu.ai.streaming")));
            assertEquals("openai", span.getAttributes().get(AttributeKey.stringKey("shenyu.ai.provider")));
            assertEquals("openai-chat", span.getAttributes().get(AttributeKey.stringKey("shenyu.ai.client_protocol")));
            assertEquals("openai-responses", span.getAttributes().get(AttributeKey.stringKey("shenyu.ai.target_protocol")));
            assertEquals("requested", span.getAttributes().get(AttributeKey.stringKey("shenyu.ai.requested_model")));
            assertEquals("resolved", span.getAttributes().get(AttributeKey.stringKey("shenyu.ai.resolved_model")));
            assertEquals(200L, span.getAttributes().get(AttributeKey.longKey("shenyu.ai.status")));
            assertEquals("success", span.getAttributes().get(AttributeKey.stringKey("shenyu.ai.outcome")));
        }
    }

    @Test
    void theSpanCarriesNoUserIdentityAndNoCredential() {
        try (Fixture fixture = new Fixture()) {
            fixture.tracer.start(identity(identifiedContext(), 1, AiAttemptEvent.Kind.PRIMARY, false), Context.empty())
                    .finish(AiCallOutcome.SUCCESS, 200);

            SpanData span = fixture.single();
            assertNull(span.getAttributes().get(AttributeKey.stringKey("shenyu.ai.subject")));
            assertNull(span.getAttributes().get(AttributeKey.stringKey("shenyu.ai.api_key")));
            for (AttributeKey<?> key : span.getAttributes().asMap().keySet()) {
                assertFalse(key.getKey().contains("subject"));
                assertFalse(key.getKey().contains("api_key"));
            }
        }
    }

    @Test
    void anAbsentTenantStaysAbsent() {
        try (Fixture fixture = new Fixture()) {
            fixture.tracer.start(identity(context(), 1, AiAttemptEvent.Kind.PRIMARY, false), Context.empty())
                    .finish(AiCallOutcome.SUCCESS, 200);

            assertNull(fixture.single().getAttributes().get(AttributeKey.stringKey("shenyu.ai.tenant")));
        }
    }

    @Test
    void theSpanIsAChildOfTheGatewayServerSpan() {
        try (Fixture fixture = new Fixture()) {
            Span server = fixture.sdk.getTracer("gateway").spanBuilder("gateway-request").startSpan();
            io.opentelemetry.context.Context parent = io.opentelemetry.context.Context.root().with(server);

            fixture.tracer.start(identity(context(), 1, AiAttemptEvent.Kind.PRIMARY, false),
                    Context.of(AgentTraceContext.GATEWAY_REACTOR_CONTEXT_KEY, parent))
                    .finish(AiCallOutcome.SUCCESS, 200);
            server.end();

            List<SpanData> spans = fixture.exporter.getFinishedSpanItems();
            assertEquals(2, spans.size());
            SpanData attempt = spans.stream()
                    .filter(span -> "llm.call".equals(span.getName()))
                    .findFirst()
                    .orElseThrow();
            SpanData gateway = spans.stream()
                    .filter(span -> "gateway-request".equals(span.getName()))
                    .findFirst()
                    .orElseThrow();
            assertEquals(gateway.getSpanId(), attempt.getParentSpanId());
            assertEquals(gateway.getTraceId(), attempt.getTraceId());
        }
    }

    @Test
    void anInvalidParentContextFallsBackToTheRootContext() {
        try (Fixture fixture = new Fixture()) {
            fixture.tracer.start(identity(context(), 1, AiAttemptEvent.Kind.PRIMARY, false),
                    Context.of(AgentTraceContext.GATEWAY_REACTOR_CONTEXT_KEY, "not-a-context"))
                    .finish(AiCallOutcome.SUCCESS, 200);

            SpanData span = fixture.single();
            assertEquals(SpanId.getInvalid(), span.getParentSpanId());
        }
    }

    @Test
    void aFailedAttemptEndsTheSpanWithAnErrorStatus() {
        try (Fixture fixture = new Fixture()) {
            fixture.tracer.start(identity(context(), 1, AiAttemptEvent.Kind.PRIMARY, false), Context.empty())
                    .finish(AiCallOutcome.TIMEOUT, null);

            SpanData span = fixture.single();
            assertEquals(StatusCode.ERROR, span.getStatus().getStatusCode());
            assertEquals("timeout", span.getAttributes().get(AttributeKey.stringKey("shenyu.ai.outcome")));
            assertNull(span.getAttributes().get(AttributeKey.longKey("shenyu.ai.status")));
        }
    }

    @Test
    void aCancelledAttemptEndsTheSpanWithAnErrorStatus() {
        try (Fixture fixture = new Fixture()) {
            fixture.tracer.start(identity(context(), 1, AiAttemptEvent.Kind.PRIMARY, false), Context.empty())
                    .finish(AiCallOutcome.CANCELLED, null);

            assertEquals(StatusCode.ERROR, fixture.single().getStatus().getStatusCode());
        }
    }

    @Test
    void aSuccessfulAttemptEndsTheSpanWithoutAnErrorStatus() {
        try (Fixture fixture = new Fixture()) {
            fixture.tracer.start(identity(context(), 1, AiAttemptEvent.Kind.PRIMARY, false), Context.empty())
                    .finish(AiCallOutcome.SUCCESS, 200);

            assertEquals(StatusCode.UNSET, fixture.single().getStatus().getStatusCode());
        }
    }

    @Test
    void endingTheTraceTwiceEndsTheSpanOnlyOnce() {
        try (Fixture fixture = new Fixture()) {
            AiAttemptTracer.Trace trace = fixture.tracer.start(identity(context(), 1, AiAttemptEvent.Kind.PRIMARY, false),
                    Context.empty());
            trace.finish(AiCallOutcome.SUCCESS, 200);
            trace.finish(AiCallOutcome.ERROR, 500);

            assertEquals(1, fixture.exporter.getFinishedSpanItems().size());
        }
    }

    @Test
    void withoutATracerTheGatewayCreatesNoSpanAtAll() {
        try (Fixture fixture = new Fixture()) {
            AiAttemptTracer.Trace trace = AiAttemptTracer.noop().start(identity(context(), 1, AiAttemptEvent.Kind.PRIMARY, false),
                    Context.empty());
            trace.finish(AiCallOutcome.SUCCESS, 200);

            assertTrue(fixture.exporter.getFinishedSpanItems().isEmpty());
        }
    }

    private static AgentRequestContext context() {
        return new AgentRequestContext("request", "llm", "selector", "rule");
    }

    private static AgentRequestContext identifiedContext() {
        return new AgentRequestContext("request", "llm", "selector", "rule")
                .withIdentity("trusted-tenant", "private-subject")
                .withApiKeyId("private-api-key");
    }

    private static AiAttemptRoute route() {
        return new AiAttemptRoute("openai", "openai-chat", "openai-responses", "requested", "resolved");
    }

    private static AiAttemptIdentity identity(final AgentRequestContext request, final int attemptNumber,
                                               final AiAttemptEvent.Kind kind, final boolean streaming) {
        return new AiAttemptIdentity(request, attemptNumber, kind, route(), streaming);
    }

    private static final class Fixture implements AutoCloseable {

        private final InMemorySpanExporter exporter = InMemorySpanExporter.create();

        private final SdkTracerProvider provider = SdkTracerProvider.builder()
                .addSpanProcessor(SimpleSpanProcessor.create(exporter))
                .build();

        private final OpenTelemetrySdk sdk = OpenTelemetrySdk.builder().setTracerProvider(provider).build();

        private final OpenTelemetryAiAttemptTracer tracer = new OpenTelemetryAiAttemptTracer(sdk);

        private SpanData single() {
            List<SpanData> spans = exporter.getFinishedSpanItems();
            assertEquals(1, spans.size());
            return spans.get(0);
        }

        @Override
        public void close() {
            provider.close();
        }
    }
}
