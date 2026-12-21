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

import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.metrics.AiCallOutcome;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiTransportException;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;
import org.springframework.core.io.buffer.DataBufferLimitException;
import reactor.util.context.Context;

import java.io.IOException;
import java.util.concurrent.TimeoutException;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AiObservationSupport}.
 */
class AiObservationSupportTest {

    @Test
    void invalidIdReplacementPreservesAttributionFacts() {
        AgentRequestContext existing = new AgentRequestContext("bad id", "llm", "old-selector", "old-rule")
                .withIdentity("tenant", "subject")
                .withTarget("target", "operation", "v1")
                .withConfigurationVersion(7L)
                .withApiKeyId("api-key");

        AgentRequestContext replaced = AiObservationSupport.context(
                Context.of(AgentRequestContext.REACTOR_KEY, existing), "proxy-selector", "proxy-rule");

        assertNotSame(existing, replaced);
        assertNotEquals("bad id", replaced.getRequestId());
        assertTrue(AgentRequestContext.isReusableRequestId(replaced.getRequestId()));
        assertEquals("proxy-selector", replaced.getSelectorId());
        assertEquals("proxy-rule", replaced.getRuleId());
        assertEquals("tenant", replaced.getTenant());
        assertEquals("subject", replaced.getSubject());
        assertEquals("target", replaced.getTarget());
        assertEquals("operation", replaced.getOperation());
        assertEquals("v1", replaced.getProtocolVersion());
        assertEquals(Long.valueOf(7L), replaced.getConfigurationVersion());
        assertEquals("api-key", replaced.getApiKeyId());
    }

    @Test
    void invalidIdReplacementWithoutOwnerKeepsExistingRouteIdentity() {
        AgentRequestContext existing = new AgentRequestContext("bad id", "llm", "old-selector", "old-rule")
                .withIdentity("tenant", "subject");

        AgentRequestContext replaced = AiObservationSupport.context(
                Context.of(AgentRequestContext.REACTOR_KEY, existing), null, null);

        assertNotEquals("bad id", replaced.getRequestId());
        assertEquals("old-selector", replaced.getSelectorId());
        assertEquals("old-rule", replaced.getRuleId());
        assertEquals("tenant", replaced.getTenant());
        assertEquals("subject", replaced.getSubject());
    }

    @Test
    void validIdRefreshesRouteIdentityAndPreservesAttribution() {
        AgentRequestContext existing = new AgentRequestContext("existing", "llm", "old-selector", "old-rule")
                .withApiKeyId("api-key");

        AgentRequestContext refreshed = AiObservationSupport.context(
                Context.of(AgentRequestContext.REACTOR_KEY, existing), "proxy-selector", "proxy-rule");

        assertEquals("existing", refreshed.getRequestId());
        assertEquals("proxy-selector", refreshed.getSelectorId());
        assertEquals("proxy-rule", refreshed.getRuleId());
        assertEquals("api-key", refreshed.getApiKeyId());
    }

    @Test
    void testContextReusesAuthoritativeContextAndBuildsAnonymousStandaloneContext() {
        AgentRequestContext existing = new AgentRequestContext("req-1", "llm", "selector-1", "rule-1");

        assertSame(existing, AiObservationSupport.context(
                Context.of(AgentRequestContext.REACTOR_KEY, existing), null, null));
        AgentRequestContext refreshed = AiObservationSupport.context(
                Context.of(AgentRequestContext.REACTOR_KEY, existing), "ignored-selector", "ignored-rule");
        assertEquals("req-1", refreshed.getRequestId());
        assertEquals("ignored-selector", refreshed.getSelectorId());
        assertEquals("ignored-rule", refreshed.getRuleId());

        AgentRequestContext standalone = AiObservationSupport.context(Context.empty(), "selector-2", "rule-2");
        assertNotNull(standalone.getRequestId());
        assertEquals("llm", standalone.getTrafficType());
        assertEquals("selector-2", standalone.getSelectorId());
        assertEquals("rule-2", standalone.getRuleId());

        AgentRequestContext unrelated = AiObservationSupport.context(Context.of("other-key", "value"), null, null);
        assertNotSame(standalone, unrelated);
        assertNull(unrelated.getSelectorId());
        assertNull(unrelated.getRuleId());
    }

    @Test
    void testOutcomeDetectsTimeoutInBoundedCauseChain() {
        assertEquals(AiCallOutcome.TIMEOUT, AiObservationSupport.outcome(new TimeoutException("direct")));
        assertEquals(AiCallOutcome.TIMEOUT,
                AiObservationSupport.outcome(new IllegalStateException("outer", new IOException("middle", new TimeoutException("deep")))));

        Throwable deepChain = new TimeoutException("deep");
        for (int i = 0; i < 20; i++) {
            deepChain = new IllegalStateException("wrap-" + i, deepChain);
        }
        assertEquals(AiCallOutcome.ERROR, AiObservationSupport.outcome(deepChain));
    }

    @ParameterizedTest
    @EnumSource(value = AiTransportException.Kind.class,
            names = {"CONNECT_TIMEOUT", "RESPONSE_HEADER_TIMEOUT", "STREAM_IDLE_TIMEOUT", "STREAM_DURATION_TIMEOUT"})
    void testOutcomeMapsTimeoutTransportKinds(final AiTransportException.Kind kind) {
        assertEquals(AiCallOutcome.TIMEOUT,
                AiObservationSupport.outcome(new AiTransportException(kind, "timeout", null)));
    }

    @ParameterizedTest
    @EnumSource(value = AiTransportException.Kind.class,
            names = {"CONNECTION_POOL_TIMEOUT", "REQUEST_TOO_LARGE", "RESPONSE_TOO_LARGE", "DNS_FAILURE",
                    "TLS_FAILURE", "CONNECTION_RESET", "IO_FAILURE", "UNKNOWN"})
    void testOutcomeMapsNonTimeoutTransportKindsToError(final AiTransportException.Kind kind) {
        assertEquals(AiCallOutcome.ERROR,
                AiObservationSupport.outcome(new AiTransportException(kind, "failure", null)));
    }

    @Test
    void testOutcomeMapsRejectedRequestsAndContentFailures() {
        assertEquals(AiCallOutcome.REJECTED,
                AiObservationSupport.outcome(new AiProxyException(AiProxyException.Kind.REQUEST, "bad request", null)));
        assertEquals(AiCallOutcome.REJECTED,
                AiObservationSupport.outcome(new AiProxyException(AiProxyException.Kind.CONTENT, "bad content", null)));
        assertEquals(AiCallOutcome.REJECTED, AiObservationSupport.outcome(new DataBufferLimitException("too large")));
        assertEquals(AiCallOutcome.ERROR,
                AiObservationSupport.outcome(new AiProxyException(AiProxyException.Kind.PROVIDER, "provider", null)));
        assertEquals(AiCallOutcome.ERROR,
                AiObservationSupport.outcome(new AiProxyException(AiProxyException.Kind.TRANSPORT, "transport", null)));
        assertEquals(AiCallOutcome.ERROR,
                AiObservationSupport.outcome(new AiProxyException(AiProxyException.Kind.PROTOCOL, "protocol", null)));
        assertEquals(AiCallOutcome.ERROR, AiObservationSupport.outcome(new IllegalArgumentException("plain")));
    }
}
