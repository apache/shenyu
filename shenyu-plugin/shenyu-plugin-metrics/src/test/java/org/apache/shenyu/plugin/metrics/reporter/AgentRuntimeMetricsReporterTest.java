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

package org.apache.shenyu.plugin.metrics.reporter;

import org.apache.shenyu.common.metrics.AgentRuntimeMetrics.AuthenticationReason;
import org.apache.shenyu.common.metrics.AgentRuntimeMetrics.AuthenticationSource;
import org.apache.shenyu.common.metrics.AgentRuntimeMetrics.Outcome;
import org.apache.shenyu.common.metrics.AgentRuntimeMetrics.Reason;
import org.apache.shenyu.common.metrics.AgentRuntimeMetrics.Traffic;
import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.plugin.metrics.constant.LabelNames;
import org.apache.shenyu.plugin.metrics.spi.MetricsRegister;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.verifyNoMoreInteractions;

class AgentRuntimeMetricsReporterTest {

    private final MetricsRegister register = mock(MetricsRegister.class);

    private final AgentRuntimeMetricsReporter reporter = new AgentRuntimeMetricsReporter(register);

    @Test
    void recordsAttemptLatencyAndAuthenticationRejectionsWithBoundedLabels() {
        reporter.attempt(AiAttemptEvent.Kind.FALLBACK, Outcome.RATE_LIMITED, 42);
        reporter.authenticationRejected(AuthenticationSource.KEY_AUTH, AuthenticationReason.INVALID_CONFIGURATION);
        String[] labels = {"fallback", "rate_limited"};
        verify(register).counterIncrement(LabelNames.AGENT_AI_ATTEMPTS_TOTAL, labels, 1);
        verify(register).recordTime(LabelNames.AGENT_AI_ATTEMPT_LATENCY, labels, 42);
        verify(register).counterIncrement(LabelNames.AUTHENTICATION_REJECTIONS_TOTAL, new String[]{"key_auth", "invalid_configuration"}, 1);
        verifyNoMoreInteractions(register);
    }

    @Test
    void releasesInflightGaugeWhenLatencyRecordingFails() {
        IllegalStateException failure = new IllegalStateException("registry failure");
        doThrow(failure).when(register).recordTime(LabelNames.AGENT_REQUEST_LATENCY, new String[]{"llm", "timeout"}, 17);
        reporter.started(Traffic.LLM);
        assertSame(failure, assertThrows(IllegalStateException.class, () -> reporter.finished(Traffic.LLM, Outcome.TIMEOUT, Reason.OTHER, 17)));
        verify(register).gaugeIncrement(LabelNames.AGENT_REQUESTS_INFLIGHT, new String[]{"llm"});
        verify(register).counterIncrement(LabelNames.AGENT_REQUESTS_TOTAL, new String[]{"llm", "timeout", "other"}, 1);
        verify(register).gaugeDecrement(LabelNames.AGENT_REQUESTS_INFLIGHT, new String[]{"llm"});
    }

    @Test
    void ignoresAllCallbacksAfterDeactivation() {
        reporter.deactivate();
        reporter.started(Traffic.MCP);
        reporter.finished(Traffic.MCP, Outcome.CANCELLED, Reason.NONE, 9);
        reporter.attempt(AiAttemptEvent.Kind.RETRY, Outcome.ERROR, 4);
        reporter.catalog(true);
        reporter.authenticationRejected(AuthenticationSource.KEY_AUTH, AuthenticationReason.CREDENTIAL_REJECTED);
        verifyNoInteractions(register);
    }
}
