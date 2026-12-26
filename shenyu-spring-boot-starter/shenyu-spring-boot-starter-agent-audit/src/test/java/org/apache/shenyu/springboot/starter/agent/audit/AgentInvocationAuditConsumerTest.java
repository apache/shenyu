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

package org.apache.shenyu.springboot.starter.agent.audit;

import org.apache.shenyu.common.audit.AgentInvocationAuditEvent;
import org.apache.shenyu.common.metrics.AiBudgetFacts;
import org.apache.shenyu.common.metrics.AiFallbackFacts;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Proves that the diagnostic line reports the fallback facts only when the record carries them.
 */
public final class AgentInvocationAuditConsumerTest {

    @Test
    void aRecordWithoutBudgetFactsDoesNotReportTheBudgetFields() {
        final AgentInvocationAuditEvent event = AgentInvocationAuditEvent.logical()
                .requestId("request")
                .outcome("SUCCESS")
                .reason("NONE")
                .build();

        final String line = AgentInvocationAuditConsumer.render(event);

        assertFalse(line.contains("timeoutBudgetMs"), line);
    }

    @Test
    void aRecordWithBudgetFactsReportsBothBudgetFields() {
        final AgentInvocationAuditEvent event = AgentInvocationAuditEvent.logical()
                .requestId("request")
                .outcome("SUCCESS")
                .reason("NONE")
                .budgetFacts(new AiBudgetFacts(300_000L, 297_500L))
                .build();

        final String line = AgentInvocationAuditConsumer.render(event);

        assertTrue(line.contains("timeoutBudgetMs=300000"), line);
        assertTrue(line.contains("remainingBudgetMs=297500"), line);
    }

    @Test
    void aZeroRemainingBudgetIsReported() {
        final AgentInvocationAuditEvent event = AgentInvocationAuditEvent.logical()
                .requestId("request")
                .outcome("SUCCESS")
                .reason("NONE")
                .budgetFacts(new AiBudgetFacts(300_000L, 0L))
                .build();

        final String line = AgentInvocationAuditConsumer.render(event);

        assertTrue(line.contains("remainingBudgetMs=0"), line);
    }

    @Test
    void aRecordWithoutARemainingBudgetOmitsOnlyThatField() {
        final AgentInvocationAuditEvent event = AgentInvocationAuditEvent.logical()
                .requestId("request")
                .outcome("SUCCESS")
                .reason("NONE")
                .budgetFacts(new AiBudgetFacts(300_000L, null))
                .build();

        final String line = AgentInvocationAuditConsumer.render(event);

        assertTrue(line.contains("timeoutBudgetMs=300000"), line);
        assertFalse(line.contains("remainingBudgetMs"), line);
        assertFalse(line.contains("remainingBudgetMs=null"), line);
    }

    @Test
    void aRecordWithBudgetFactsReportsTheInitialBudget() {
        final AgentInvocationAuditEvent event = AgentInvocationAuditEvent.logical()
                .requestId("request")
                .outcome("SUCCESS")
                .reason("NONE")
                .budgetFacts(new AiBudgetFacts(300_000L, null))
                .build();

        final String line = AgentInvocationAuditConsumer.render(event);

        assertTrue(line.contains("timeoutBudgetMs=300000"), line);
    }

    @Test
    void aRecordWithoutFallbackFactsDoesNotReportTheFallbackFields() {
        final AgentInvocationAuditEvent event = AgentInvocationAuditEvent.logical()
                .requestId("request")
                .outcome("SUCCESS")
                .reason("NONE")
                .build();

        final String line = AgentInvocationAuditConsumer.render(event);

        assertFalse(line.contains("fallbackFromProvider"), line);
        assertFalse(line.contains("fallbackReason"), line);
        assertFalse(line.contains("=null fallback"), line);
        assertFalse(line.contains("promptId="), line);
        assertFalse(line.contains("promptVersion="), line);
    }

    @Test
    void aRecordWithFallbackFactsReportsEveryFallbackField() {
        final AgentInvocationAuditEvent event = AgentInvocationAuditEvent.attempt(2)
                .requestId("request")
                .tenant("tenant-a")
                .promptRevision("summary", "r7")
                .outcome("SUCCESS")
                .reason("NONE")
                .fallbackFacts(new AiFallbackFacts("openai", "gpt-4", "anthropic", "claude",
                        AiFallbackFacts.Reason.UPSTREAM_STATUS))
                .build();

        final String line = AgentInvocationAuditConsumer.render(event);

        assertTrue(line.contains("tenant=tenant-a"), line);
        assertTrue(line.contains("promptId=summary promptVersion=r7"), line);
        assertTrue(line.contains("fallbackFromProvider=openai"), line);
        assertTrue(line.contains("fallbackFromModel=gpt-4"), line);
        assertTrue(line.contains("fallbackToProvider=anthropic"), line);
        assertTrue(line.contains("fallbackToModel=claude"), line);
        assertTrue(line.contains("fallbackReason=UPSTREAM_STATUS"), line);
    }

    @Test
    void aRecordWithPartialFallbackFactsOmitsUnobservedModels() {
        final AgentInvocationAuditEvent event = AgentInvocationAuditEvent.attempt(2)
                .requestId("request")
                .outcome("SUCCESS")
                .reason("NONE")
                .fallbackFacts(new AiFallbackFacts("openai", null, "anthropic", "claude",
                        AiFallbackFacts.Reason.UPSTREAM_STATUS))
                .build();

        final String line = AgentInvocationAuditConsumer.render(event);

        assertTrue(line.contains("fallbackFromProvider=openai"), line);
        assertFalse(line.contains("fallbackFromModel="), line);
        assertTrue(line.contains("fallbackToModel=claude"), line);
        assertTrue(line.contains("fallbackReason=UPSTREAM_STATUS"), line);
    }

    @Test
    void aRecordWithoutFallbackFactsKeepsItsOtherFields() {
        final AgentInvocationAuditEvent event = AgentInvocationAuditEvent.logical()
                .requestId("request")
                .outcome("SUCCESS")
                .reason("NONE")
                .provider("openai")
                .build();

        final String line = AgentInvocationAuditConsumer.render(event);

        assertTrue(line.contains("request=request"), line);
        assertTrue(line.contains("provider=openai"), line);
        assertTrue(line.contains("outcome=SUCCESS"), line);
        assertTrue(line.contains("timestamp="), line);
    }
}
