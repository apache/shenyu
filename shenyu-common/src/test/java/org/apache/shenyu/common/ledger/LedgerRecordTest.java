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

package org.apache.shenyu.common.ledger;

import org.junit.jupiter.api.Test;

import java.math.BigDecimal;
import java.time.Instant;
import java.util.HashMap;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class LedgerRecordTest {

    private static final Instant OBSERVED_AT = Instant.parse("2026-01-01T00:00:00Z");

    private static final LedgerRecord.Facts FACTS = new LedgerRecord.Facts(null, null, null, null, null, null,
            "provider", "requested-model", "model", "client-protocol", "native-protocol", null, null);

    private static final LedgerRecord.Usage REPORTED_USAGE = new LedgerRecord.Usage(100L, 50L, 150L, null, Map.of(),
            LedgerRecord.Quality.REPORTED, LedgerRecord.Origin.PROVIDER_REPORTED);

    private static final LedgerRecord.Estimate ESTIMATE = estimate("1.00");

    @Test
    void keepsOptionalFactsAbsentAndEnforcesTextBounds() {
        assertNull(LedgerRecord.optional(null));
        assertThrows(IllegalArgumentException.class, () -> LedgerRecord.required(null));
    }

    @Test
    void acceptsMaximumFactLengthAndRejectsUnboundedOrInvalidUnicodeFacts() {
        final String maximumLength = "x".repeat(256);
        assertEquals(maximumLength, LedgerRecord.required(maximumLength));
        assertThrows(IllegalArgumentException.class, () -> LedgerRecord.optional("x".repeat(257)));
        assertThrows(IllegalArgumentException.class, () -> LedgerRecord.optional(String.valueOf((char) 0xD800)));
        assertThrows(IllegalArgumentException.class, () -> LedgerRecord.optional("line\nbreak"));
        assertThrows(IllegalArgumentException.class, () -> LedgerRecord.optional(" padded"));
    }

    @Test
    void validatesSequenceAndRevaluationReferences() {
        assertEquals(LedgerRecord.Kind.LOGICAL, record(LedgerRecord.Kind.LOGICAL, 0, 1, null, null).kind());
        assertThrows(IllegalArgumentException.class, () -> record(LedgerRecord.Kind.LOGICAL, 1, 1, null, null));
        assertThrows(IllegalArgumentException.class, () -> record(LedgerRecord.Kind.ATTEMPT, 0, 1, null, null));
        assertThrows(IllegalArgumentException.class, () -> record(LedgerRecord.Kind.REVALUATION, 1, 1, null, "valuation"));
        assertThrows(IllegalArgumentException.class, () -> record(LedgerRecord.Kind.ATTEMPT, 1, -1, null, null));
    }

    @Test
    void unavailableUsageStaysUnknownAndCannotCarryQuantities() {
        final LedgerRecord.Usage unknown = LedgerRecord.Usage.unavailable(LedgerRecord.Quality.UNKNOWN);
        assertNull(unknown.inputTokens());
        assertNull(unknown.outputTokens());
        assertEquals(LedgerRecord.Origin.UNKNOWN, unknown.origin());
        assertThrows(IllegalArgumentException.class, () -> new LedgerRecord.Usage(0L, null, null, null, Map.of(),
                LedgerRecord.Quality.UNKNOWN, LedgerRecord.Origin.UNKNOWN));
    }

    @Test
    void enforcesUsageCategoryLimitAndOriginQualityPairing() {
        final Map<String, Long> categories = new HashMap<>();
        for (int index = 0; index < 33; index++) {
            categories.put("category-" + index, 0L);
        }
        assertThrows(IllegalArgumentException.class, () -> new LedgerRecord.Usage(0L, 0L, 0L, null, categories,
                LedgerRecord.Quality.REPORTED, LedgerRecord.Origin.PROVIDER_REPORTED));
        assertThrows(IllegalArgumentException.class, () -> new LedgerRecord.Usage(0L, 0L, 0L, null, Map.of(),
                LedgerRecord.Quality.REPORTED, LedgerRecord.Origin.GATEWAY_ESTIMATE));
        assertEquals(0L, new LedgerRecord.Usage(0L, 0L, 0L, null, Map.of("cache", 0L),
                LedgerRecord.Quality.REPORTED, LedgerRecord.Origin.PROVIDER_REPORTED).inputTokens());
    }

    @Test
    void sameEvidenceIgnoresIdsTimesAndAttemptEstimates() {
        final LedgerRecord first = attempt("first", ESTIMATE, OBSERVED_AT, OBSERVED_AT);
        final LedgerRecord second = attempt("second", estimate("9.00"), OBSERVED_AT.plusSeconds(1), OBSERVED_AT.plusSeconds(2));
        assertTrue(first.sameEvidence(second));
        assertFalse(first.sameEvidence(attemptWithOutcome("second", "failed")));
    }

    @Test
    void sameEvidenceIncludesRevaluationEstimateButIgnoresDeliveryTimes() {
        final LedgerRecord first = revaluation("attempt", "revision", ESTIMATE, OBSERVED_AT, OBSERVED_AT);
        final LedgerRecord duplicate = revaluation("attempt", "revision", ESTIMATE, OBSERVED_AT.plusSeconds(1), OBSERVED_AT.plusSeconds(2));
        final LedgerRecord changedPrice = revaluation("attempt", "revision", estimate("2.00"), OBSERVED_AT, OBSERVED_AT);
        assertTrue(first.sameEvidence(duplicate));
        assertFalse(first.sameEvidence(changedPrice));
    }

    private static LedgerRecord.Estimate estimate(final String amount) {
        return new LedgerRecord.Estimate(LedgerRecord.PriceStatus.ESTIMATED, new BigDecimal(amount), "USD", "price-v1", "source",
                OBSERVED_AT, null, OBSERVED_AT, BigDecimal.ONE, BigDecimal.ONE);
    }

    private static LedgerRecord record(final LedgerRecord.Kind kind, final int attemptNumber, final int expectedAttempts,
                                       final String originalId, final String valuationId) {
        return new LedgerRecord("record", kind, originalId, valuationId, "invocation", attemptNumber, "primary", OBSERVED_AT,
                OBSERVED_AT, FACTS, REPORTED_USAGE, ESTIMATE, "success", 200, expectedAttempts, 1, false);
    }

    private static LedgerRecord attempt(final String id, final LedgerRecord.Estimate estimate,
                                        final Instant observedAt, final Instant recordedAt) {
        return new LedgerRecord(id, LedgerRecord.Kind.ATTEMPT, null, null, "invocation", 1, "primary", observedAt,
                recordedAt, FACTS, REPORTED_USAGE, estimate, "success", 200, 1, 1, false);
    }

    private static LedgerRecord attemptWithOutcome(final String id, final String outcome) {
        return new LedgerRecord(id, LedgerRecord.Kind.ATTEMPT, null, null, "invocation", 1, "primary", OBSERVED_AT,
                OBSERVED_AT, FACTS, REPORTED_USAGE, ESTIMATE, outcome, 200, 1, 1, false);
    }

    private static LedgerRecord revaluation(final String originalId, final String valuationId, final LedgerRecord.Estimate estimate,
                                            final Instant observedAt, final Instant recordedAt) {
        return new LedgerRecord("revaluation", LedgerRecord.Kind.REVALUATION, originalId, valuationId, "invocation", 1,
                "primary", observedAt, recordedAt, FACTS, REPORTED_USAGE, estimate, "success", 200, 1, 1, false);
    }
}
