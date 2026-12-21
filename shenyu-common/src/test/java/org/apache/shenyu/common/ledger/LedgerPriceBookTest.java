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
import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;

class LedgerPriceBookTest {

    private static final Instant START = Instant.parse("2026-01-01T00:00:00Z");

    private static final LedgerRecord.Facts FACTS = new LedgerRecord.Facts(null, null, null, null, null, null,
            "provider", null, "model", "client-protocol", "native-protocol", null, null);

    @Test
    void acceptsRatePrecisionAndScaleLimits() {
        price("precision", new BigDecimal("123456789012345678"), BigDecimal.ZERO);
        price("scale", new BigDecimal("1E+12"), new BigDecimal("0." + "0".repeat(11) + "1"));
    }

    @Test
    void rejectsOutOfRangeRatePrecisionScaleAndNegativeAmounts() {
        assertThrows(IllegalArgumentException.class, () -> price("precision", new BigDecimal("1234567890123456789"), BigDecimal.ZERO));
        assertThrows(IllegalArgumentException.class, () -> price("scale", new BigDecimal("1E+13"), BigDecimal.ZERO));
        assertThrows(IllegalArgumentException.class, () -> price("scale", new BigDecimal("1E-13"), BigDecimal.ZERO));
        assertThrows(IllegalArgumentException.class, () -> price("negative", BigDecimal.ONE.negate(), BigDecimal.ZERO));
    }

    @Test
    void enforcesActiveScheduleBoundAndDuplicateRevisionRules() {
        final List<LedgerPriceBook.Price> maximumSchedules = new ArrayList<>();
        for (int index = 0; index < 64; index++) {
            maximumSchedules.add(price("revision-" + index, BigDecimal.ONE, BigDecimal.ZERO,
                    "model-" + index, START, null));
        }
        new LedgerPriceBook(maximumSchedules);
        maximumSchedules.add(price("revision-extra", BigDecimal.ONE, BigDecimal.ZERO, "other-model", START, null));
        assertThrows(IllegalArgumentException.class, () -> new LedgerPriceBook(maximumSchedules));
        assertThrows(IllegalArgumentException.class, () -> new LedgerPriceBook(List.of(
                price("duplicate", BigDecimal.ONE, BigDecimal.ZERO), price("duplicate", BigDecimal.ONE, BigDecimal.ZERO))));
    }

    @Test
    void enforcesRevisionHistoryBoundAcrossReplacements() {
        final LedgerPriceBook book = new LedgerPriceBook(List.of());
        for (int revision = 0; revision < 1024; revision++) {
            book.replace(List.of(price("history-" + revision, BigDecimal.ONE, BigDecimal.ZERO)));
            book.replace(List.of());
        }
        assertThrows(IllegalArgumentException.class, () -> book.replace(List.of(
                price("history-overflow", BigDecimal.ONE, BigDecimal.ZERO))));
    }

    @Test
    void retainsRevisionHistoryAcrossClearAndRejectsRevisionRewrite() {
        final LedgerPriceBook.Price original = price("immutable", BigDecimal.ONE, BigDecimal.ZERO);
        final LedgerPriceBook book = new LedgerPriceBook(List.of(original));
        book.replace(List.of());
        assertThrows(IllegalArgumentException.class, () -> book.replace(List.of(
                price("immutable", BigDecimal.TEN, BigDecimal.ZERO))));
        book.replace(List.of(original));
        assertEquals("immutable", book.estimate(FACTS, reportedUsage(0L, 0L), START).priceVersion());
    }

    @Test
    void rejectsOverlappingEffectiveIntervalsAndAllowsAdjacentIntervals() {
        final Instant boundary = START.plusSeconds(60);
        assertThrows(IllegalArgumentException.class, () -> new LedgerPriceBook(List.of(
                price("first", BigDecimal.ONE, BigDecimal.ZERO, "model", START, boundary),
                price("second", BigDecimal.ONE, BigDecimal.ZERO, "model", boundary.minusSeconds(1), null))));
        final LedgerPriceBook adjacent = new LedgerPriceBook(List.of(
                price("first", BigDecimal.ONE, BigDecimal.ZERO, "model", START, boundary),
                price("second", BigDecimal.ONE, BigDecimal.ZERO, "model", boundary, null)));
        assertEquals("second", adjacent.estimate(FACTS, reportedUsage(0L, 0L), boundary).priceVersion());
    }

    @Test
    void matchesClientProtocolAndPreservesEstimateCoverageRules() {
        final LedgerPriceBook book = new LedgerPriceBook(List.of(price("route", BigDecimal.ONE, BigDecimal.TEN)));
        assertEquals(LedgerRecord.PriceStatus.UNKNOWN_PRICE,
                book.estimate(factsFor("different-client", "client-protocol"), reportedUsage(1L, 1L), START).status());
        assertEquals(LedgerRecord.PriceStatus.UNKNOWN_PRICE,
                book.estimate(factsFor("provider", "different-client"), reportedUsage(1L, 1L), START).status());
        assertEquals(LedgerRecord.PriceStatus.UNKNOWN_USAGE,
                book.estimate(FACTS, LedgerRecord.Usage.unavailable(LedgerRecord.Quality.UNKNOWN), START).status());
        assertEquals(LedgerRecord.PriceStatus.UNKNOWN_USAGE,
                book.estimate(FACTS, reportedUsage(null, 1L), START).status());
        assertEquals(LedgerRecord.PriceStatus.UNSUPPORTED_CATEGORY,
                book.estimate(FACTS, cachedUsage(), START).status());
        final LedgerRecord.Estimate estimated = book.estimate(FACTS, reportedUsage(1_000_000L, 2_000_000L), START);
        assertEquals(LedgerRecord.PriceStatus.ESTIMATED, estimated.status());
        assertEquals(new BigDecimal("21"), estimated.amount());
        assertNull(book.estimate(FACTS, reportedUsage(1L, 1L), START.minusSeconds(1)).amount());
    }

    @Test
    void enforcesEstimatedAndUnavailableCoverageFields() {
        assertThrows(IllegalArgumentException.class, () -> new LedgerRecord.Estimate(LedgerRecord.PriceStatus.ESTIMATED,
                null, "USD", "revision", "source", START, null, START, BigDecimal.ONE, BigDecimal.ONE));
        assertThrows(IllegalArgumentException.class, () -> new LedgerRecord.Estimate(LedgerRecord.PriceStatus.ESTIMATED,
                BigDecimal.ONE, null, "revision", "source", START, null, START, BigDecimal.ONE, BigDecimal.ONE));
        assertThrows(IllegalArgumentException.class, () -> new LedgerRecord.Estimate(LedgerRecord.PriceStatus.UNKNOWN_PRICE,
                BigDecimal.ZERO, null, null, null, null, null, START, null, null));
        assertNull(LedgerRecord.Estimate.unavailable(LedgerRecord.PriceStatus.UNKNOWN_USAGE, START).amount());
    }

    private static LedgerPriceBook.Price price(final String version, final BigDecimal input, final BigDecimal output) {
        return price(version, input, output, "model", START, null);
    }

    private static LedgerPriceBook.Price price(final String version, final BigDecimal input, final BigDecimal output,
                                                final String model, final Instant from, final Instant until) {
        return new LedgerPriceBook.Price(version, "source", "provider", model, "client-protocol", "USD", from, until, input, output);
    }

    private static LedgerRecord.Facts factsFor(final String provider, final String clientProtocol) {
        return new LedgerRecord.Facts(null, null, null, null, null, null, provider, null, "model", clientProtocol,
                "native-protocol", null, null);
    }

    private static LedgerRecord.Usage reportedUsage(final Long input, final Long output) {
        return new LedgerRecord.Usage(input, output, null, null, java.util.Map.of(), LedgerRecord.Quality.REPORTED,
                LedgerRecord.Origin.PROVIDER_REPORTED);
    }

    private static LedgerRecord.Usage cachedUsage() {
        return new LedgerRecord.Usage(1L, 1L, 2L, 1L, java.util.Map.of(), LedgerRecord.Quality.REPORTED,
                LedgerRecord.Origin.PROVIDER_REPORTED);
    }
}
