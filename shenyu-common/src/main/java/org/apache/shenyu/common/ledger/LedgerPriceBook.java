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

import java.math.BigDecimal;
import java.time.Instant;
import java.util.Currency;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicReference;
import java.util.stream.Stream;

/** Atomic operator-owned fixed input/output prices, separate from all reservation counters. */
public final class LedgerPriceBook {

    private static final int MAX_ACTIVE_SCHEDULES = 64;

    private static final int MAX_REVISIONS = 1024;

    private static final int MAX_RATE_PRECISION = 18;

    private static final int MIN_RATE_SCALE = -12;

    private static final int MAX_RATE_SCALE = 12;

    private static final BigDecimal MILLION = new BigDecimal("1000000");

    private final AtomicReference<List<Price>> prices = new AtomicReference<>(List.of());

    private final Map<String, Price> revisions = new HashMap<>();

    public LedgerPriceBook(final List<Price> initial) {
        replace(initial);
    }

    /**
     * Install a complete validated price snapshot, preserving already recorded estimates.
     * Clearing the active snapshot retains revision history, so a version cannot be rewritten.
     * @param replacement trusted operator schedules
     */
    public synchronized void replace(final List<Price> replacement) {
        List<Price> copy = List.copyOf(replacement);
        validateActiveSchedules(copy);
        validateRevisionCapacity(copy);
        validateImmutableRevisions(copy);
        validateNoOverlappingRoutes(copy);
        copy.forEach(price -> revisions.put(price.version(), price));
        prices.set(copy);
    }

    private static void validateActiveSchedules(final List<Price> replacement) {
        if (replacement.size() > MAX_ACTIVE_SCHEDULES || hasDuplicateVersions(replacement)) {
            throw new IllegalArgumentException("Invalid price schedule count or duplicate revision");
        }
    }

    private static boolean hasDuplicateVersions(final List<Price> replacement) {
        return replacement.stream().map(Price::version).distinct().count() != replacement.size();
    }

    private void validateRevisionCapacity(final List<Price> replacement) {
        if (Stream.concat(revisions.keySet().stream(), replacement.stream().map(Price::version)).distinct().count() > MAX_REVISIONS) {
            throw new IllegalArgumentException("Price revision history is full");
        }
    }

    private void validateImmutableRevisions(final List<Price> replacement) {
        for (Price previous : revisions.values()) {
            if (hasRewrittenRevision(previous, replacement)) {
                throw new IllegalArgumentException("A price revision must not be rewritten");
            }
        }
    }

    private static boolean hasRewrittenRevision(final Price previous, final List<Price> replacement) {
        return replacement.stream().anyMatch(price -> price.hasSameVersion(previous) && !price.equals(previous));
    }

    private static void validateNoOverlappingRoutes(final List<Price> replacement) {
        for (int first = 0; first < replacement.size(); first++) {
            for (int second = first + 1; second < replacement.size(); second++) {
                if (replacement.get(first).overlapsRoute(replacement.get(second))) {
                    throw new IllegalArgumentException("Ambiguous effective price schedules");
                }
            }
        }
    }

    /**
     * Calculate only declared categories from normalized quantities.
     * @param facts trusted route
     * @param usage original attempt snapshot
     * @param asOf explicit effective-time selection
     * @return immutable estimate and provenance, or unknown rather than zero
     */
    public LedgerRecord.Estimate estimate(final LedgerRecord.Facts facts, final LedgerRecord.Usage usage, final Instant asOf) {
        Price selected = prices.get().stream().filter(price -> price.matchesRouteAndTime(facts, asOf)).findFirst().orElse(null);
        if (Objects.isNull(selected)) {
            return LedgerRecord.Estimate.unavailable(LedgerRecord.PriceStatus.UNKNOWN_PRICE, asOf);
        }
        LedgerRecord.PriceStatus status = determineUsagePriceStatus(usage);
        BigDecimal amount = status == LedgerRecord.PriceStatus.ESTIMATED ? calculateAmount(selected, usage) : null;
        return new LedgerRecord.Estimate(status, amount, selected.currency(), selected.version(), selected.source(), selected.from(), selected.until(), asOf,
                selected.inputPerMillion(), selected.outputPerMillion());
    }

    private static LedgerRecord.PriceStatus determineUsagePriceStatus(final LedgerRecord.Usage usage) {
        if (!hasKnownTokenQuantities(usage)) {
            return LedgerRecord.PriceStatus.UNKNOWN_USAGE;
        }
        if (hasUnsupportedCategories(usage)) {
            return LedgerRecord.PriceStatus.UNSUPPORTED_CATEGORY;
        }
        return LedgerRecord.PriceStatus.ESTIMATED;
    }

    private static boolean hasKnownTokenQuantities(final LedgerRecord.Usage usage) {
        return (usage.quality() == LedgerRecord.Quality.REPORTED || usage.quality() == LedgerRecord.Quality.ESTIMATED)
                && Objects.nonNull(usage.inputTokens()) && Objects.nonNull(usage.outputTokens());
    }

    private static boolean hasUnsupportedCategories(final LedgerRecord.Usage usage) {
        return Objects.nonNull(usage.cachedInputTokens()) && usage.cachedInputTokens() > 0
                || usage.categories().values().stream().anyMatch(value -> value > 0);
    }

    private static BigDecimal calculateAmount(final Price selected, final LedgerRecord.Usage usage) {
        return selected.inputPerMillion().multiply(BigDecimal.valueOf(usage.inputTokens()))
                .add(selected.outputPerMillion().multiply(BigDecimal.valueOf(usage.outputTokens()))).divide(MILLION);
    }

    /**
     * A fixed input/output price in one documented provider/client-protocol route.
     * @param version immutable operator revision
     * @param source operator supplied source reference
     * @param provider actual provider key
     * @param model actual resolved model
     * @param clientProtocol measured client protocol; does not invent a native protocol
     * @param currency ISO currency without FX
     * @param from inclusive effective start
     * @param until exclusive effective end, nullable
     * @param inputPerMillion input price
     * @param outputPerMillion output price
     */
    public record Price(String version, String source, String provider, String model, String clientProtocol,
                         String currency, Instant from, Instant until, BigDecimal inputPerMillion, BigDecimal outputPerMillion) {
        public Price {
            for (String value : new String[]{version, source, provider, model, clientProtocol, currency}) {
                LedgerRecord.required(value);
            }
            Currency.getInstance(currency);
            validateInterval(from, until);
            for (BigDecimal rate : new BigDecimal[]{inputPerMillion, outputPerMillion}) {
                validateRate(rate);
            }
        }

        private static void validateInterval(final Instant from, final Instant until) {
            Objects.requireNonNull(from, "from");
            if (Objects.nonNull(until) && !from.isBefore(until)) {
                throw new IllegalArgumentException("Invalid price interval");
            }
        }

        private static void validateRate(final BigDecimal rate) {
            if (Objects.isNull(rate) || rate.signum() < 0 || !hasValidPrecision(rate) || !hasValidScale(rate)) {
                throw new IllegalArgumentException("Invalid bounded price");
            }
        }

        private static boolean hasValidPrecision(final BigDecimal rate) {
            return rate.precision() <= MAX_RATE_PRECISION;
        }

        private static boolean hasValidScale(final BigDecimal rate) {
            return rate.scale() >= MIN_RATE_SCALE && rate.scale() <= MAX_RATE_SCALE;
        }

        private boolean hasSameVersion(final Price other) {
            return version.equals(other.version);
        }

        private boolean sameRoute(final Price other) {
            return provider.equals(other.provider) && model.equals(other.model) && clientProtocol.equals(other.clientProtocol);
        }

        private boolean overlapsRoute(final Price other) {
            return sameRoute(other) && overlapsTime(other);
        }

        private boolean overlapsTime(final Price other) {
            return (Objects.isNull(until) || other.from.isBefore(until))
                    && (Objects.isNull(other.until) || from.isBefore(other.until));
        }

        private boolean matchesRouteAndTime(final LedgerRecord.Facts facts, final Instant when) {
            return matchesRoute(facts) && isEffectiveAt(when);
        }

        private boolean matchesRoute(final LedgerRecord.Facts facts) {
            return provider.equals(facts.provider()) && model.equals(facts.resolvedModel()) && clientProtocol.equals(facts.clientProtocol());
        }

        private boolean isEffectiveAt(final Instant when) {
            return !when.isBefore(from) && (Objects.isNull(until) || when.isBefore(until));
        }
    }
}
