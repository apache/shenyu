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
import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.time.Instant;
import java.util.HexFormat;
import java.util.Map;
import java.util.Objects;

/**
 * Immutable body-free ledger evidence. Only ATTEMPT rows contribute original usage/cost.
 * @param id bounded idempotency key
 * @param kind record purpose
 * @param originalId original attempt for an explicit revaluation
 * @param valuationId operator supplied revaluation revision
 * @param invocationId internal logical execution identity, never a trace identity
 * @param attemptNumber actual attempt sequence, zero for logical summaries
 * @param phase actual primary, retry or fallback selection
 * @param observedAt gateway observation time, not provider billing time
 * @param recordedAt record creation time
 * @param facts trusted attribution; absent facts stay unknown
 * @param usage normalized upstream quantities, not reservation estimates
 * @param estimate operator-price estimate, never a provider invoice
 * @param outcome semantic terminal outcome
 * @param httpStatus assigned or received HTTP status
 * @param expectedAttempts logical attempt coverage, not another debit
 * @param schemaVersion ledger evidence schema, currently 1
 * @param streaming whether the source attempt streamed; the shared contract does not certify a final usage frame
 */
public record LedgerRecord(String id, Kind kind, String originalId, String valuationId, String invocationId,
                            int attemptNumber, String phase, Instant observedAt, Instant recordedAt, Facts facts,
                            Usage usage, Estimate estimate, String outcome, Integer httpStatus, int expectedAttempts, int schemaVersion, boolean streaming) {

    private static final int MAX_FACT_LENGTH = 256;

    private static final int MAX_USAGE_CATEGORIES = 32;

    private static final int CURRENT_SCHEMA_VERSION = 1;

    private static final String INVALID_ESTIMATE_COVERAGE = "Invalid estimate coverage";

    private static final String INVALID_SEQUENCE_OR_REFERENCE = "Invalid ledger sequence or reference";

    public LedgerRecord {
        required(id);
        required(invocationId);
        Objects.requireNonNull(kind, "kind");
        Objects.requireNonNull(observedAt, "observedAt");
        Objects.requireNonNull(recordedAt, "recordedAt");
        Objects.requireNonNull(facts, "facts");
        Objects.requireNonNull(usage, "usage");
        Objects.requireNonNull(estimate, "estimate");
        required(outcome);
        optional(phase);
        optional(originalId);
        optional(valuationId);
        validateSchemaVersion(schemaVersion);
        validateAttemptNumber(kind, attemptNumber, expectedAttempts);
        validateRevaluationReferences(kind, originalId, valuationId);
    }

    private static void validateSchemaVersion(final int schemaVersion) {
        if (schemaVersion != CURRENT_SCHEMA_VERSION) {
            throw new IllegalArgumentException(INVALID_SEQUENCE_OR_REFERENCE);
        }
    }

    private static void validateAttemptNumber(final Kind kind, final int attemptNumber, final int expectedAttempts) {
        if (attemptNumber < 0 || expectedAttempts < 0 || hasInvalidAttemptNumber(kind, attemptNumber)) {
            throw new IllegalArgumentException(INVALID_SEQUENCE_OR_REFERENCE);
        }
    }

    private static boolean hasInvalidAttemptNumber(final Kind kind, final int attemptNumber) {
        return kind == Kind.LOGICAL && attemptNumber != 0 || kind != Kind.LOGICAL && attemptNumber < 1;
    }

    private static void validateRevaluationReferences(final Kind kind, final String originalId, final String valuationId) {
        if (kind == Kind.REVALUATION && (Objects.isNull(originalId) || Objects.isNull(valuationId))) {
            throw new IllegalArgumentException(INVALID_SEQUENCE_OR_REFERENCE);
        }
    }

    /**
     * Compare delivered facts, ignoring observation/receipt times and later price configuration.
     * @param other duplicate candidate
     * @return whether the same original fact was redelivered
     */
    public boolean sameEvidence(final LedgerRecord other) {
        return sameAttemptEvidence(other) && sameReferences(other) && sameRevaluationEstimate(other);
    }

    private boolean sameAttemptEvidence(final LedgerRecord other) {
        return sameIdentityAndAttempt(other) && sameFactsAndUsage(other) && sameOutcomeAndCoverage(other);
    }

    private boolean sameIdentityAndAttempt(final LedgerRecord other) {
        return kind == other.kind && Objects.equals(invocationId, other.invocationId)
                && attemptNumber == other.attemptNumber && Objects.equals(phase, other.phase);
    }

    private boolean sameFactsAndUsage(final LedgerRecord other) {
        return Objects.equals(facts, other.facts) && Objects.equals(usage, other.usage);
    }

    private boolean sameOutcomeAndCoverage(final LedgerRecord other) {
        return Objects.equals(outcome, other.outcome) && Objects.equals(httpStatus, other.httpStatus) && sameCoverage(other);
    }

    private boolean sameCoverage(final LedgerRecord other) {
        return expectedAttempts == other.expectedAttempts && schemaVersion == other.schemaVersion && streaming == other.streaming;
    }

    private boolean sameReferences(final LedgerRecord other) {
        return Objects.equals(originalId, other.originalId) && Objects.equals(valuationId, other.valuationId);
    }

    private boolean sameRevaluationEstimate(final LedgerRecord other) {
        return kind != Kind.REVALUATION || Objects.equals(estimate, other.estimate);
    }

    /**
     * Hash length-prefixed components, avoiding delimiter collisions and exposing no identities.
     * @param values internal key components
     * @return fixed-size key
     */
    public static String key(final String... values) {
        try {
            MessageDigest digest = MessageDigest.getInstance("SHA-256");
            for (String value : values) {
                byte[] bytes = Objects.requireNonNullElse(value, "").getBytes(StandardCharsets.UTF_8);
                digest.update(ByteBuffer.allocate(Integer.BYTES).putInt(bytes.length).array());
                digest.update(bytes);
            }
            return HexFormat.of().formatHex(digest.digest());
        } catch (NoSuchAlgorithmException error) {
            throw new IllegalStateException("SHA-256 is unavailable", error);
        }
    }

    /**
     * Validate a required bounded metadata fact without including its value in errors.
     * @param value metadata fact
     * @return validated fact
     */
    public static String required(final String value) {
        if (Objects.isNull(value)) {
            throw new IllegalArgumentException("Required ledger fact is unavailable");
        }
        return optional(value);
    }

    /**
     * Validate an optional bounded metadata fact without inventing a default.
     * @param value nullable metadata fact
     * @return original fact or null
     */
    public static String optional(final String value) {
        if (Objects.nonNull(value) && hasInvalidFact(value)) {
            throw new IllegalArgumentException("Invalid bounded ledger fact");
        }
        return value;
    }

    private static boolean hasInvalidFact(final String value) {
        return hasInvalidWhitespace(value) || hasInvalidLength(value) || hasInvalidCharacters(value);
    }

    private static boolean hasInvalidWhitespace(final String value) {
        return value.isBlank() || !value.equals(value.strip());
    }

    private static boolean hasInvalidLength(final String value) {
        return value.length() > MAX_FACT_LENGTH;
    }

    private static boolean hasInvalidCharacters(final String value) {
        return value.chars().anyMatch(Character::isISOControl) || !StandardCharsets.UTF_8.newEncoder().canEncode(value);
    }

    /** Record ownership and counting purpose. */
    public enum Kind {
        ATTEMPT, LOGICAL, REVALUATION
    }

    /** Observation provenance, separate from the monetary estimate. */
    public enum Origin {
        PROVIDER_REPORTED, GATEWAY_ESTIMATE, UNKNOWN
    }

    /** Observation completeness, including known zero as REPORTED with zero quantities. */
    public enum Quality {
        REPORTED, ESTIMATED, UNKNOWN, INVALID, UNSUPPORTED
    }

    /** Monetary coverage, never an invoice status. */
    public enum PriceStatus {
        ESTIMATED, UNKNOWN_USAGE, UNKNOWN_PRICE, UNSUPPORTED_CATEGORY, NOT_APPLICABLE
    }

    /**
     * Trusted bounded attribution. No wire credentials, arguments, prompts or outputs belong here.
     * @param namespace authoritative namespace
     * @param tenant authenticated tenant
     * @param subject authenticated subject
     * @param application authorized application
     * @param feature server-owned feature mapping
     * @param apiKeyId internal key identifier only
     * @param provider actual selected provider identifier
     * @param requestedModel original model when known
     * @param resolvedModel actual selected model when known
     * @param clientProtocol actual ingress protocol
     * @param nativeProtocol actual provider protocol when known
     * @param operation actual operation
     * @param configurationVersion node-local configuration generation, not a price revision
     */
    public record Facts(String namespace, String tenant, String subject, String application, String feature,
                         String apiKeyId, String provider, String requestedModel, String resolvedModel,
                         String clientProtocol, String nativeProtocol, String operation, Long configurationVersion) {
        public Facts {
            for (String value : new String[]{namespace, tenant, subject, application, feature, apiKeyId,
                provider, requestedModel, resolvedModel, clientProtocol, nativeProtocol, operation}) {
                optional(value);
            }
            if (Objects.nonNull(configurationVersion) && configurationVersion < 0) {
                throw new IllegalArgumentException("Invalid configuration generation");
            }
        }
    }

    /**
     * One final normalized attempt snapshot. Categories never become additional summed totals.
     * @param inputTokens reported input
     * @param outputTokens reported output
     * @param totalTokens reported total; do not derive unknown categories from this total
     * @param cachedInputTokens reported cache category
     * @param categories bounded original normalized categories
     * @param quality observation quality
     * @param origin quantity provenance
     */
    public record Usage(Long inputTokens, Long outputTokens, Long totalTokens, Long cachedInputTokens,
                         Map<String, Long> categories, Quality quality, Origin origin) {
        public Usage {
            Objects.requireNonNull(quality, "quality");
            Objects.requireNonNull(origin, "origin");
            validateOrigin(quality, origin);
            categories = Map.copyOf(categories);
            validateCategoryLimit(categories);
            validateTokenQuantities(inputTokens, outputTokens, totalTokens, cachedInputTokens);
            validateCategories(categories);
            validateUnavailableQuantities(quality, hasTokenQuantities(inputTokens, outputTokens, totalTokens, cachedInputTokens),
                    !categories.isEmpty());
        }

        private static void validateOrigin(final Quality quality, final Origin origin) {
            if (!hasMatchingOrigin(quality, origin)) {
                throw new IllegalArgumentException("Usage origin disagrees with quality");
            }
        }

        private static boolean hasMatchingOrigin(final Quality quality, final Origin origin) {
            return hasReportedOrigin(quality, origin) || hasEstimatedOrigin(quality, origin) || hasUnavailableOrigin(quality, origin);
        }

        private static boolean hasReportedOrigin(final Quality quality, final Origin origin) {
            return quality == Quality.REPORTED && origin == Origin.PROVIDER_REPORTED;
        }

        private static boolean hasEstimatedOrigin(final Quality quality, final Origin origin) {
            return quality == Quality.ESTIMATED && origin == Origin.GATEWAY_ESTIMATE;
        }

        private static boolean hasUnavailableOrigin(final Quality quality, final Origin origin) {
            return quality != Quality.REPORTED && quality != Quality.ESTIMATED && origin == Origin.UNKNOWN;
        }

        private static void validateCategoryLimit(final Map<String, Long> categories) {
            if (categories.size() > MAX_USAGE_CATEGORIES) {
                throw new IllegalArgumentException("Too many usage categories");
            }
        }

        private static void validateTokenQuantities(final Long inputTokens, final Long outputTokens,
                                                    final Long totalTokens, final Long cachedInputTokens) {
            for (Long value : new Long[]{inputTokens, outputTokens, totalTokens, cachedInputTokens}) {
                if (Objects.nonNull(value) && value < 0) {
                    throw new IllegalArgumentException("Negative usage");
                }
            }
        }

        private static void validateCategories(final Map<String, Long> categories) {
            categories.forEach((name, value) -> {
                required(name);
                if (Objects.isNull(value) || value < 0) {
                    throw new IllegalArgumentException("Invalid usage category");
                }
            });
        }

        private static void validateUnavailableQuantities(final Quality quality, final boolean hasTokenQuantities, final boolean hasCategories) {
            if (isUnavailable(quality) && (hasTokenQuantities || hasCategories)) {
                throw new IllegalArgumentException("Unavailable usage cannot carry invented quantities");
            }
        }

        private static boolean isUnavailable(final Quality quality) {
            return quality != Quality.REPORTED && quality != Quality.ESTIMATED;
        }

        private static boolean hasTokenQuantities(final Long inputTokens, final Long outputTokens,
                                                  final Long totalTokens, final Long cachedInputTokens) {
            return Objects.nonNull(inputTokens) || Objects.nonNull(outputTokens) || Objects.nonNull(totalTokens)
                    || Objects.nonNull(cachedInputTokens);
        }

        /**
         * Explicitly unavailable observation.
         * @param quality bounded unavailable reason
         * @return empty quantities, never synthetic zero
         */
        public static Usage unavailable(final Quality quality) {
            return new Usage(null, null, null, null, Map.of(), quality, Origin.UNKNOWN);
        }
    }

    /**
     * Frozen operator-price provenance for an estimate.
     * @param status valuation coverage
     * @param amount nullable estimate, never a reserved debit
     * @param currency configured currency, no implicit FX
     * @param priceVersion immutable schedule revision
     * @param priceSource operator-owned provenance
     * @param effectiveFrom inclusive price effective time
     * @param effectiveUntil exclusive price end
     * @param asOf explicit lookup time
     * @param inputPerMillion frozen input unit price
     * @param outputPerMillion frozen output unit price
     */
    public record Estimate(PriceStatus status, BigDecimal amount, String currency, String priceVersion,
                            String priceSource, Instant effectiveFrom, Instant effectiveUntil, Instant asOf,
                            BigDecimal inputPerMillion, BigDecimal outputPerMillion) {
        public Estimate {
            Objects.requireNonNull(status, "status");
            Objects.requireNonNull(asOf, "asOf");
            validateAmountCoverage(status, amount);
            validateEstimatedProvenance(status, currency, priceVersion, priceSource, effectiveFrom);
            validateEstimatedRates(status, inputPerMillion, outputPerMillion);
        }

        private static void validateAmountCoverage(final PriceStatus status, final BigDecimal amount) {
            if (status == PriceStatus.ESTIMATED && hasInvalidAmount(amount)
                    || status != PriceStatus.ESTIMATED && Objects.nonNull(amount)) {
                throw new IllegalArgumentException(INVALID_ESTIMATE_COVERAGE);
            }
        }

        private static void validateEstimatedProvenance(final PriceStatus status, final String currency, final String priceVersion,
                                                        final String priceSource, final Instant effectiveFrom) {
            if (status == PriceStatus.ESTIMATED && hasMissingProvenance(currency, priceVersion, priceSource, effectiveFrom)) {
                throw new IllegalArgumentException(INVALID_ESTIMATE_COVERAGE);
            }
        }

        private static void validateEstimatedRates(final PriceStatus status, final BigDecimal inputPerMillion, final BigDecimal outputPerMillion) {
            if (status == PriceStatus.ESTIMATED && hasMissingRates(inputPerMillion, outputPerMillion)) {
                throw new IllegalArgumentException(INVALID_ESTIMATE_COVERAGE);
            }
        }

        private static boolean hasInvalidAmount(final BigDecimal amount) {
            return Objects.isNull(amount) || amount.signum() < 0;
        }

        private static boolean hasMissingProvenance(final String currency, final String priceVersion, final String priceSource,
                                                    final Instant effectiveFrom) {
            return Objects.isNull(currency) || Objects.isNull(priceVersion) || Objects.isNull(priceSource) || Objects.isNull(effectiveFrom);
        }

        private static boolean hasMissingRates(final BigDecimal inputPerMillion, final BigDecimal outputPerMillion) {
            return Objects.isNull(inputPerMillion) || Objects.isNull(outputPerMillion);
        }

        /**
         * Unknown or inapplicable monetary value.
         * @param status missing valuation reason
         * @param asOf lookup time
         * @return a null amount
         */
        public static Estimate unavailable(final PriceStatus status, final Instant asOf) {
            return new Estimate(status, null, null, null, null, null, null, asOf, null, null);
        }
    }
}
