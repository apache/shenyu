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

package org.apache.shenyu.common.dto.convert.rule.concurrency;

import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonPrimitive;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.metrics.AdaptiveConcurrencyMetrics;

import java.math.BigDecimal;
import java.util.Objects;
import java.util.Set;
import java.util.regex.Pattern;

/**
 * Shared JSON structural and semantic validation for {@link AdaptiveConcurrencyConfig}.
 *
 * <p>JSON structure is validated before Gson coercion inside {@code CanaryConfigValidator.parseHandle},
 * while semantic value checks run on the Admin write path when {@code mode != DISABLED}.</p>
 */
public final class AdaptiveConcurrencyConfigValidator {

    private static final String PREFIX = "adaptiveConcurrency.";

    private static final String MUST_BE_INTEGER = " must be an integer";

    private static final Set<String> VALID_MODES = Set.of(
            AdaptiveConcurrencyConfig.Mode.DISABLED.name(),
            AdaptiveConcurrencyConfig.Mode.OBSERVE.name(),
            AdaptiveConcurrencyConfig.Mode.ENFORCE.name());

    private static final Pattern GROUP_NAME_PATTERN = Pattern.compile("^[a-zA-Z0-9._-]+$");

    private AdaptiveConcurrencyConfigValidator() {
    }

    /**
     * Validate JSON structure before Gson can silently coerce wrong primitive types.
     *
     * @param element the raw {@code adaptiveConcurrency} JSON element, may be null
     * @throws IllegalArgumentException when the JSON shape or primitive type is invalid
     */
    public static void validateJson(final JsonElement element) {
        if (Objects.isNull(element) || element.isJsonNull()) {
            return;
        }
        if (!element.isJsonObject()) {
            throw new IllegalArgumentException("adaptiveConcurrency must be an object");
        }
        JsonObject config = element.getAsJsonObject();
        validateStringField(config, "mode");
        validateStringField(config, "group");
        validateIntegerField(config, "minLimit");
        validateIntegerField(config, "maxLimit");
        validateIntegerField(config, "initialLimit");
        validateLongField(config, "samplingIntervalMillis");
        validateIntegerField(config, "minSamples");
        validateIntegerField(config, "probeIntervalWindows");
        validateIntegerField(config, "alpha");
        validateIntegerField(config, "beta");
        validateDoubleField(config, "backoffRatio");
        validateDoubleField(config, "dropRatioThreshold");
        validateIntegerField(config, "rejectStatusCode");
    }

    /**
     * Validate semantic values for an active adaptive concurrency configuration.
     *
     * <p>A null or {@code DISABLED} configuration is accepted so operators can edit unrelated
     * fields of rules that keep adaptive concurrency disabled.</p>
     *
     * @param config the parsed configuration, may be null
     * @throws IllegalArgumentException when any field violates its contract
     */
    public static void validate(final AdaptiveConcurrencyConfig config) {
        if (Objects.isNull(config)) {
            return;
        }
        if (Objects.nonNull(config.getMode()) && !VALID_MODES.contains(config.getMode())) {
            throw new IllegalArgumentException(PREFIX + "mode must be DISABLED, OBSERVE, or ENFORCE, got: " + config.getMode());
        }
        if (config.resolveMode() == AdaptiveConcurrencyConfig.Mode.DISABLED) {
            return;
        }
        validateGroup(config.getGroup());
        validateLimits(config);
        validateWindow(config);
        validateVegasParameters(config);
        validateRejectStatus(config.getRejectStatusCode());
    }

    private static void validateGroup(final String group) {
        if (Objects.isNull(group)) {
            return;
        }
        if (StringUtils.isBlank(group)) {
            throw new IllegalArgumentException(PREFIX + "group must not be blank when provided");
        }
        if (AdaptiveConcurrencyMetrics.OVERFLOW_GROUP.equals(group)) {
            throw new IllegalArgumentException(PREFIX + "group must not use reserved name "
                    + AdaptiveConcurrencyMetrics.OVERFLOW_GROUP);
        }
        if (group.length() > AdaptiveConcurrencyConfig.MAX_GROUP_NAME_LENGTH
                || !GROUP_NAME_PATTERN.matcher(group).matches()) {
            throw new IllegalArgumentException(PREFIX + "group must match [a-zA-Z0-9._-] and be at most "
                    + AdaptiveConcurrencyConfig.MAX_GROUP_NAME_LENGTH + " characters");
        }
    }

    private static void validateLimits(final AdaptiveConcurrencyConfig config) {
        int min = config.getMinLimit();
        int max = config.getMaxLimit();
        if (min < 1) {
            throw new IllegalArgumentException(PREFIX + "minLimit must be at least 1");
        }
        if (max < min || max > AdaptiveConcurrencyConfig.MAX_ALLOWED_LIMIT) {
            throw new IllegalArgumentException(PREFIX + "maxLimit must be between minLimit and "
                    + AdaptiveConcurrencyConfig.MAX_ALLOWED_LIMIT);
        }
        if (Objects.nonNull(config.getInitialLimit())) {
            int initial = config.getInitialLimit();
            if (initial < min || initial > max) {
                throw new IllegalArgumentException(PREFIX + "initialLimit must be between minLimit and maxLimit");
            }
        }
    }

    private static void validateWindow(final AdaptiveConcurrencyConfig config) {
        long interval = config.getSamplingIntervalMillis();
        if (interval < AdaptiveConcurrencyConfig.MIN_SAMPLING_INTERVAL_MILLIS
                || interval > AdaptiveConcurrencyConfig.MAX_SAMPLING_INTERVAL_MILLIS) {
            throw new IllegalArgumentException(PREFIX + "samplingIntervalMillis must be between "
                    + AdaptiveConcurrencyConfig.MIN_SAMPLING_INTERVAL_MILLIS + " and "
                    + AdaptiveConcurrencyConfig.MAX_SAMPLING_INTERVAL_MILLIS);
        }
        int minSamples = config.getMinSamples();
        if (minSamples < 1 || minSamples > AdaptiveConcurrencyConfig.MAX_ALLOWED_MIN_SAMPLES) {
            throw new IllegalArgumentException(PREFIX + "minSamples must be between 1 and "
                    + AdaptiveConcurrencyConfig.MAX_ALLOWED_MIN_SAMPLES);
        }
        int probeInterval = config.getProbeIntervalWindows();
        if (probeInterval < 0 || probeInterval > AdaptiveConcurrencyConfig.MAX_ALLOWED_PROBE_INTERVAL_WINDOWS) {
            throw new IllegalArgumentException(PREFIX + "probeIntervalWindows must be between 0 and "
                    + AdaptiveConcurrencyConfig.MAX_ALLOWED_PROBE_INTERVAL_WINDOWS);
        }
    }

    private static void validateVegasParameters(final AdaptiveConcurrencyConfig config) {
        if (config.getAlpha() < 1) {
            throw new IllegalArgumentException(PREFIX + "alpha must be at least 1");
        }
        if (config.getBeta() < config.getAlpha()) {
            throw new IllegalArgumentException(PREFIX + "beta must be greater than or equal to alpha");
        }
        double backoff = config.getBackoffRatio();
        if (!Double.isFinite(backoff) || backoff <= 0.0d || backoff >= 1.0d) {
            throw new IllegalArgumentException(PREFIX + "backoffRatio must be strictly between 0 and 1");
        }
        double dropRatio = config.getDropRatioThreshold();
        if (!Double.isFinite(dropRatio) || dropRatio <= 0.0d || dropRatio > 1.0d) {
            throw new IllegalArgumentException(PREFIX + "dropRatioThreshold must be in (0, 1]");
        }
    }

    private static void validateRejectStatus(final int rejectStatusCode) {
        if (rejectStatusCode != AdaptiveConcurrencyConfig.DEFAULT_REJECT_STATUS_CODE
                && rejectStatusCode != AdaptiveConcurrencyConfig.TOO_MANY_REQUESTS_STATUS_CODE) {
            throw new IllegalArgumentException(PREFIX + "rejectStatusCode must be 503 or 429, got: " + rejectStatusCode);
        }
    }

    private static void validateStringField(final JsonObject obj, final String field) {
        JsonElement value = obj.get(field);
        if (Objects.isNull(value) || value.isJsonNull()) {
            return;
        }
        if (!(value.isJsonPrimitive() && value.getAsJsonPrimitive().isString())) {
            throw new IllegalArgumentException(PREFIX + field + " must be a string");
        }
    }

    private static void validateIntegerField(final JsonObject obj, final String field) {
        BigDecimal number = requireIntegralNumber(obj, field);
        if (Objects.isNull(number)) {
            return;
        }
        try {
            number.intValueExact();
        } catch (ArithmeticException ex) {
            throw new IllegalArgumentException(PREFIX + field + MUST_BE_INTEGER, ex);
        }
    }

    private static void validateLongField(final JsonObject obj, final String field) {
        BigDecimal number = requireIntegralNumber(obj, field);
        if (Objects.isNull(number)) {
            return;
        }
        try {
            number.longValueExact();
        } catch (ArithmeticException ex) {
            throw new IllegalArgumentException(PREFIX + field + " must be a long integer", ex);
        }
    }

    private static BigDecimal requireIntegralNumber(final JsonObject obj, final String field) {
        JsonElement value = obj.get(field);
        if (Objects.isNull(value) || value.isJsonNull()) {
            return null;
        }
        if (!(value.isJsonPrimitive() && value.getAsJsonPrimitive().isNumber())) {
            throw new IllegalArgumentException(PREFIX + field + MUST_BE_INTEGER);
        }
        JsonPrimitive primitive = value.getAsJsonPrimitive();
        try {
            BigDecimal decimal = primitive.getAsBigDecimal();
            if (decimal.stripTrailingZeros().scale() > 0) {
                throw new IllegalArgumentException(PREFIX + field + MUST_BE_INTEGER);
            }
            return decimal;
        } catch (NumberFormatException ex) {
            throw new IllegalArgumentException(PREFIX + field + MUST_BE_INTEGER, ex);
        }
    }

    private static void validateDoubleField(final JsonObject obj, final String field) {
        JsonElement value = obj.get(field);
        if (Objects.isNull(value) || value.isJsonNull()) {
            return;
        }
        if (!(value.isJsonPrimitive() && value.getAsJsonPrimitive().isNumber())) {
            throw new IllegalArgumentException(PREFIX + field + " must be a number");
        }
        double number = value.getAsDouble();
        if (!Double.isFinite(number)) {
            throw new IllegalArgumentException(PREFIX + field + " must be a finite number");
        }
    }
}
