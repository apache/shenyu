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

package org.apache.shenyu.common.metrics;

import java.util.Objects;

/**
 * The bounded text rules the shared observation contracts apply to the identifiers and
 * model names they publish. The same rules keep one value from being spelled two ways
 * across the attempt, route and fallback contracts.
 */
public final class AiBoundedText {

    /**
     * The longest identifier that may be published.
     */
    private static final int MAX_IDENTIFIER_LENGTH = 128;

    /**
     * The longest model name that may be published.
     */
    private static final int MAX_MODEL_LENGTH = 256;

    private AiBoundedText() {
    }

    /**
     * Require a nonblank identifier that carries no padding and no control character.
     *
     * @param value the identifier to check
     * @param name the name reported when the value is rejected
     */
    public static void requireIdentifier(final String value, final String name) {
        Objects.requireNonNull(value, name + " is required");
        if (isUnbounded(value, MAX_IDENTIFIER_LENGTH)) {
            throw new IllegalArgumentException(name + " must be bounded nonblank text");
        }
    }

    /**
     * Require a bounded model name, or accept an absent one.
     *
     * @param value the model name to check
     * @param name the name reported when the value is rejected
     */
    public static void requireModel(final String value, final String name) {
        if (Objects.nonNull(value) && isUnbounded(value, MAX_MODEL_LENGTH)) {
            throw new IllegalArgumentException(name + " must be bounded nonblank text");
        }
    }

    /**
     * The bounded model name to publish, or an absent one when the gateway did not resolve it.
     *
     * @param value the resolved model name
     * @return the model name to publish, or null when it cannot be published
     */
    public static String observedModel(final String value) {
        if (Objects.isNull(value)) {
            return null;
        }
        return isUnbounded(value, MAX_MODEL_LENGTH) ? null : value;
    }

    private static boolean isUnbounded(final String value, final int maxLength) {
        return value.isBlank() || value.length() > maxLength || !value.equals(value.strip())
                || value.chars().anyMatch(Character::isISOControl);
    }
}
