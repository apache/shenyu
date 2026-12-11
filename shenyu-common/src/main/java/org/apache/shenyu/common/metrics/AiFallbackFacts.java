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
 * The facts of one fallback transition: the target that failed, the target that
 * was actually started, and why the transition happened.
 *
 * <p>These facts are recorded on the attempt that started the fallback, not on
 * the attempt that failed. The failing attempt is published before the fallback
 * decision is made, so its record cannot carry a reason that is only known
 * afterwards.
 *
 * <p>Only the provider and the resolved model are exposed. A target reference
 * never carries an endpoint, a credential, or a requested model that the
 * provider did not actually resolve.
 *
 * @param fromProvider provider of the attempt that triggered the fallback
 * @param fromModel model the failing attempt actually resolved
 * @param toProvider provider of the fallback attempt that started
 * @param toModel model the fallback attempt actually resolved
 * @param reason bounded classification of why the fallback was chosen
 */
public record AiFallbackFacts(String fromProvider, String fromModel, String toProvider, String toModel, Reason reason) {

    /**
     * Bounded classification of a fallback transition.
     */
    public enum Reason {

        /**
         * The upstream answered with a status that the policy treats as a failure.
         */
        UPSTREAM_STATUS,

        /**
         * The upstream connection failed or the response could not be obtained.
         */
        UPSTREAM_TRANSPORT,

        /**
         * The upstream rejected the credential the attempt used.
         */
        CREDENTIAL_FAILURE
    }

    /**
     * Create the facts of one fallback transition.
     *
     * @param fromProvider provider of the attempt that triggered the fallback
     * @param fromModel model the failing attempt actually resolved
     * @param toProvider provider of the fallback attempt that started
     * @param toModel model the fallback attempt actually resolved
     * @param reason bounded classification of why the fallback was chosen
     */
    public AiFallbackFacts {
        requireIdentifier(fromProvider, "fallback source provider");
        requireIdentifier(toProvider, "fallback target provider");
        requireModel(fromModel);
        requireModel(toModel);
        Objects.requireNonNull(reason, "fallback reason is required");
    }

    /**
     * Whether this transition names the same provider on both sides.
     *
     * @return true when the fallback did not change the provider
     */
    public boolean sameProvider() {
        return fromProvider.equals(toProvider);
    }

    private static void requireIdentifier(final String value, final String name) {
        Objects.requireNonNull(value, name + " is required");
        if (value.isBlank() || value.length() > 128 || !value.equals(value.strip())
                || value.chars().anyMatch(Character::isISOControl)) {
            throw new IllegalArgumentException(name + " must be bounded nonblank text");
        }
    }

    private static void requireModel(final String value) {
        if (Objects.nonNull(value) && (value.isBlank() || value.length() > 256 || !value.equals(value.strip())
                || value.chars().anyMatch(Character::isISOControl))) {
            throw new IllegalArgumentException("fallback model must be bounded text");
        }
    }
}
