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
        CREDENTIAL_FAILURE;

        /**
         * Classify a failure that triggered a fallback.
         *
         * <p>This is the single classification of a fallback transition. Every consumer of the
         * classification derives its own vocabulary from this one, so the branches cannot drift
         * apart.</p>
         *
         * @param transportFailure whether the failure was a transport failure
         * @param credentialFailure whether the failure was a rejected credential
         * @return the bounded classification of the transition
         */
        public static Reason classify(final boolean transportFailure, final boolean credentialFailure) {
            if (transportFailure) {
                return UPSTREAM_TRANSPORT;
            }
            if (credentialFailure) {
                return CREDENTIAL_FAILURE;
            }
            return UPSTREAM_STATUS;
        }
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
        AiBoundedText.requireIdentifier(fromProvider, "fallback source provider");
        AiBoundedText.requireIdentifier(toProvider, "fallback target provider");
        AiBoundedText.requireModel(fromModel, "fallback source model");
        AiBoundedText.requireModel(toModel, "fallback target model");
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
}
