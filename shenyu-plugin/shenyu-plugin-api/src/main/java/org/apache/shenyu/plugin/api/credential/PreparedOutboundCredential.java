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

package org.apache.shenyu.plugin.api.credential;

import java.util.Objects;
import java.util.function.Function;

/** Prepared secret with explicit admission and retirement. No source or transport I/O occurs on acquisition or release. */
public final class PreparedOutboundCredential implements AutoCloseable {

    private final OutboundCredentialTarget target;

    private String value;

    /**
     * Construct independently verified, immutable material for a single target and version.
     * @param target independently verified binding
     * @param value raw credential; formatting belongs to the protocol adapter
     */
    public PreparedOutboundCredential(final OutboundCredentialTarget target, final String value) {
        this.target = Objects.requireNonNull(target, "Missing prepared credential binding");
        if (Objects.isNull(value) || value.isBlank() || value.chars().anyMatch(Character::isISOControl)) {
            throw new IllegalArgumentException("Invalid outbound credential material");
        }
        this.value = value;
    }

    /**
     * Admit an operation only for the exact prepared binding. Retirement prevents further admissions.
     * @param expected trusted identity including version
     * @return a request-owned lease, valid through its terminal signal
     */
    public synchronized Lease acquire(final OutboundCredentialTarget expected) {
        if (!target.equals(expected) || Objects.isNull(value)) {
            throw new IllegalStateException("Outbound credential is unavailable");
        }
        return new Lease(value);
    }

    @Override
    public synchronized void close() {
        // Already admitted operations retain only their own reference until release.
        value = null;
    }

    @Override
    public String toString() {
        return "PreparedOutboundCredential[REDACTED]";
    }

    /** Request-owned reference to the admitted version. */
    public static final class Lease implements AutoCloseable {

        private String material;

        private Lease(final String material) {
            this.material = material;
        }

        /**
         * Pass the material to the selected wire adapter.
         * @param adapter request-local protocol adapter
         * @param <T> adapted value type
         * @return adapted value
         */
        public synchronized <T> T apply(final Function<String, T> adapter) {
            if (Objects.isNull(material)) {
                throw new IllegalStateException("Outbound credential lease is closed");
            }
            return adapter.apply(material);
        }

        @Override
        public synchronized void close() {
            material = null;
        }

        @Override
        public String toString() {
            return "OutboundCredentialLease[REDACTED]";
        }
    }
}
