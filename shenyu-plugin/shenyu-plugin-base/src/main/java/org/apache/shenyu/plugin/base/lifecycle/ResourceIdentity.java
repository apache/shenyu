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

package org.apache.shenyu.plugin.base.lifecycle;

import java.util.Objects;

/**
 * Compatibility key supplied by an installed provider for one effective SDK configuration.
 * Use normalized endpoint identifiers and non-secret configuration versions or fingerprints.
 * @param namespace configuration namespace
 * @param provider installed implementation identity, including its version where applicable
 * @param endpoint normalized endpoint or endpoint-set identity
 * @param security security isolation and credential/transport generations
 * @param optionsVersion effective driver and connection-pool options identity
 */
public record ResourceIdentity(String namespace, String provider, String endpoint, Security security, String optionsVersion) {

    public ResourceIdentity {
        requireValue(namespace);
        requireValue(provider);
        requireValue(endpoint);
        Objects.requireNonNull(security);
        requireValue(optionsVersion);
    }

    @Override
    public String toString() {
        return "ResourceIdentity";
    }

    private static void requireValue(final String value) {
        if (Objects.isNull(value) || value.isBlank()) {
            throw new IllegalArgumentException("Resource identity requires every isolation dimension");
        }
    }

    /**
     * Isolation dimensions that prevent sharing clients across tenants, TLS or credential changes.
     * @param scope authorization or tenant boundary
     * @param tlsVersion effective TLS identity, including trust and client keys
     * @param credentialVersion credential generation
     */
    public record Security(String scope, String tlsVersion, String credentialVersion) {

        public Security {
            requireValue(scope);
            requireValue(tlsVersion);
            requireValue(credentialVersion);
        }

        @Override
        public String toString() {
            return "Security";
        }
    }
}
