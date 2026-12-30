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

import java.net.URI;
import java.util.Objects;
import java.util.regex.Pattern;

/**
 * Operator-controlled identity used both for locating and independently verifying a credential.
 * @param capability supported outbound protocol or authentication capability
 * @param namespace namespace of the selector, empty only for the legacy MCP file format
 * @param owner stable selector or managed server identifier
 * @param endpoint exact configured endpoint, including its path and port
 * @param reference source-owned credential reference
 * @param version immutable credential version
 */
public record OutboundCredentialTarget(Capability capability, String namespace, String owner, URI endpoint, String reference, String version) {

    private static final Pattern IDENTIFIER = Pattern.compile("[A-Za-z0-9_-]{1,48}");

    private static final Pattern REFERENCE = Pattern.compile("[A-Za-z0-9_./-]{1,96}");

    /** Supported pilot consumers. The wire adapter owns credential placement. */
    public enum Capability {
        /** Existing managed MCP bearer-token file. */
        MCP_BEARER,
        /** Selector-scoped OpenAI HTTP credential. */
        AI_OPENAI,
        /** Virtual-model target using the DeepSeek provider. */
        AI_DEEPSEEK
    }

    public OutboundCredentialTarget {
        Objects.requireNonNull(capability, "Missing outbound credential capability");
        if (!valid(owner, IDENTIFIER) || !valid(version, IDENTIFIER) || !valid(reference, REFERENCE)) {
            throw new IllegalArgumentException("Invalid outbound credential identity");
        }
        boolean validNamespace = capability == Capability.MCP_BEARER ? "".equals(namespace) : valid(namespace, IDENTIFIER);
        if (!validNamespace || !validEndpoint(endpoint)) {
            throw new IllegalArgumentException("Invalid outbound credential target");
        }
    }

    private static boolean valid(final String text, final Pattern pattern) {
        return Objects.nonNull(text) && pattern.matcher(text).matches();
    }

    private static boolean validEndpoint(final URI uri) {
        if (Objects.isNull(uri) || Objects.isNull(uri.getHost()) || Objects.nonNull(uri.getRawUserInfo())) {
            return false;
        }
        boolean http = "http".equalsIgnoreCase(uri.getScheme()) || "https".equalsIgnoreCase(uri.getScheme());
        return http && Objects.isNull(uri.getRawFragment()) && Objects.isNull(uri.getRawQuery());
    }

    /**
     * Check if a last-known-good version still belongs to the same authority and source.
     * @param other requested binding
     * @return true if only the credential version may differ
     */
    public boolean sameAuthority(final OutboundCredentialTarget other) {
        return Objects.nonNull(other) && sameOwner(other) && endpoint.equals(other.endpoint) && reference.equals(other.reference);
    }

    private boolean sameOwner(final OutboundCredentialTarget other) {
        return capability == other.capability && namespace.equals(other.namespace) && owner.equals(other.owner);
    }

    @Override
    public String toString() {
        return "OutboundCredentialTarget[" + capability + "]";
    }
}
