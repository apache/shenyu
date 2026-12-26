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

package org.apache.shenyu.common.plugin.capability;

import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * Optional implementation declaration, never proof of request selection or authorization.
 * @param schemaVersion descriptor format
 * @param version declaration version
 * @param plugin stable plugin identity
 * @param implementation exact implementation class name
 * @param contexts declared protocol/context support
 * @param modes conditional body/response behavior
 * @param provides installation-level capabilities
 * @param requires required cooperating execution capabilities
 * @param supportingRequirements supporting-provider requirements, separately observed
 * @param configurationReference optional unresolved configuration-contract reference
 * @param provenance declaration provenance
 */
public record PluginCapabilityDescriptor(int schemaVersion, String version, String plugin, String implementation,
                                         Map<String, Support> contexts, List<Mode> modes, Set<String> provides, Set<String> requires,
                                         Set<String> supportingRequirements, String configurationReference, String provenance) {

    private static final int SCHEMA_VERSION = 1;

    private static final int MAX_VERSION_LENGTH = 32;

    private static final int MAX_PLUGIN_LENGTH = 64;

    private static final int MAX_IMPLEMENTATION_LENGTH = 256;

    private static final int MAX_IDENTIFIER_LENGTH = 64;

    private static final int MAX_PROVENANCE_LENGTH = 256;

    private static final int MAX_CONFIGURATION_REFERENCE_LENGTH = 128;

    private static final int MAX_CONTEXTS = 16;

    private static final int MAX_MODES = 8;

    private static final int MAX_CAPABILITY_SET = 32;

    private static final int MAX_MODE_DESCRIPTION_LENGTH = 512;

    public PluginCapabilityDescriptor {
        if (schemaVersion != SCHEMA_VERSION) {
            throw new IllegalArgumentException("Unsupported plugin capability descriptor schema");
        }
        identifier(version, MAX_VERSION_LENGTH);
        identifier(plugin, MAX_PLUGIN_LENGTH);
        text(implementation, MAX_IMPLEMENTATION_LENGTH);
        contexts = Map.copyOf(contexts);
        contexts.keySet().forEach(value -> identifier(value, MAX_IDENTIFIER_LENGTH));
        modes = List.copyOf(modes);
        provides = capabilities(provides);
        requires = capabilities(requires);
        supportingRequirements = capabilities(supportingRequirements);
        text(provenance, MAX_PROVENANCE_LENGTH);
        if (Objects.nonNull(configurationReference)) {
            text(configurationReference, MAX_CONFIGURATION_REFERENCE_LENGTH);
        }
        if (contexts.size() > MAX_CONTEXTS || modes.size() > MAX_MODES) {
            throw new IllegalArgumentException("Plugin capability descriptor limit exceeded");
        }
    }

    private static Set<String> capabilities(final Set<String> source) {
        Set<String> result = Set.copyOf(source);
        if (result.size() > MAX_CAPABILITY_SET) {
            throw new IllegalArgumentException("Plugin capability set limit exceeded");
        }
        result.forEach(value -> identifier(value, MAX_IDENTIFIER_LENGTH));
        return result;
    }

    private static void identifier(final String value, final int limit) {
        if (Objects.isNull(value) || value.length() > limit || !value.matches("[A-Za-z0-9_.:-]+")) {
            throw new IllegalArgumentException("Invalid plugin capability identifier");
        }
    }

    private static void text(final String value, final int limit) {
        if (Objects.isNull(value) || value.isBlank() || value.length() > limit || value.chars().anyMatch(Character::isISOControl)) {
            throw new IllegalArgumentException("Invalid plugin capability text");
        }
    }

    /** Declared support is conditional on configuration/matching and not a runtime guarantee. */
    public enum Support {
        DECLARED, CONDITIONAL, UNKNOWN, UNSUPPORTED
    }

    /** Explicit body behaviors, with unknown preserved for unconverted implementations. */
    public enum Body {
        NONE, PASS_THROUGH, STREAM_RELAY, BOUNDED_BUFFER, BUFFERED, TRANSFORM, UNKNOWN
    }

    /** Cooperating response roles; a router is not automatically an upstream invoker or writer. */
    public enum ResponseEffect {
        DECORATE, SHORT_CIRCUIT, COMMIT, PRODUCE_RESULT, CONSUME_RESULT, NONE
    }

    /**
     * A conditional declaration, never an unconditional streaming-safe flag.
     * @param when applicable configuration/execution condition
     * @param requestBody request body behavior
     * @param responseBody response body behavior
     * @param responseEffects possible response roles in this mode
     */
    public record Mode(String when, Body requestBody, Body responseBody, Set<ResponseEffect> responseEffects) {

        public Mode {
            text(when, MAX_MODE_DESCRIPTION_LENGTH);
            Objects.requireNonNull(requestBody);
            Objects.requireNonNull(responseBody);
            responseEffects = Set.copyOf(responseEffects);
        }
    }
}
