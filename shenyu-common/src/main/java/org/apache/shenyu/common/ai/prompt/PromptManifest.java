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

package org.apache.shenyu.common.ai.prompt;

import org.apache.shenyu.common.utils.GsonUtils;

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.Collections;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.regex.Pattern;

/** Frozen content shared by the Admin release transaction and gateway renderer. */
public record PromptManifest(Identity identity, Definition definition, Creation creation, String digest) {

    public static final Set<String> DEPENDENCIES = Set.of("tool_schema_version", "retriever_version", "index_version", "safety_policy_version", "eval_set_version");

    private static final int MAX_TEMPLATE_LENGTH = 8192;

    private static final int MAX_VARIABLES = 16;

    private static final int MAX_MODELS = 16;

    private static final int MAX_REASON_LENGTH = 256;

    private static final Pattern DIGEST = Pattern.compile("[a-f0-9]{64}");

    private static final Pattern IDENTIFIER = Pattern.compile("[A-Za-z0-9][A-Za-z0-9_.:/-]{0,95}");

    private static final Pattern VARIABLE = Pattern.compile("[a-zA-Z][a-zA-Z0-9_]{0,31}");

    /** Validate a received manifest without changing its identity. */
    public PromptManifest {
        require(Objects.equals(digest, contentDigest(identity, definition, creation)));
    }

    /** Freeze validated content and its canonical digest. */
    public static PromptManifest freeze(final Identity identity, final Definition definition, final Creation creation) {
        return new PromptManifest(identity, definition, creation, contentDigest(identity, definition, creation));
    }

    private static String contentDigest(final Identity identity, final Definition definition, final Creation creation) {
        Objects.requireNonNull(identity);
        Objects.requireNonNull(definition);
        Objects.requireNonNull(creation);
        Target target = definition.target();
        List<?> variables = definition.templateVariables().entrySet().stream()
                .map(entry -> List.of(entry.getKey(), entry.getValue().type(), entry.getValue().limit())).toList();
        List<?> payload = List.of("shenyu-prompt-manifest-v1", List.of(identity.namespaceId(), identity.tenant(), identity.promptId(), identity.promptVersion()),
                List.of(target.taskType(), target.modelFamily(), target.compatibleModels(), target.dependencies(), target.modelConfigDigest()), definition.systemPrompt(), variables,
                List.of(creation.owner(), creation.createdBy(), creation.createdAt(), creation.changeReason()));
        return sha256(GsonUtils.getGson().toJson(payload));
    }

    /** SHA-256 of a UTF-8 string. */
    public static String sha256(final String value) {
        try {
            return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(value.getBytes(StandardCharsets.UTF_8)));
        } catch (NoSuchAlgorithmException ex) {
            throw new IllegalStateException(ex);
        }
    }

    /** Validate a bounded, non-secret identifier used in the registry. */
    public static String identifier(final String value) {
        require(Objects.nonNull(value) && IDENTIFIER.matcher(value).matches());
        return value;
    }

    /** Reject invalid configuration without including its contents in an error. */
    public static void require(final boolean valid) {
        if (!valid) {
            throw new IllegalArgumentException("Invalid prompt registry data");
        }
    }

    /** Namespace-qualified content identity. */
    public record Identity(String namespaceId, String tenant, String promptId, String promptVersion) {
        public Identity {
            identifier(namespaceId);
            identifier(tenant);
            identifier(promptId);
            identifier(promptVersion);
        }
    }

    /** Model/config and dependency pins used during evaluation. */
    public record Target(String taskType, String modelFamily, Set<String> compatibleModels, Map<String, String> dependencies, String modelConfigDigest) {
        public Target {
            identifier(taskType);
            identifier(modelFamily);
            require(Objects.nonNull(modelConfigDigest) && DIGEST.matcher(modelConfigDigest).matches());
            require(!compatibleModels.isEmpty() && compatibleModels.size() <= MAX_MODELS);
            compatibleModels.forEach(PromptManifest::identifier);
            compatibleModels = Collections.unmodifiableSet(new TreeSet<>(compatibleModels));
            require(DEPENDENCIES.equals(dependencies.keySet()));
            dependencies.values().forEach(pin -> {
                identifier(pin);
                require(!"unknown".equalsIgnoreCase(pin) && !"latest".equalsIgnoreCase(pin));
            });
            require(!"unused".equals(dependencies.get("eval_set_version")));
            dependencies = Collections.unmodifiableMap(new TreeMap<>(dependencies));
        }
    }

    /** Scalar substitution inside a fixed system-role text message. */
    public record Variable(String type, int limit) {
        public Variable {
            require(Set.of("string", "integer", "boolean").contains(type));
            require(limit > 0 && limit <= MAX_TEMPLATE_LENGTH);
        }
    }

    /** Draft content, validated again when frozen or admitted from sync. */
    public record Definition(String systemPrompt, Map<String, Variable> templateVariables, Target target) {
        public Definition {
            require(Objects.nonNull(systemPrompt) && !systemPrompt.isBlank() && systemPrompt.length() <= MAX_TEMPLATE_LENGTH);
            require(templateVariables.size() <= MAX_VARIABLES);
            templateVariables.keySet().forEach(key -> require(VARIABLE.matcher(key).matches()));
            templateVariables.values().forEach(Objects::requireNonNull);
            templateVariables = Collections.unmodifiableMap(new TreeMap<>(templateVariables));
            Objects.requireNonNull(target);
            PromptTemplate.validate(systemPrompt, templateVariables.keySet());
        }
    }

    /** Server-recorded creation and authorship metadata. */
    public record Creation(String owner, String createdBy, long createdAt, String changeReason) {
        public Creation {
            identifier(owner);
            identifier(createdBy);
            require(createdAt > 0);
            require(Objects.nonNull(changeReason) && !changeReason.isBlank() && changeReason.length() <= MAX_REASON_LENGTH);
        }
    }

}
