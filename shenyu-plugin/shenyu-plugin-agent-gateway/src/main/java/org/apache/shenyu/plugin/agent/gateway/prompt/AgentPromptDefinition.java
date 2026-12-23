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

package org.apache.shenyu.plugin.agent.gateway.prompt;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.node.ObjectNode;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.utils.AgentPromptNames;

import java.nio.charset.StandardCharsets;
import java.util.HashSet;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/** Frozen bounded prompt metadata shared by local and remote registrations. */
public final class AgentPromptDefinition {

    private static final String NAME_FIELD = "name";

    private static final String DESCRIPTION_FIELD = "description";

    private static final String ARGUMENTS_FIELD = "arguments";

    private static final String REQUIRED_FIELD = "required";

    private static final int MAX_METADATA_BYTES = 16 * 1024;

    private static final int MAX_ARGUMENTS = 32;

    private static final int MAX_ARGUMENT_NAME_LENGTH = 128;

    private static final int MAX_ARGUMENT_VALUE_LENGTH = 16 * 1024;

    private static final int MAX_RESULT_MESSAGES = 64;

    private static final int MAX_RESULT_BYTES = 1024 * 1024;

    private static final int MAX_DESCRIPTION_LENGTH = 4096;

    private final ObjectNode metadata;

    public AgentPromptDefinition(final ObjectNode source) {
        Objects.requireNonNull(source, "metadata");
        text(source.get(NAME_FIELD), AgentPromptNames.MAX_EXPOSED_LENGTH);
        if (!AgentPromptNames.exposed(source.path(NAME_FIELD).asText())) {
            throw new IllegalArgumentException("Invalid prompt name");
        }
        if (source.has(DESCRIPTION_FIELD)) {
            description(source.get(DESCRIPTION_FIELD));
        }
        if (source.toString().getBytes(StandardCharsets.UTF_8).length > MAX_METADATA_BYTES) {
            throw new IllegalArgumentException("Prompt metadata exceeds limit");
        }
        validateArguments(source);
        metadata = source.deepCopy();
    }

    private static void validateArguments(final ObjectNode source) {
        if (!source.has(ARGUMENTS_FIELD)) {
            return;
        }
        JsonNode arguments = source.get(ARGUMENTS_FIELD);
        if (!arguments.isArray() || arguments.size() > MAX_ARGUMENTS) {
            throw new IllegalArgumentException("Invalid prompt arguments");
        }
        Set<String> names = new HashSet<>();
        for (JsonNode argument : arguments) {
            text(argument.get(NAME_FIELD), MAX_ARGUMENT_NAME_LENGTH);
            if (!names.add(argument.get(NAME_FIELD).textValue()) || argument.has(REQUIRED_FIELD) && !argument.get(REQUIRED_FIELD).isBoolean()) {
                throw new IllegalArgumentException("Invalid prompt argument");
            }
            if (argument.has(DESCRIPTION_FIELD)) {
                description(argument.get(DESCRIPTION_FIELD));
            }
        }
    }

    public String name() {
        return metadata.get(NAME_FIELD).textValue();
    }

    public ObjectNode metadata() {
        return metadata.deepCopy();
    }

    public void validate(final Map<String, String> arguments) {
        if (arguments.size() > MAX_ARGUMENTS) {
            throw new IllegalArgumentException("Too many prompt arguments");
        }
        Set<String> names = new HashSet<>();
        if (metadata.has(ARGUMENTS_FIELD)) {
            for (JsonNode declaration : metadata.get(ARGUMENTS_FIELD)) {
                String name = declaration.get(NAME_FIELD).textValue();
                names.add(name);
                if (declaration.path(REQUIRED_FIELD).asBoolean(false) && !arguments.containsKey(name)) {
                    throw new IllegalArgumentException("Missing required prompt argument");
                }
            }
        }
        if (!names.containsAll(arguments.keySet()) || arguments.values().stream().anyMatch(value -> Objects.isNull(value) || value.length() > MAX_ARGUMENT_VALUE_LENGTH)) {
            throw new IllegalArgumentException("Invalid prompt arguments");
        }
    }

    public static ObjectNode validateResult(final ObjectNode result) {
        if (!result.path(Constants.MESSAGES).isArray() || result.path(Constants.MESSAGES).isEmpty() || result.get(Constants.MESSAGES).size() > MAX_RESULT_MESSAGES
                || result.toString().getBytes(StandardCharsets.UTF_8).length > MAX_RESULT_BYTES) {
            throw new IllegalArgumentException("Invalid prompt result");
        }
        if (result.has(DESCRIPTION_FIELD)) {
            description(result.get(DESCRIPTION_FIELD));
        }
        for (JsonNode message : result.get(Constants.MESSAGES)) {
            if (!isSupportedMessage(message)) {
                throw new IllegalArgumentException("Unsupported prompt message");
            }
        }
        return result.deepCopy();
    }

    private static boolean isSupportedMessage(final JsonNode message) {
        JsonNode content = message.path(Constants.CONTENT);
        return Set.of("user", "assistant").contains(message.path(Constants.ROLE).asText())
                && content.isObject() && "text".equals(content.path("type").asText()) && content.path("text").isTextual();
    }

    private static void description(final JsonNode value) {
        if (!value.isTextual() || value.textValue().length() > MAX_DESCRIPTION_LENGTH) {
            throw new IllegalArgumentException("Invalid prompt description");
        }
    }

    private static void text(final JsonNode value, final int maximum) {
        if (Objects.isNull(value) || !value.isTextual()) {
            throw new IllegalArgumentException("Invalid prompt metadata");
        }
        String text = value.textValue();
        if (text.isBlank() || text.length() > maximum || !text.equals(text.strip()) || text.chars().anyMatch(Character::isISOControl)) {
            throw new IllegalArgumentException("Invalid prompt metadata");
        }
    }
}
