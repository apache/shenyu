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

import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonPrimitive;

import java.util.HashSet;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.function.Function;

/** Single-pass interpolation of declared scalar variables. Values are never interpreted as templates. */
public final class PromptTemplate {

    private static final String OPEN = "${";

    private static final int MAX_RENDERED_LENGTH = 16384;

    private PromptTemplate() {
    }

    static void validate(final String template, final Set<String> declared) {
        Set<String> used = new HashSet<>();
        interpolate(template, key -> {
            PromptManifest.require(declared.contains(key));
            used.add(key);
            return "";
        });
        PromptManifest.require(used.equals(declared));
    }

    /**
     * Render a system message. The caller puts its result in a JSON string value.
     *
     * @param definition frozen template and declared variables
     * @param values request values for the declared variables
     * @return bounded literal system text
     */
    public static String render(final PromptManifest.Definition definition, final JsonObject values) {
        Map<String, PromptManifest.Variable> declarations = definition.templateVariables();
        PromptManifest.require(Objects.equals(values.keySet(), declarations.keySet()));
        return interpolate(definition.systemPrompt(), key -> scalar(declarations.get(key), values.get(key)));
    }

    private static String interpolate(final String template, final Function<String, String> value) {
        StringBuilder result = new StringBuilder();
        int start = 0;
        int next = template.indexOf(OPEN);
        while (next >= 0) {
            int end = template.indexOf('}', next + OPEN.length());
            PromptManifest.require(end >= 0);
            result.append(template, start, next).append(value.apply(template.substring(next + OPEN.length(), end)));
            PromptManifest.require(result.length() <= MAX_RENDERED_LENGTH);
            start = end + 1;
            next = template.indexOf(OPEN, start);
        }
        result.append(template, start, template.length());
        PromptManifest.require(result.length() <= MAX_RENDERED_LENGTH);
        return result.toString();
    }

    private static String scalar(final PromptManifest.Variable variable, final JsonElement value) {
        PromptManifest.require(Objects.nonNull(value) && value.isJsonPrimitive());
        JsonPrimitive primitive = value.getAsJsonPrimitive();
        String text = primitive.getAsString();
        PromptManifest.require(text.length() <= variable.limit());
        boolean valid = switch (variable.type()) {
            case "string" -> primitive.isString();
            case "boolean" -> primitive.isBoolean();
            case "integer" -> primitive.isNumber() && text.matches("-?(0|[1-9][0-9]*)");
            default -> false;
        };
        PromptManifest.require(valid);
        return text;
    }
}
