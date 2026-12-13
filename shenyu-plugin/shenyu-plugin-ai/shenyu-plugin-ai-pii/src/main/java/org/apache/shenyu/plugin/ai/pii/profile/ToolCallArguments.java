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

package org.apache.shenyu.plugin.ai.pii.profile;

import com.google.gson.JsonArray;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonParseException;
import com.google.gson.JsonParser;
import com.google.gson.JsonPrimitive;

import java.util.List;
import java.util.Map;
import java.util.Objects;

/**
 * The decoded scalar values of a tool or function call {@code arguments} member.
 * The arguments are themselves a serialized JSON document, so scanning the raw
 * member text misses any identifier the tool recovers by parsing it:
 * {@code {"email":"alice\u0040example.com"}} carries no literal {@code @} yet
 * decodes to {@code alice@example.com}. The member is therefore parsed and every
 * string, number and boolean inside it is exposed as a text slot, see
 * {@link ArgumentValueSlot}. A blank member carries no text and yields no slot;
 * a present member other than a blank string or a string containing an object
 * or array is malformed and follows the rule failure policy at profile selection.
 */
final class ToolCallArguments {

    private ToolCallArguments() {
    }

    /**
     * Collect a slot per decoded scalar value of the {@code arguments} member.
     *
     * @param holder the object that holds the member
     * @param member the member name
     * @param slots the collector
     */
    static void collectSlots(final JsonObject holder, final String member, final List<PiiTextSlot> slots) {
        JsonElement element = holder.get(member);
        if (!isString(element)) {
            return;
        }
        JsonElement parsed = parse(element.getAsString());
        if (Objects.isNull(parsed)) {
            // blank carries no text and malformed is rejected at selection, neither yields a slot
            return;
        }
        walk(holder, member, parsed, parsed, slots);
    }

    /**
     * Whether the member is present and has an unsupported extraction shape.
     *
     * @param element the member value
     * @return true when the arguments are present but cannot be scanned
     */
    static boolean isMalformed(final JsonElement element) {
        if (Objects.isNull(element)) {
            return false;
        }
        if (!isString(element)) {
            return true;
        }
        String value = element.getAsString();
        // a blank argument list carries no text and is not malformed
        return !value.trim().isEmpty() && Objects.isNull(parse(value));
    }

    private static void walk(final JsonObject holder, final String member, final JsonElement root,
                             final JsonElement current, final List<PiiTextSlot> slots) {
        if (current.isJsonObject()) {
            JsonObject object = current.getAsJsonObject();
            for (Map.Entry<String, JsonElement> entry : object.entrySet()) {
                String key = entry.getKey();
                if (entry.getValue().isJsonPrimitive()) {
                    slots.add(new ArgumentValueSlot(holder, member, root,
                            () -> object.get(key).getAsString(), value -> object.addProperty(key, value)));
                } else {
                    walk(holder, member, root, entry.getValue(), slots);
                }
            }
        } else if (current.isJsonArray()) {
            JsonArray array = current.getAsJsonArray();
            for (int i = 0; i < array.size(); i++) {
                final int index = i;
                if (array.get(index).isJsonPrimitive()) {
                    slots.add(new ArgumentValueSlot(holder, member, root,
                            () -> array.get(index).getAsString(), value -> array.set(index, new JsonPrimitive(value))));
                } else {
                    walk(holder, member, root, array.get(index), slots);
                }
            }
        }
    }

    private static JsonElement parse(final String arguments) {
        if (arguments.trim().isEmpty()) {
            return null;
        }
        try {
            JsonElement parsed = JsonParser.parseString(arguments);
            return parsed.isJsonObject() || parsed.isJsonArray() ? parsed : null;
        } catch (JsonParseException e) {
            return null;
        }
    }

    private static boolean isString(final JsonElement element) {
        return Objects.nonNull(element) && element.isJsonPrimitive() && element.getAsJsonPrimitive().isString();
    }
}
