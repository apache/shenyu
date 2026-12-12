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

import java.util.Objects;

/**
 * The known protocol profiles. Selection validates the containers and text
 * members used by extraction, not the complete provider schema. Malformed
 * extraction shapes are unsupported modes and follow the rule's failure policy;
 * a textual base64 {@code file_data} that cannot be decoded and a tool call
 * {@code arguments} with an unsupported shape are malformed rather than
 * silently skipped, so neither can leak under a fail closed rule. A valid
 * message with no scannable text, such as an image only message, is not a
 * malformed payload.
 */
public final class PiiProtocolProfiles {

    private static final PiiProtocolProfile CHAT = new OpenAiChatProfile();

    private static final PiiProtocolProfile RESPONSES = new OpenAiResponsesProfile();

    private static final PiiProtocolProfile ANTHROPIC = new AnthropicMessagesProfile();

    private static final PiiProtocolProfile GEMINI = new GeminiGenerateContentProfile();

    private static final java.util.List<String> ANTHROPIC_ONLY_BLOCKS = java.util.List.of(
            "tool_use", "tool_result", "thinking", "redacted_thinking");

    private PiiProtocolProfiles() {
    }

    /**
     * Select the profile of a request payload by its validated extraction shape.
     * The Anthropic shape is checked before the generic messages shape so its
     * top-level {@code system} member is never silently dropped.
     *
     * @param root the parsed payload
     * @return the matching profile, or null for unknown or malformed shapes
     */
    public static PiiProtocolProfile select(final JsonObject root) {
        if (Objects.isNull(root)) {
            return null;
        }
        if (root.has("messages")) {
            if (root.has("system")) {
                return validMessages(root.get("messages")) && validSystem(root.get("system")) ? ANTHROPIC : null;
            }
            // system is optional in the Anthropic Messages API: a messages array carrying
            // Anthropic-only block types identifies the shape without a top-level system
            // member — keying on system alone misreads tool_use inputs as plain chat text
            // and forwards them unmasked (#8458 review)
            if (containsAnthropicBlocks(root.get("messages"))) {
                return validMessages(root.get("messages")) ? ANTHROPIC : null;
            }
            return validMessages(root.get("messages")) ? CHAT : null;
        }
        if (root.has("contents")) {
            return validContents(root.get("contents")) ? GEMINI : null;
        }
        JsonElement input = root.get("input");
        return isString(input) || validItems(input) ? RESPONSES : null;
    }

    /**
     * Select the profile of a non streaming response by its extraction shape.
     *
     * @param root the parsed payload
     * @return the matching profile, or null for unknown or malformed shapes
     */
    public static PiiProtocolProfile selectResponse(final JsonObject root) {
        if (Objects.isNull(root)) {
            return null;
        }
        if (root.has("choices")) {
            return validChoices(root.get("choices")) ? CHAT : null;
        }
        if (root.has("candidates")) {
            return validCandidates(root.get("candidates")) ? GEMINI : null;
        }
        JsonElement content = root.get("content");
        if (Objects.nonNull(content) && content.isJsonArray()) {
            return validBlocks(content.getAsJsonArray()) ? ANTHROPIC : null;
        }
        return validItems(root.get("output")) ? RESPONSES : null;
    }

    /**
     * Whether any message content array carries a block type the OpenAI chat shape
     * does not define — the discriminating signal for the Anthropic shape when the
     * optional top-level {@code system} member is absent.
     */
    private static boolean containsAnthropicBlocks(final JsonElement messages) {
        if (Objects.isNull(messages) || !messages.isJsonArray()) {
            return false;
        }
        for (JsonElement message : messages.getAsJsonArray()) {
            if (!message.isJsonObject()) {
                continue;
            }
            JsonElement content = message.getAsJsonObject().get("content");
            if (Objects.isNull(content) || !content.isJsonArray()) {
                continue;
            }
            for (JsonElement part : content.getAsJsonArray()) {
                if (part.isJsonObject() && isString(part.getAsJsonObject().get("type"))
                        && ANTHROPIC_ONLY_BLOCKS.contains(part.getAsJsonObject().get("type").getAsString())) {
                    return true;
                }
            }
        }
        return false;
    }

    private static boolean validSystem(final JsonElement system) {
        if (Objects.isNull(system) || system.isJsonNull()) {
            return false;
        }
        if (isString(system)) {
            return true;
        }
        return system.isJsonArray() && validBlocks(system.getAsJsonArray());
    }

    private static boolean validBlocks(final JsonArray blocks) {
        for (JsonElement block : blocks) {
            if (!block.isJsonObject()) {
                return false;
            }
            JsonObject object = block.getAsJsonObject();
            if (!validTextMember(object)) {
                return false;
            }
            JsonElement type = object.get("type");
            if (Objects.nonNull(type) && !isString(type)) {
                return false;
            }
            JsonElement input = object.get("input");
            if (Objects.nonNull(input) && !input.isJsonNull() && !input.isJsonObject()) {
                return false;
            }
        }
        return true;
    }

    private static boolean validContents(final JsonElement contents) {
        if (Objects.isNull(contents) || !contents.isJsonArray()) {
            return false;
        }
        for (JsonElement content : contents.getAsJsonArray()) {
            if (!content.isJsonObject() || !validContentObject(content.getAsJsonObject())) {
                return false;
            }
        }
        return true;
    }

    private static boolean validContentObject(final JsonObject content) {
        JsonElement parts = content.get("parts");
        if (Objects.isNull(parts) || !parts.isJsonArray()) {
            return false;
        }
        for (JsonElement part : parts.getAsJsonArray()) {
            if (!part.isJsonObject() || !validTextMember(part.getAsJsonObject())) {
                return false;
            }
        }
        return true;
    }

    private static boolean validCandidates(final JsonElement candidates) {
        if (Objects.isNull(candidates) || !candidates.isJsonArray()) {
            return false;
        }
        for (JsonElement candidate : candidates.getAsJsonArray()) {
            JsonElement content = candidate.isJsonObject() ? candidate.getAsJsonObject().get("content") : null;
            if (Objects.isNull(content) || !content.isJsonObject() || !validContentObject(content.getAsJsonObject())) {
                return false;
            }
        }
        return true;
    }

    private static boolean validMessages(final JsonElement messages) {
        if (Objects.isNull(messages) || !messages.isJsonArray()) {
            return false;
        }
        for (JsonElement message : messages.getAsJsonArray()) {
            if (!message.isJsonObject() || !validMessage(message.getAsJsonObject())) {
                return false;
            }
        }
        return true;
    }

    private static boolean validChoices(final JsonElement choices) {
        if (Objects.isNull(choices) || !choices.isJsonArray()) {
            return false;
        }
        for (JsonElement choice : choices.getAsJsonArray()) {
            if (!choice.isJsonObject()) {
                return false;
            }
            JsonElement message = choice.getAsJsonObject().get("message");
            if (Objects.isNull(message) || !message.isJsonObject() || !validMessage(message.getAsJsonObject())) {
                return false;
            }
        }
        return true;
    }

    private static boolean validMessage(final JsonObject message) {
        if (!validCallArguments(message)) {
            return false;
        }
        JsonElement content = message.get("content");
        if (Objects.nonNull(content) && !content.isJsonNull()) {
            return validContent(content);
        }
        JsonElement calls = message.get("tool_calls");
        JsonElement function = message.get("function_call");
        return Objects.nonNull(calls) && calls.isJsonArray()
                || Objects.nonNull(function) && function.isJsonObject()
                || isString(message.get("refusal"));
    }

    /**
     * A tool call argument list is malformed unless absent, blank or a string
     * containing a JSON object or array. An absent or blank list carries no text.
     */
    private static boolean validCallArguments(final JsonObject message) {
        JsonElement calls = message.get("tool_calls");
        if (Objects.nonNull(calls) && calls.isJsonArray()) {
            for (JsonElement call : calls.getAsJsonArray()) {
                if (!call.isJsonObject()) {
                    continue;
                }
                JsonElement function = call.getAsJsonObject().get("function");
                if (Objects.nonNull(function) && function.isJsonObject()
                        && ToolCallArguments.isMalformed(function.getAsJsonObject().get("arguments"))) {
                    return false;
                }
            }
        }
        JsonElement functionCall = message.get("function_call");
        return !(Objects.nonNull(functionCall) && functionCall.isJsonObject()
                && ToolCallArguments.isMalformed(functionCall.getAsJsonObject().get("arguments")));
    }

    private static boolean validItems(final JsonElement items) {
        if (Objects.isNull(items) || !items.isJsonArray()) {
            return false;
        }
        for (JsonElement item : items.getAsJsonArray()) {
            if (!item.isJsonObject()) {
                return false;
            }
            JsonObject object = item.getAsJsonObject();
            JsonElement type = object.get("type");
            if (Objects.nonNull(type) && !isString(type)) {
                return false;
            }
            if (!validContent(object.get("content")) || !validTextMember(object)) {
                return false;
            }
            if (Objects.nonNull(type) && "function_call".equals(type.getAsString())
                    && ToolCallArguments.isMalformed(object.get("arguments"))) {
                return false;
            }
            if ((Objects.isNull(type) || "message".equals(type.getAsString()))
                    && !validMessage(object) && !isString(object.get("text"))) {
                return false;
            }
        }
        return true;
    }

    private static boolean validContent(final JsonElement content) {
        if (Objects.isNull(content) || content.isJsonNull() || isString(content)) {
            return true;
        }
        if (!content.isJsonArray()) {
            return false;
        }
        for (JsonElement part : content.getAsJsonArray()) {
            if (!part.isJsonObject()) {
                return false;
            }
            JsonObject object = part.getAsJsonObject();
            if (!validTextMember(object)) {
                return false;
            }
            JsonElement type = object.get("type");
            if (Objects.nonNull(type)) {
                if (!isString(type)) {
                    return false;
                }
                String name = type.getAsString();
                if (("text".equals(name) || "input_text".equals(name) || "output_text".equals(name))
                        && !isString(object.get("text"))) {
                    return false;
                }
                if ("file".equals(name) && !validFilePart(object)) {
                    return false;
                }
            }
        }
        return true;
    }

    /**
     * A file part is malformed when its textual base64 {@code file_data} cannot
     * be decoded: the text is claimed to be scanned, so passing it through
     * silently would leak it under a fail closed rule. A binary media type is out
     * of scope instead and stays valid.
     */
    private static boolean validFilePart(final JsonObject part) {
        JsonElement file = part.get("file");
        if (Objects.isNull(file) || !file.isJsonObject()) {
            return true;
        }
        JsonElement fileData = file.getAsJsonObject().get("file_data");
        return !isString(fileData) || !Base64TextData.isUndecodableTextualData(fileData.getAsString());
    }

    private static boolean validTextMember(final JsonObject object) {
        return !object.has("text") || isString(object.get("text"));
    }

    private static boolean isString(final JsonElement element) {
        return Objects.nonNull(element) && element.isJsonPrimitive() && element.getAsJsonPrimitive().isString();
    }
}
