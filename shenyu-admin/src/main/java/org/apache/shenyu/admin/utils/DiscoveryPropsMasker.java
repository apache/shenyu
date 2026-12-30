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

package org.apache.shenyu.admin.utils;

import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonPrimitive;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.exception.DiscoveryCredentialPlaceholderException;
import org.apache.shenyu.common.utils.GsonUtils;

import java.util.Arrays;
import java.util.HashSet;
import java.util.Locale;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;

/**
 * Masks registry credential values in discovery props for Admin read responses
 * and restores stored credentials when a client submits the mask placeholder.
 */
public final class DiscoveryPropsMasker {

    /**
     * The fixed placeholder token shared by every masking surface (discovery props
     * read masking, websocket payload redaction).
     */
    public static final String MASKING_PLACEHOLDER = "******";

    /**
     * Placeholder returned in place of a credential value and recognized on write-back.
     */
    public static final String MASK_PLACEHOLDER = MASKING_PLACEHOLDER;

    /**
     * Registry credential keys consumed by the register repositories: Nacos reads
     * accessKey/secretKey, ZooKeeper reads digest and Apollo reads token, alongside
     * the common password-style keys. Matched case-insensitively.
     */
    private static final Set<String> CREDENTIAL_KEYS = new HashSet<>(Arrays.asList(
            "password", "passwd", "secret", "secretkey", "accesskey", "token", "digest"));

    private DiscoveryPropsMasker() {
    }

    /**
     * Replace credential values with the mask placeholder for read responses.
     * Props without credentials or that cannot be parsed are returned unchanged.
     * Non-string credential values (numbers, booleans, objects, arrays) are left unchanged because
     * they never carry a credential and are not part of the masked contract.
     *
     * @param props the stored props JSON
     * @return the masked props JSON
     */
    public static String mask(final String props) {
        JsonObject object = parseObject(props);
        if (Objects.isNull(object)) {
            return props;
        }
        boolean masked = false;
        for (String key : new HashSet<>(object.keySet())) {
            if (!isCredentialKey(key)) {
                continue;
            }
            JsonPrimitive value = credentialValue(object, key);
            if (Objects.isNull(value) || !value.isString() || MASK_PLACEHOLDER.equals(value.getAsString())
                    || StringUtils.isBlank(value.getAsString())) {
                continue;
            }
            object.addProperty(key, MASK_PLACEHOLDER);
            masked = true;
        }
        return masked ? object.toString() : props;
    }

    /**
     * Whether the submitted props carry the mask placeholder for any credential key,
     * used to reject a create whose credential can never be restored.
     *
     * @param props the submitted props JSON
     * @return true when a credential key equals the placeholder
     */
    public static boolean containsPlaceholder(final String props) {
        JsonObject object = parseObject(props);
        if (Objects.isNull(object)) {
            return false;
        }
        for (String key : object.keySet()) {
            if (!isCredentialKey(key)) {
                continue;
            }
            JsonPrimitive value = credentialValue(object, key);
            if (Objects.nonNull(value) && value.isString() && MASK_PLACEHOLDER.equals(value.getAsString())) {
                return true;
            }
        }
        return false;
    }

    /**
     * Whether the submitted props carry the placeholder for a credential key that
     * the stored props never carried, so the update has no stored value to restore
     * and the placeholder would otherwise be persisted as the real credential.
     *
     * @param submittedProps the props JSON submitted by the client
     * @param storedProps the currently stored props JSON
     * @return true when a placeholder credential key has no stored counterpart
     */
    public static boolean hasUnrestorablePlaceholder(final String submittedProps, final String storedProps) {
        JsonObject submitted = parseObject(submittedProps);
        JsonObject stored = parseObject(storedProps);
        if (Objects.isNull(submitted) || Objects.isNull(stored)) {
            return false;
        }
        for (String key : new HashSet<>(submitted.keySet())) {
            if (!isCredentialKey(key)) {
                continue;
            }
            JsonPrimitive submittedValue = credentialValue(submitted, key);
            if (Objects.isNull(submittedValue) || !submittedValue.isString() || !MASK_PLACEHOLDER.equals(submittedValue.getAsString())) {
                continue;
            }
            if (!stored.has(key)) {
                return true;
            }
        }
        return false;
    }

    /**
     * The value of a credential key when it is a primitive, or null when the key carries an object or an array.
     * Gson answers {@link IllegalStateException} for {@code getAsJsonPrimitive()} on those, and they are not a
     * credential of the masked contract.
     *
     * @param object the props object
     * @param key the credential key
     * @return the primitive value, or null
     */
    private static JsonPrimitive credentialValue(final JsonObject object, final String key) {
        JsonElement value = object.get(key);
        return value instanceof JsonPrimitive ? (JsonPrimitive) value : null;
    }

    /**
     * Whether the given props key names a registry credential, matched case-insensitively.
     *
     * @param key the props key
     * @return true when the key is a credential key
     */
    public static boolean isCredentialKey(final String key) {
        return Objects.nonNull(key) && CREDENTIAL_KEYS.contains(key.toLowerCase(Locale.ROOT));
    }

    /**
     * Restore stored credential values when a submitted props carries the mask placeholder.
     * Returns null when nothing needs restoring so callers keep the submitted value.
     *
     * @param submittedProps the props JSON submitted by the client
     * @param storedProps the currently stored props JSON
     * @return the props JSON with stored credentials restored, or null when unchanged
     */
    public static String restore(final String submittedProps, final String storedProps) {
        JsonObject submitted = parseObject(submittedProps);
        JsonObject stored = parseObject(storedProps);
        if (Objects.isNull(submitted) || Objects.isNull(stored)) {
            return null;
        }
        boolean restored = false;
        for (String key : new HashSet<>(submitted.keySet())) {
            if (!isCredentialKey(key)) {
                continue;
            }
            JsonElement submittedValue = submitted.get(key);
            if (!(submittedValue instanceof JsonPrimitive) || !MASK_PLACEHOLDER.equals(((JsonPrimitive) submittedValue).getAsString())) {
                continue;
            }
            JsonElement storedValue = stored.get(key);
            if (Objects.isNull(storedValue)) {
                continue;
            }
            submitted.add(key, storedValue);
            restored = true;
        }
        return restored ? submitted.toString() : null;
    }

    /**
     * The props to store for an update: every submitted placeholder is replaced with the stored credential.
     * A placeholder without a stored credential is rejected, so it cannot become the credential.
     *
     * @param submittedProps the props JSON submitted by the client
     * @param storedProps the currently stored props JSON
     * @return the props JSON to store
     */
    public static String restoreOrReject(final String submittedProps, final String storedProps) {
        boolean nothingStored = Objects.isNull(parseObject(storedProps));
        if (nothingStored && containsPlaceholder(submittedProps) || hasUnrestorablePlaceholder(submittedProps, storedProps)) {
            throw new DiscoveryCredentialPlaceholderException();
        }
        return Optional.ofNullable(restore(submittedProps, storedProps)).orElse(submittedProps);
    }

    /**
     * Whether two props JSON strings carry the same values, so a credential restored
     * from the placeholder is not reported as a configuration change. Comparison is
     * on parsed values, not raw text, because restored JSON may reorder keys.
     *
     * @param before the previously stored props JSON
     * @param after the newly submitted props JSON
     * @return true when both carry equal values or both cannot be parsed as objects
     */
    public static boolean propsEqual(final String before, final String after) {
        if (Objects.equals(before, after)) {
            return true;
        }
        JsonObject beforeObject = parseObject(before);
        JsonObject afterObject = parseObject(after);
        if (Objects.isNull(beforeObject) || Objects.isNull(afterObject)) {
            return false;
        }
        return beforeObject.equals(afterObject);
    }

    private static JsonObject parseObject(final String props) {
        if (StringUtils.isBlank(props)) {
            return null;
        }
        try {
            JsonElement parsed = GsonUtils.getInstance().fromJson(props, JsonElement.class);
            if (Objects.isNull(parsed) || !parsed.isJsonObject()) {
                return null;
            }
            return parsed.getAsJsonObject();
        } catch (RuntimeException ex) {
            return null;
        }
    }
}
