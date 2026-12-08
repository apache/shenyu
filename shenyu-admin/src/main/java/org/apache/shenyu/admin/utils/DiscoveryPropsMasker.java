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
import org.apache.shenyu.common.utils.GsonUtils;

import java.util.Objects;

/**
 * Masks registry credential values in discovery props for Admin read responses
 * and restores stored credentials when a client submits the mask placeholder.
 */
public final class DiscoveryPropsMasker {

    /**
     * Placeholder returned in place of a credential value and recognized on write-back.
     */
    public static final String MASK_PLACEHOLDER = "******";

    private static final String PASSWORD_KEY = "password";

    private DiscoveryPropsMasker() {
    }

    /**
     * Replace credential values with the mask placeholder for read responses.
     * Props without credentials or that cannot be parsed are returned unchanged.
     *
     * @param props the stored props JSON
     * @return the masked props JSON
     */
    public static String mask(final String props) {
        JsonObject object = parseObject(props);
        if (Objects.isNull(object) || !object.has(PASSWORD_KEY)) {
            return props;
        }
        JsonElement value = object.get(PASSWORD_KEY);
        if (!(value instanceof JsonPrimitive) || MASK_PLACEHOLDER.equals(value.getAsString())
                || StringUtils.isBlank(value.getAsString())) {
            return props;
        }
        object.addProperty(PASSWORD_KEY, MASK_PLACEHOLDER);
        return object.toString();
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
        if (Objects.isNull(submitted) || Objects.isNull(stored) || !submitted.has(PASSWORD_KEY)) {
            return null;
        }
        JsonElement submittedValue = submitted.get(PASSWORD_KEY);
        if (!(submittedValue instanceof JsonPrimitive) || !MASK_PLACEHOLDER.equals(submittedValue.getAsString())) {
            return null;
        }
        JsonElement storedValue = stored.get(PASSWORD_KEY);
        if (Objects.isNull(storedValue)) {
            return null;
        }
        submitted.add(PASSWORD_KEY, storedValue);
        return submitted.toString();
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
