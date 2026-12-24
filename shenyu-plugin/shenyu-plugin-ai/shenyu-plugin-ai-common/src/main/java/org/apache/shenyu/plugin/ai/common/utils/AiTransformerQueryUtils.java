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

package org.apache.shenyu.plugin.ai.common.utils;

import java.util.Arrays;
import java.util.HashMap;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.stream.Collectors;

/**
 * Query-string masking shared by the AI request transformer prompt and the request replay.
 *
 * <p>Only credential-like parameter values are masked before the model sees the path. When the model
 * echoes the prompt, the masked parameters are restored from the inbound query, so a model answer can
 * never rewrite a real credential into the placeholder.
 */
public final class AiTransformerQueryUtils {

    /**
     * Placeholder written into the prompt in place of a sensitive query value.
     */
    public static final String REDACTED_VALUE = "***";

    /**
     * Lower-cased and separator-free name fragments of query parameters whose value is a credential.
     */
    private static final Set<String> SENSITIVE_NAME_FRAGMENTS = Set.of(
            "token", "secret", "password", "passwd", "pwd", "credential", "signature",
            "apikey", "accesskey", "privatekey", "sessionid", "authorization");

    private AiTransformerQueryUtils() {
    }

    /**
     * Mask the values of credential-like query parameters and leave the other parameters untouched.
     *
     * @param query raw query string, without the leading {@code ?}
     * @return query string safe to put into a model prompt
     */
    public static String redactSensitiveQuery(final String query) {
        if (query.isEmpty()) {
            return query;
        }
        return Arrays.stream(query.split("&", -1))
                .map(parameter -> {
                    int separator = parameter.indexOf('=');
                    if (separator < 0) {
                        return REDACTED_VALUE;
                    }
                    String name = parameter.substring(0, separator);
                    return isSensitiveParameter(name) ? name + "=" + REDACTED_VALUE : parameter;
                })
                .collect(Collectors.joining("&"));
    }

    /**
     * Put the inbound value back for every parameter the model echoed as {@link #REDACTED_VALUE}.
     *
     * @param rewrittenQuery query string returned by the model
     * @param originalQuery  raw query string of the inbound request
     * @return query string safe to forward upstream
     */
    public static String restoreRedactedQueryValues(final String rewrittenQuery, final String originalQuery) {
        if (Objects.isNull(originalQuery) || !rewrittenQuery.contains(REDACTED_VALUE)) {
            return rewrittenQuery;
        }
        Map<String, String> originalValues = new HashMap<>();
        Arrays.stream(originalQuery.split("&", -1)).forEach(parameter -> {
            int separator = parameter.indexOf('=');
            if (separator > 0) {
                originalValues.putIfAbsent(parameter.substring(0, separator), parameter.substring(separator + 1));
            }
        });
        return Arrays.stream(rewrittenQuery.split("&", -1))
                .map(parameter -> {
                    int separator = parameter.indexOf('=');
                    if (separator <= 0) {
                        return parameter;
                    }
                    String name = parameter.substring(0, separator);
                    String value = parameter.substring(separator + 1);
                    String originalValue = originalValues.get(name);
                    return REDACTED_VALUE.equals(value) && Objects.nonNull(originalValue)
                            ? name + "=" + originalValue : parameter;
                })
                .collect(Collectors.joining("&"));
    }

    /**
     * Whether a query parameter value is a credential that must not reach the model.
     *
     * @param name parameter name as written in the query string
     * @return true when the value is credential-like
     */
    public static boolean isSensitiveParameter(final String name) {
        String normalized = name.toLowerCase(Locale.ROOT).replace("-", "").replace("_", "");
        if ("key".equals(normalized) || "auth".equals(normalized) || "sign".equals(normalized)) {
            return true;
        }
        for (String fragment : SENSITIVE_NAME_FRAGMENTS) {
            if (normalized.contains(fragment)) {
                return true;
            }
        }
        return false;
    }
}
