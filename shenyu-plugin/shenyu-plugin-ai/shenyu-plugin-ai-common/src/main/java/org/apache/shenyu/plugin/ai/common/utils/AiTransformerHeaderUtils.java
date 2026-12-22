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

import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ObjectNode;
import org.springframework.http.HttpHeaders;

import java.util.Locale;
import java.util.Objects;
import java.util.Set;

/**
 * Builds the model-context view of HTTP headers for the AI transformer prompts.
 *
 * <p>Only headers on an explicit allow-list of representation metadata are forwarded to the model.
 * Credentials, cookies, forwarding, tenant and internal trust headers are dropped by default.</p>
 */
public final class AiTransformerHeaderUtils {

    /**
     * Lower-case names of the headers that are safe to include in a model prompt.
     */
    public static final Set<String> SAFE_HEADERS = Set.of(
            HttpHeaders.ACCEPT.toLowerCase(Locale.ROOT),
            HttpHeaders.ACCEPT_LANGUAGE.toLowerCase(Locale.ROOT),
            HttpHeaders.CACHE_CONTROL.toLowerCase(Locale.ROOT),
            HttpHeaders.CONTENT_ENCODING.toLowerCase(Locale.ROOT),
            HttpHeaders.CONTENT_LANGUAGE.toLowerCase(Locale.ROOT),
            HttpHeaders.CONTENT_LENGTH.toLowerCase(Locale.ROOT),
            HttpHeaders.CONTENT_TYPE.toLowerCase(Locale.ROOT),
            HttpHeaders.USER_AGENT.toLowerCase(Locale.ROOT));

    private AiTransformerHeaderUtils() {
    }

    /**
     * Whether the header may be serialized into a model prompt.
     *
     * @param headerName header name
     * @return true when the header is on the allow-list
     */
    public static boolean isSafeHeader(final String headerName) {
        return Objects.nonNull(headerName) && SAFE_HEADERS.contains(headerName.toLowerCase(Locale.ROOT));
    }

    /**
     * Serialize only the allow-listed headers into a JSON object.
     *
     * @param headers      source headers
     * @param objectMapper mapper used to create the JSON object
     * @return JSON object holding the safe headers only
     */
    public static ObjectNode toSafeJson(final HttpHeaders headers, final ObjectMapper objectMapper) {
        ObjectNode headersNode = objectMapper.createObjectNode();
        if (Objects.isNull(headers)) {
            return headersNode;
        }
        headers.forEach((name, values) -> {
            if (isSafeHeader(name) && Objects.nonNull(values)) {
                headersNode.put(name, String.join(",", values));
            }
        });
        return headersNode;
    }
}
