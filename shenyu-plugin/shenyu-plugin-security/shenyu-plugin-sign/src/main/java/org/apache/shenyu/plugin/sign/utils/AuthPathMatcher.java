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

package org.apache.shenyu.plugin.sign.utils;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.plugin.base.utils.PathMatchUtils;

import java.util.Locale;
import java.util.Objects;

/**
 * Matches an authorized path entry of a credential against the incoming request.
 *
 * <p>Entry grammar — an entry is the {@code path} field of a single authorized-path row
 * ({@code AuthPathData#getPath()}):
 * <ul>
 *   <li>{@code METHOD path-pattern}: authorizes that request method only, e.g.
 *       {@code GET /openapi/demo/order}. Any whitespace run separates the two parts
 *       ({@code "GET  /openapi/demo/order"} and a tab separator are accepted), the method
 *       is compared case-insensitively, and no verb list is consulted — the discriminator
 *       is purely structural: the remainder after the first token must start with
 *       "{@code /}". A non-standard verb such as {@code PURGE} or {@code MKCOL} therefore
 *       works like a standard one.</li>
 *   <li>{@code path-pattern}: authorizes any request method — the legacy behavior, unchanged.</li>
 * </ul>
 *
 * <p>Both forms accept Ant path patterns ({@code ?}, {@code *}, {@code **}), as
 * {@link PathMatchUtils} always has.
 *
 * <p>Nothing enforces the "{@code /}" prefix on the wire — the admin side validates
 * {@code AuthPathDTO#path} only as non-blank — so an entry whose second token does not
 * start with "{@code /}" (for example a typo like {@code GET openapi/demo}) falls back to
 * plain-path matching, exactly as before this grammar existed, and matches no real request.
 */
public final class AuthPathMatcher {

    private static final String WHITESPACE_RUN = "\\s+";

    private AuthPathMatcher() {
    }

    /**
     * Tells whether the request is covered by the authorized path entry.
     *
     * @param authorizedPath the authorized path entry, with or without a method prefix
     * @param requestMethod the HTTP method of the request, may be null
     * @param rawPath the raw path of the request
     * @return true when the entry authorizes the request
     */
    public static boolean match(final String authorizedPath, final String requestMethod, final String rawPath) {
        if (StringUtils.isBlank(authorizedPath)) {
            return false;
        }
        final String[] parts = authorizedPath.trim().split(WHITESPACE_RUN, 2);
        if (parts.length < 2 || !parts[1].startsWith("/")) {
            return PathMatchUtils.match(authorizedPath, rawPath);
        }
        return methodEqualsIgnoreCase(parts[0], requestMethod)
                && PathMatchUtils.match(parts[1], rawPath);
    }

    private static boolean methodEqualsIgnoreCase(final String method, final String requestMethod) {
        return Objects.nonNull(requestMethod)
                && method.toUpperCase(Locale.ROOT).equals(requestMethod.toUpperCase(Locale.ROOT));
    }
}
