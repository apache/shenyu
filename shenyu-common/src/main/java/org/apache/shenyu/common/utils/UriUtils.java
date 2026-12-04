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

package org.apache.shenyu.common.utils;

import org.apache.commons.lang3.StringUtils;

import java.net.URI;
import java.util.Locale;
import java.util.Objects;
import java.util.Set;

/**
 * uri util.
 */
public class UriUtils {

    private static final String PRE_FIX = "/";

    private static final String SCHEME_DELIMITER = "://";

    private static final String HTTP_SCHEME = "http";

    private static final String HTTPS_SCHEME = "https";

    private static final String WS_SCHEME = "ws";

    private static final String WSS_SCHEME = "wss";

    private static final Set<String> SUPPORTED_SCHEMES = Set.of(HTTP_SCHEME, HTTPS_SCHEME, WS_SCHEME, WSS_SCHEME);

    private static final int DEFAULT_HTTP_PORT = 80;

    private static final int DEFAULT_HTTPS_PORT = 443;

    private static final int MAX_PORT = 65535;

    /**
     * Parse an HTTP(S) upstream base URL without user info, a query or a fragment.
     *
     * @param baseUrl configured base URL
     * @return parsed endpoint, preserving the raw path
     * @throws IllegalArgumentException with an input-free reason when the URL is invalid
     */
    public static URI parseHttpEndpoint(final String baseUrl) {
        if (StringUtils.isBlank(baseUrl)) {
            throw new IllegalArgumentException("baseUrl.invalidEndpoint");
        }
        final URI uri;
        try {
            uri = URI.create(baseUrl);
        } catch (IllegalArgumentException e) {
            throw new IllegalArgumentException("baseUrl.invalidSyntax");
        }
        if (!isHttpOrigin(uri) || Objects.nonNull(uri.getRawQuery()) || Objects.nonNull(uri.getRawFragment())) {
            throw new IllegalArgumentException("baseUrl.invalidEndpoint");
        }
        return uri;
    }

    private static boolean isHttpOrigin(final URI uri) {
        boolean http = "http".equalsIgnoreCase(uri.getScheme()) || "https".equalsIgnoreCase(uri.getScheme());
        boolean validPort = uri.getPort() != 0 && uri.getPort() <= MAX_PORT;
        return http && validPort && Objects.nonNull(uri.getHost()) && Objects.isNull(uri.getRawUserInfo());
    }

    /**
     * create URI {@link URI}.
     *
     * @param uri uri string eg:/fallback
     * @return created {@link URI} from uri
     */
    public static URI createUri(final String uri) {
        if (StringUtils.isNotBlank(uri)) {
            return URI.create(uri);
        }
        return null;
    }

    /**
     * create URI {@link URI}.
     *
     * @param scheme    scheme eg:http
     * @param authority registry or server eg: 127.0.0.1:8080
     * @param path      path eg:/ fallback
     * @return created {@link URI} from uri
     */
    public static URI createUri(final String scheme, final String authority, final String path) {
        return createUri(scheme + "://" + authority + repairData(path));
    }

    /**
     * Repair data string.
     *
     * @param name the name
     * @return the string
     */
    public static String repairData(final String name) {
        return name.startsWith(PRE_FIX) ? name : PRE_FIX + name;
    }

    /**
     * Remove prefix string.
     *
     * @param name the name
     * @return the string
     */
    public static String removePrefix(final String name) {
        return name.startsWith(PRE_FIX) ? name.substring(1) : name;
    }

    /**
     * Get the path of uri with parameters.
     *
     * @param uri the uri.
     * @return absolute uri string with parameters.
     */
    public static String getPathWithParams(final URI uri) {
        if (Objects.isNull(uri)) {
            return StringUtils.EMPTY;
        }
        // Preserve query encoding so fallback self-target checks compare raw URI values.
        String params = StringUtils.isEmpty(uri.getRawQuery()) ? "" : "?" + uri.getRawQuery();
        return uri.getRawPath() + params;
    }

    /**
     * appendScheme.
     *
     * @param scheme scheme
     * @param url    url
     * @return {@link String}
     */
    public static String appendScheme(final String url, final String scheme) {
        if (StringUtils.isBlank(url) || StringUtils.isBlank(scheme)) {
            return url;
        }
        if (hasSchemePrefix(url, scheme)) {
            return url;
        }
        return scheme + SCHEME_DELIMITER + url;
    }

    private static boolean hasSchemePrefix(final String url, final String scheme) {
        if (StringUtils.startsWithIgnoreCase(url, scheme + SCHEME_DELIMITER)) {
            return true;
        }
        return SUPPORTED_SCHEMES.stream()
                .anyMatch(known -> StringUtils.startsWithIgnoreCase(url, known + SCHEME_DELIMITER));
    }

    /**
     * get actual port.
     *
     * @param scheme scheme eg:http
     * @param port   port
     * @return {@link int}
     */
    public static int getActualPort(final String scheme, final Integer port) {
        if (Objects.nonNull(port) && port >= 0) {
            return port;
        }
        if (StringUtils.isNotBlank(scheme)) {
            String normalizedScheme = scheme.toLowerCase(Locale.ROOT);
            if (HTTP_SCHEME.equals(normalizedScheme) || WS_SCHEME.equals(normalizedScheme)) {
                return DEFAULT_HTTP_PORT;
            }
            if (HTTPS_SCHEME.equals(normalizedScheme) || WSS_SCHEME.equals(normalizedScheme)) {
                return DEFAULT_HTTPS_PORT;
            }
        }
        return Objects.isNull(port) ? -1 : port;
    }
}
