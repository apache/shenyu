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

import org.apache.commons.lang3.StringUtils;

import java.net.URI;
import java.util.Objects;

/**
 * Redacts credential-bearing parts of Swagger import URLs before they reach logs.
 */
public final class SwaggerImportLogSanitizer {

    /**
     * Placeholder used for redacted query strings, fragments and unparseable URLs.
     */
    public static final String REDACTED = "<redacted>";

    private SwaggerImportLogSanitizer() {
    }

    /**
     * Describe an import request for logging without exposing credentials, project description or raw URLs.
     *
     * @param projectName project name
     * @param namespaceId namespace id
     * @param swaggerUrl raw Swagger URL
     * @return log-safe summary with project name, namespace and redacted URL
     */
    public static String describe(final String projectName, final String namespaceId, final String swaggerUrl) {
        return "projectName='" + sanitizeText(projectName) + "', namespaceId='" + sanitizeText(namespaceId)
                + "', swaggerUrl='" + redactUrl(swaggerUrl) + "'";
    }

    /**
     * Replace ISO control characters so user supplied values cannot forge log lines.
     *
     * @param value raw value
     * @return value without control characters
     */
    public static String sanitizeText(final String value) {
        if (Objects.isNull(value)) {
            return null;
        }
        StringBuilder sanitized = new StringBuilder(value.length());
        for (int i = 0; i < value.length(); i++) {
            char current = value.charAt(i);
            sanitized.append(Character.isISOControl(current) ? '_' : current);
        }
        return sanitized.toString();
    }

    /**
     * Keep only the scheme, host, port and path of the URL; drop user-info, matrix parameters, query and fragment.
     *
     * @param swaggerUrl raw user supplied URL
     * @return redacted URL safe for logging
     */
    public static String redactUrl(final String swaggerUrl) {
        if (StringUtils.isBlank(swaggerUrl)) {
            return swaggerUrl;
        }
        try {
            URI uri = URI.create(swaggerUrl.trim());
            String scheme = uri.getScheme();
            if (StringUtils.isBlank(scheme)) {
                return REDACTED;
            }
            String authority = endpointAuthority(uri);
            if (StringUtils.isBlank(authority)) {
                return REDACTED;
            }
            StringBuilder redacted = new StringBuilder(scheme).append("://").append(authority);
            String path = stripMatrixParameters(uri.getRawPath());
            if (StringUtils.isNotBlank(path)) {
                redacted.append(path);
            }
            if (StringUtils.isNotBlank(uri.getRawQuery())) {
                redacted.append("?").append(REDACTED);
            }
            if (StringUtils.isNotBlank(uri.getRawFragment())) {
                redacted.append("#").append(REDACTED);
            }
            return redacted.toString();
        } catch (IllegalArgumentException e) {
            return REDACTED;
        }
    }

    private static String endpointAuthority(final URI uri) {
        String host = uri.getHost();
        if (StringUtils.isNotBlank(host)) {
            return uri.getPort() == -1 ? host : host + ":" + uri.getPort();
        }
        String rawAuthority = uri.getRawAuthority();
        if (StringUtils.isBlank(rawAuthority)) {
            return null;
        }
        int userInfoSeparator = rawAuthority.lastIndexOf('@');
        String authority = userInfoSeparator >= 0 ? rawAuthority.substring(userInfoSeparator + 1) : rawAuthority;
        return StringUtils.isBlank(authority) ? null : authority;
    }

    private static String stripMatrixParameters(final String rawPath) {
        if (StringUtils.isBlank(rawPath)) {
            return rawPath;
        }
        String[] segments = rawPath.split("/", -1);
        StringBuilder path = new StringBuilder(rawPath.length());
        for (int i = 0; i < segments.length; i++) {
            if (i > 0) {
                path.append('/');
            }
            String segment = segments[i];
            int matrixSeparator = segment.indexOf(';');
            path.append(matrixSeparator >= 0 ? segment.substring(0, matrixSeparator) : segment);
        }
        return path.toString();
    }
}
