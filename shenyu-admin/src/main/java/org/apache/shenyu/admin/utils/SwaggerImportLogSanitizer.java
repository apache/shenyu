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
import org.apache.shenyu.admin.model.dto.SwaggerImportRequest;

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
     * @param request import request
     * @return log-safe summary with project name, namespace and redacted URL
     */
    public static String describe(final SwaggerImportRequest request) {
        if (Objects.isNull(request)) {
            return "{}";
        }
        return "projectName='" + request.getProjectName() + "', namespaceId='" + request.getNamespaceId()
                + "', swaggerUrl='" + redactUrl(request.getSwaggerUrl()) + "'";
    }

    /**
     * Keep only the scheme, host, port and path of the URL; drop user-info and redact query and fragment.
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
            String host = uri.getHost();
            if (StringUtils.isBlank(scheme) || StringUtils.isBlank(host)) {
                return REDACTED;
            }
            StringBuilder redacted = new StringBuilder(scheme).append("://").append(host);
            if (uri.getPort() != -1) {
                redacted.append(':').append(uri.getPort());
            }
            String path = uri.getRawPath();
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
}
