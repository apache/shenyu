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

package org.apache.shenyu.plugin.mcp.server.transport;

import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.net.URI;
import java.net.URISyntaxException;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.stream.Collectors;

/**
 * MCP requires explicit trust independently of browser CORS response headers.
 */
public final class McpOriginPolicy {

    public static final McpOriginPolicy NO_BROWSER_ORIGINS = new McpOriginPolicy(Set.of());

    private static final int MAX_PORT = 65535;

    private final Set<String> origins;

    /**
     * Only complete HTTP origins are eligible. Never infer trust from Host or forwarded headers.
     *
     * @param configuredOrigins explicit origins from shenyu.cross.allowedOrigin.origins
     */
    public McpOriginPolicy(final Set<String> configuredOrigins) {
        origins = configuredOrigins.stream().filter(Objects::nonNull).map(String::trim)
                .filter(McpOriginPolicy::isOrigin).collect(Collectors.toUnmodifiableSet());
    }

    private static boolean isOrigin(final String value) {
        try {
            URI uri = new URI(value);
            if (!"https".equals(uri.getScheme()) && !"http".equals(uri.getScheme())) {
                return false;
            }
            if (Objects.isNull(uri.getHost()) || uri.getPort() > MAX_PORT || uri.getPort() == 0) {
                return false;
            }
            String port = uri.getPort() == -1 ? "" : ":" + uri.getPort();
            return (uri.getScheme() + "://" + uri.getHost() + port).equals(value);
        } catch (URISyntaxException ex) {
            return false;
        }
    }

    /**
     * Non-browser clients may omit Origin. Multiple fields and lists are not a single serialized origin.
     *
     * @param headers incoming request headers
     * @return whether to reject this request
     */
    public boolean rejects(final HttpHeaders headers) {
        List<String> values = headers.get(HttpHeaders.ORIGIN);
        return Objects.nonNull(values) && (values.size() != 1 || !origins.contains(values.get(0)));
    }

    /**
     * Reject before session access, including when the route was registered after the CORS filter.
     *
     * @param exchange current request
     * @return completion of the forbidden response
     */
    public static Mono<Void> forbidden(final ServerWebExchange exchange) {
        HttpHeaders headers = exchange.getResponse().getHeaders();
        headers.remove(HttpHeaders.ACCESS_CONTROL_ALLOW_ORIGIN);
        headers.remove(HttpHeaders.ACCESS_CONTROL_ALLOW_CREDENTIALS);
        headers.add(HttpHeaders.VARY, HttpHeaders.ORIGIN);
        exchange.getResponse().setStatusCode(HttpStatus.FORBIDDEN);
        return exchange.getResponse().setComplete();
    }
}
