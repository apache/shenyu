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

package org.apache.shenyu.plugin.base.utils;

import org.springframework.http.HttpHeaders;
import org.springframework.http.server.reactive.ServerHttpResponse;
import org.springframework.web.server.ServerWebExchange;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;

/**
 * Keeps the CORS headers that the gateway selected for a cross-origin request when the upstream answers with
 * {@code Access-Control-Allow-Origin: *}, which a browser rejects as soon as the request has credentials.
 *
 * <p>Every CORS header that the gateway has set takes the place of the one of the upstream. A header that the gateway
 * has not set stays the one of the upstream, except {@code Access-Control-Allow-Credentials}. An upstream that names
 * an origin itself keeps all of its headers.
 */
public final class GatewayCorsHeaders {

    private static final String ATTRIBUTE = GatewayCorsHeaders.class.getName();

    private static final String ANY_ORIGIN = "*";

    private static final List<String> CORS_HEADERS = List.of(HttpHeaders.ACCESS_CONTROL_ALLOW_ORIGIN,
            HttpHeaders.ACCESS_CONTROL_ALLOW_CREDENTIALS, HttpHeaders.ACCESS_CONTROL_ALLOW_METHODS,
            HttpHeaders.ACCESS_CONTROL_ALLOW_HEADERS, HttpHeaders.ACCESS_CONTROL_EXPOSE_HEADERS,
            HttpHeaders.ACCESS_CONTROL_MAX_AGE);

    private GatewayCorsHeaders() {
    }

    /**
     * Finds the CORS headers of the gateway that take the place of the ones of the upstream. The first call on an
     * exchange has to be made before the headers of the upstream are copied to the response.
     *
     * <p>Only a value that is exactly {@code *} is a wildcard. A list such as {@code *, https://x.example} is not a
     * valid value of this header and is passed on as it is.
     *
     * @param exchange the current exchange
     * @param response the gateway response
     * @param upstreamOrigins the {@code Access-Control-Allow-Origin} values of the upstream, may be null
     * @return the CORS headers of the gateway, or null if the headers of the upstream are to be used
     */
    public static HttpHeaders replacement(final ServerWebExchange exchange, final ServerHttpResponse response,
                                          final List<String> upstreamOrigins) {
        final HttpHeaders gateway = snapshot(exchange, response);
        return gateway.isEmpty() || Objects.isNull(upstreamOrigins) || !upstreamOrigins.contains(ANY_ORIGIN) ? null : gateway;
    }

    /**
     * Replaces the wildcard origin and the CORS headers that belong to it with the ones of the gateway.
     *
     * @param exchange the current exchange
     * @param response the gateway response
     * @param upstreamHeaders the headers of the upstream, they are changed
     */
    public static void replaceAnyOrigin(final ServerWebExchange exchange, final ServerHttpResponse response,
                                        final HttpHeaders upstreamHeaders) {
        override(upstreamHeaders, replacement(exchange, response, upstreamHeaders.get(HttpHeaders.ACCESS_CONTROL_ALLOW_ORIGIN)));
    }

    static void override(final HttpHeaders target, final HttpHeaders gatewayCors) {
        if (Objects.nonNull(gatewayCors)) {
            // the credentials of the upstream belong to the wildcard, a browser never accepts the two together
            target.remove(HttpHeaders.ACCESS_CONTROL_ALLOW_CREDENTIALS);
            gatewayCors.forEach((name, values) -> target.put(name, new ArrayList<>(values)));
        }
    }

    private static HttpHeaders snapshot(final ServerWebExchange exchange, final ServerHttpResponse response) {
        final Object cached = exchange.getAttribute(ATTRIBUTE);
        if (cached instanceof HttpHeaders) {
            return (HttpHeaders) cached;
        }
        final HttpHeaders snapshot = new HttpHeaders();
        final HttpHeaders headers = response.getHeaders();
        if (Objects.nonNull(headers.getFirst(HttpHeaders.ACCESS_CONTROL_ALLOW_ORIGIN))) {
            CORS_HEADERS.stream().filter(headers::containsHeader).forEach(name -> snapshot.put(name, new ArrayList<>(headers.get(name))));
        }
        // an empty snapshot is kept too, or a retry would take the origin of the previous upstream for the one of the gateway
        final Map<String, Object> attributes = exchange.getAttributes();
        if (Objects.nonNull(attributes)) {
            attributes.put(ATTRIBUTE, snapshot);
        }
        return snapshot;
    }
}
