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

import java.util.List;
import java.util.Map;
import java.util.Objects;

/**
 * Keeps the origin that the gateway selected for a cross-origin request when the upstream answers with
 * {@code Access-Control-Allow-Origin: *}, which a browser rejects as soon as the request has credentials.
 */
public final class GatewayCorsHeaders {

    private static final String ATTRIBUTE = GatewayCorsHeaders.class.getName();

    private static final String ANY_ORIGIN = "*";

    private GatewayCorsHeaders() {
    }

    /**
     * Finds the CORS headers of the gateway that take the place of the ones of the upstream. The first call on an
     * exchange has to be made before the headers of the upstream are copied to the response.
     *
     * @param exchange the current exchange
     * @param response the gateway response
     * @param upstreamOrigins the {@code Access-Control-Allow-Origin} values of the upstream, may be null
     * @return the origin and the credentials of the gateway, or null if the headers of the upstream are to be used
     */
    public static HttpHeaders replacement(final ServerWebExchange exchange, final ServerHttpResponse response,
                                          final List<String> upstreamOrigins) {
        final HttpHeaders gateway = snapshot(exchange, response);
        return gateway.isEmpty() || Objects.isNull(upstreamOrigins) || !upstreamOrigins.contains(ANY_ORIGIN) ? null : gateway;
    }

    /**
     * Replaces the wildcard origin in the headers of the upstream with the origin and the credentials of the gateway.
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
            target.putAll(gatewayCors);
        }
    }

    private static HttpHeaders snapshot(final ServerWebExchange exchange, final ServerHttpResponse response) {
        final Object cached = exchange.getAttribute(ATTRIBUTE);
        if (cached instanceof HttpHeaders) {
            return (HttpHeaders) cached;
        }
        final HttpHeaders snapshot = new HttpHeaders();
        final String origin = response.getHeaders().getFirst(HttpHeaders.ACCESS_CONTROL_ALLOW_ORIGIN);
        if (Objects.nonNull(origin)) {
            snapshot.set(HttpHeaders.ACCESS_CONTROL_ALLOW_ORIGIN, origin);
            final String credentials = response.getHeaders().getFirst(HttpHeaders.ACCESS_CONTROL_ALLOW_CREDENTIALS);
            if (Objects.nonNull(credentials)) {
                snapshot.set(HttpHeaders.ACCESS_CONTROL_ALLOW_CREDENTIALS, credentials);
            }
        }
        // an empty snapshot is kept too, or a retry would take the origin of the previous upstream for the one of the gateway
        final Map<String, Object> attributes = exchange.getAttributes();
        if (Objects.nonNull(attributes)) {
            attributes.put(ATTRIBUTE, snapshot);
        }
        return snapshot;
    }
}
