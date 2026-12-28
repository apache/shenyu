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

import org.apache.commons.collections4.CollectionUtils;
import org.springframework.http.HttpHeaders;
import org.springframework.http.server.reactive.ServerHttpResponse;
import org.springframework.web.server.ServerWebExchange;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;

/**
 * Preserves gateway-authored {@code Set-Cookie} response headers (such as Divide sticky
 * session affinity cookies) idempotently across upstream response copies, retries, and
 * response writers.
 */
public final class GatewayResponseCookies {

    private static final String ATTRIBUTE = GatewayResponseCookies.class.getName();

    private GatewayResponseCookies() {
    }

    /**
     * Captures and returns the immutable snapshot of gateway-authored {@code Set-Cookie}
     * values present on the response before the first upstream copy on this exchange.
     *
     * @param exchange the current exchange
     * @param response the gateway response
     * @return immutable list of gateway-authored {@code Set-Cookie} values
     */
    @SuppressWarnings("unchecked")
    public static List<String> snapshot(final ServerWebExchange exchange, final ServerHttpResponse response) {
        final Object cached = exchange.getAttribute(ATTRIBUTE);
        if (cached instanceof List<?>) {
            return (List<String>) cached;
        }
        final List<String> current = response.getHeaders().get(HttpHeaders.SET_COOKIE);
        final List<String> snapshot = CollectionUtils.isEmpty(current)
                ? Collections.emptyList()
                : List.copyOf(current);
        final Map<String, Object> attributes = exchange.getAttributes();
        if (Objects.nonNull(attributes)) {
            attributes.put(ATTRIBUTE, snapshot);
        }
        return snapshot;
    }

    /**
     * Copies upstream response headers onto the gateway response. Non-cookie headers retain
     * replace semantics, while {@code Set-Cookie} is rebuilt idempotently from the cached
     * gateway snapshot followed by the current attempt's upstream {@code Set-Cookie} values.
     * The CORS headers of the gateway replace the ones that come with a wildcard origin, see {@link GatewayCorsHeaders}.
     *
     * @param exchange the current exchange
     * @param response the gateway response
     * @param upstreamHeaders the upstream response headers for the current attempt
     */
    public static void copyResponseHeaders(final ServerWebExchange exchange,
                                           final ServerHttpResponse response,
                                           final HttpHeaders upstreamHeaders) {
        final List<String> gatewayCookies = snapshot(exchange, response);
        final HttpHeaders responseHeaders = response.getHeaders();
        final List<String> upstreamCookies = upstreamHeaders.get(HttpHeaders.SET_COOKIE);
        final HttpHeaders gatewayCors = GatewayCorsHeaders.replacement(exchange, response,
                upstreamHeaders.get(HttpHeaders.ACCESS_CONTROL_ALLOW_ORIGIN));
        responseHeaders.putAll(upstreamHeaders);
        GatewayCorsHeaders.override(responseHeaders, gatewayCors);
        if (gatewayCookies.isEmpty()) {
            if (CollectionUtils.isEmpty(upstreamCookies)) {
                responseHeaders.remove(HttpHeaders.SET_COOKIE);
            }
            return;
        }
        if (CollectionUtils.isEmpty(upstreamCookies)) {
            responseHeaders.put(HttpHeaders.SET_COOKIE, new ArrayList<>(gatewayCookies));
            return;
        }
        final List<String> merged = new ArrayList<>(gatewayCookies.size() + upstreamCookies.size());
        merged.addAll(gatewayCookies);
        merged.addAll(upstreamCookies);
        responseHeaders.put(HttpHeaders.SET_COOKIE, merged);
    }
}
