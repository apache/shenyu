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

package org.apache.shenyu.plugin.api.utils;

import org.springframework.http.HttpHeaders;
import org.springframework.web.server.ServerWebExchange;

import java.util.Objects;

/** Keeps the gateway's response headers across the handoff from a timed route to its upstream. */
public final class HttpRouteResponseHeaders {

    public static final String ATTRIBUTE = HttpRouteResponseHeaders.class.getName();

    private final boolean admissionOwned;

    private HttpHeaders original;

    private boolean timedOut;

    /**
     * Create a route- or budget-scoped response-header guard.
     */
    public HttpRouteResponseHeaders() {
        this(false);
    }

    private HttpRouteResponseHeaders(final boolean admissionOwned) {
        this.admissionOwned = admissionOwned;
    }

    /**
     * Create a response-header guard owned by an admission-level boundary (such as gateway drain)
     * that downstream route plugins must preserve for the full request lifetime.
     *
     * @return admission-owned response-header guard
     */
    public static HttpRouteResponseHeaders forAdmission() {
        return new HttpRouteResponseHeaders(true);
    }

    /**
     * Return whether the current exchange already carries an admission-owned response-header guard.
     *
     * @param exchange current exchange
     * @return {@code true} if an admission-level boundary owns {@link #ATTRIBUTE}
     */
    public static boolean isAdmissionOwned(final ServerWebExchange exchange) {
        HttpRouteResponseHeaders state = exchange.getAttribute(ATTRIBUTE);
        return Objects.nonNull(state) && state.admissionOwned;
    }

    /**
     * Apply upstream response metadata, saving the gateway headers before the first update.
     * @param exchange current exchange
     * @param update header and status changes from the upstream
     */
    public static void apply(final ServerWebExchange exchange, final Runnable update) {
        apply(exchange, null, update);
    }

    /**
     * Apply upstream response metadata using a retained guard when present so late callbacks
     * cannot bypass timeout protection after exchange attribute cleanup.
     *
     * @param exchange current exchange
     * @param retainedGuard guard captured before sending the upstream request, or {@code null}
     * @param update header, status, and metadata changes from the upstream
     * @return {@code true} if {@code update} was applied, {@code false} if already timed out
     */
    public static boolean apply(final ServerWebExchange exchange,
                                final HttpRouteResponseHeaders retainedGuard,
                                final Runnable update) {
        HttpRouteResponseHeaders state = Objects.nonNull(retainedGuard)
                ? retainedGuard : exchange.getAttribute(ATTRIBUTE);
        if (Objects.isNull(state)) {
            update.run();
            return true;
        }
        return state.apply(exchange.getResponse().getHeaders(), update);
    }

    private synchronized boolean apply(final HttpHeaders headers, final Runnable update) {
        if (timedOut) {
            return false;
        }
        if (Objects.isNull(original)) {
            original = new HttpHeaders();
            original.addAll(headers);
        }
        update.run();
        return true;
    }

    /**
     * Restore the uncommitted gateway headers and prevent late upstream callbacks from reapplying them.
     * @param exchange current exchange
     */
    public synchronized void restore(final ServerWebExchange exchange) {
        if (timedOut) {
            return;
        }
        timedOut = true;
        if (Objects.nonNull(original) && !exchange.getResponse().isCommitted()) {
            HttpHeaders headers = exchange.getResponse().getHeaders();
            headers.clear();
            headers.putAll(original);
        }
    }
}
