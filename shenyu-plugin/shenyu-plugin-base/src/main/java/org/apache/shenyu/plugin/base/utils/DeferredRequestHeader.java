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
import org.apache.commons.collections4.MapUtils;
import org.apache.shenyu.common.dto.convert.rule.RequestHandle;
import org.springframework.http.HttpHeaders;
import org.springframework.web.server.ServerWebExchange;

import java.util.List;
import java.util.Objects;

/**
 * Header modifications produced by the request plugin that are applied by the upstream HTTP
 * client instead of mutating the exchange before downstream route selection. The exchange
 * headers stay untouched for selector and rule condition matching; the HTTP client applies
 * the stored modification to its outgoing header copy.
 */
public final class DeferredRequestHeader {

    /**
     * Exchange attribute holding the deferred {@link RequestHandle.ShenyuRequestHeader}.
     */
    public static final String ATTRIBUTE = DeferredRequestHeader.class.getName();

    private DeferredRequestHeader() {
    }

    /**
     * Store the header modification on the exchange for the upstream HTTP client to apply.
     *
     * @param exchange the current exchange
     * @param header   the request plugin header handle, may be null
     */
    public static void defer(final ServerWebExchange exchange, final RequestHandle.ShenyuRequestHeader header) {
        if (Objects.nonNull(header)) {
            exchange.getAttributes().put(ATTRIBUTE, header);
        }
    }

    /**
     * Apply the deferred header modification, if any, to the outgoing upstream headers.
     *
     * @param exchange the current exchange
     * @param headers  the mutable outgoing request headers
     */
    public static void applyDeferred(final ServerWebExchange exchange, final HttpHeaders headers) {
        Object deferred = exchange.getAttribute(ATTRIBUTE);
        if (deferred instanceof RequestHandle.ShenyuRequestHeader) {
            apply((RequestHandle.ShenyuRequestHeader) deferred, headers);
        }
    }

    /**
     * Apply add, set, replace-key and remove operations in the same order as the request plugin.
     *
     * @param shenyuReqHeader the request plugin header handle, may be null
     * @param headers         the mutable request headers
     */
    public static void apply(final RequestHandle.ShenyuRequestHeader shenyuReqHeader, final HttpHeaders headers) {
        if (Objects.isNull(shenyuReqHeader)) {
            return;
        }
        if (MapUtils.isNotEmpty(shenyuReqHeader.getAddHeaders())) {
            shenyuReqHeader.getAddHeaders().forEach(headers::add);
        }
        if (MapUtils.isNotEmpty(shenyuReqHeader.getSetHeaders())) {
            shenyuReqHeader.getSetHeaders().forEach(headers::set);
        }
        if (MapUtils.isNotEmpty(shenyuReqHeader.getReplaceHeaderKeys())) {
            shenyuReqHeader.getReplaceHeaderKeys().forEach((oldKey, newKey) -> replaceHeaderKey(oldKey, newKey, headers));
        }
        if (CollectionUtils.isNotEmpty(shenyuReqHeader.getRemoveHeaderKeys())) {
            shenyuReqHeader.getRemoveHeaderKeys().forEach(headers::remove);
        }
    }

    private static void replaceHeaderKey(final String oldKey, final String newKey, final HttpHeaders headers) {
        List<String> values = headers.get(oldKey);
        if (Objects.nonNull(values) && !Objects.equals(oldKey, newKey)) {
            headers.remove(oldKey);
            headers.addAll(newKey, values);
        }
    }
}
