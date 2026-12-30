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

package org.apache.shenyu.plugin.cache.utils;

import org.apache.commons.codec.digest.DigestUtils;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.Singleton;
import org.apache.shenyu.plugin.cache.ICache;
import org.apache.shenyu.plugin.cache.cache.ResponseSingleFlight;
import org.apache.shenyu.plugin.cache.config.CacheConfig;
import org.springframework.web.server.ServerWebExchange;

import java.net.URI;
import java.time.Duration;
import java.util.Arrays;
import java.util.Objects;

/**
 * CacheUtils.
 */
public final class CacheUtils {

    private static final String DATA_KEY_VERSION = "v2";

    private static final String CONTENT_TYPEKEY_SUFFIX = "contentType";

    private static final String KEY_JOIN_RULE = "-";

    private CacheUtils() {
    }

    /**
     * The cache data key, including the method and complete raw request URI.
     *
     * @param exchange the exchange.
     * @return data key
     */
    public static String dataKey(final ServerWebExchange exchange) {
        URI uri = exchange.getRequest().getURI();
        return DigestUtils.md5Hex(String.join(KEY_JOIN_RULE, DATA_KEY_VERSION, exchange.getRequest().getMethod().name(), uri.toASCIIString()));
    }

    /**
     * the cache data content type key.
     *
     * @param exchange the exchange
     * @return the content type key
     */
    public static String contentTypeKey(final ServerWebExchange exchange) {
        return String.join(KEY_JOIN_RULE, dataKey(exchange), CONTENT_TYPEKEY_SUFFIX);
    }

    /**
     * How long a request waits for the cache backend before it calls the upstream.
     *
     * @return the configured read timeout, or the default without a plugin configuration
     */
    public static Duration getReadTimeout() {
        CacheConfig config = Singleton.INST.get(CacheConfig.class);
        return Duration.ofMillis(Objects.isNull(config) ? CacheConfig.DEFAULT_READ_TIMEOUT_MILLIS : config.getReadTimeoutMillis());
    }

    /**
     * The versioned key for a complete cached HTTP response.
     *
     * @param exchange the exchange
     * @param selectorId the matched selector
     * @param ruleId the matched rule
     * @return response key
     */
    public static String responseKey(final ServerWebExchange exchange, final String selectorId, final String ruleId) {
        String identity = GsonUtils.getInstance().toJson(Arrays.asList(dataKey(exchange), selectorId, ruleId));
        return String.join(KEY_JOIN_RULE, DigestUtils.md5Hex(identity), "response-v1");
    }

    /**
     * get the cache.
     *
     * @return cache
     */
    public static ICache getCache() {
        return Singleton.INST.get(ICache.class);
    }

    /**
     * get the miss coordinator of this gateway.
     *
     * @return the coordinator, never null
     */
    public static ResponseSingleFlight getSingleFlight() {
        ResponseSingleFlight singleFlight = Singleton.INST.get(ResponseSingleFlight.class);
        return Objects.isNull(singleFlight) ? ResponseSingleFlight.disabled() : singleFlight;
    }
}
