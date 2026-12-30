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

package org.apache.shenyu.plugin.api;

import org.apache.commons.lang3.ArrayUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.utils.TraceIdUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.util.Collections;
import java.util.Objects;
import java.util.Set;

/**
 * the shenyu plugin interface.
 */
public interface ShenyuPlugin {

    Logger LOG = LoggerFactory.getLogger(ShenyuPlugin.class);

    /**
     * Process the Web request and (optionally) delegate to the next
     * {@code WebFilter} through the given {@link ShenyuPluginChain}.
     *
     * @param exchange the current server exchange
     * @param chain    provides a way to delegate to the next filter
     * @return {@code Mono<Void>} to indicate when request processing is complete
     */
    Mono<Void> execute(ServerWebExchange exchange, ShenyuPluginChain chain);

    /**
     * return plugin order .
     * This attribute To determine the plugin execution order in the same type plugin.
     *
     * @return int order
     */
    int getOrder();

    /**
     * Update the dynamically computed order of this plugin.
     *
     * <p>Only plugins whose order is driven by {@code sortAfter}/{@code sortBefore} anchors
     * need to override this method and store the supplied order in a volatile field returned
     * by {@link #getOrder()}. The default implementation is a no-op for plugins with a
     * static order.</p>
     *
     * @param newOrder the effective order computed from the current anchor constraints
     * @return the previous order, or -1 when this plugin does not support dynamic order
     */
    default int setOrder(final int newOrder) {
        return -1;
    }

    /**
     * Plugin names this plugin should be ordered after.
     *
     * <p>Used for plugins without admin {@code PluginData} (such as {@code global} and other
     * classpath-only or dynamically loaded plugins). When admin {@code PluginData} exists,
     * its {@code sortAfter} field is authoritative and this declaration is ignored.</p>
     *
     * @return target plugin names to sort after
     */
    default Set<String> sortAfter() {
        return Collections.emptySet();
    }

    /**
     * Plugin names this plugin should be ordered before.
     *
     * <p>Used for plugins without admin {@code PluginData} (such as {@code global} and other
     * classpath-only or dynamically loaded plugins). When admin {@code PluginData} exists,
     * its {@code sortBefore} field is authoritative and this declaration is ignored.</p>
     *
     * @return target plugin names to sort before
     */
    default Set<String> sortBefore() {
        return Collections.emptySet();
    }

    /**
     * acquire plugin name.
     * this is plugin name define you must Provide the right name.
     * if you impl AbstractShenyuPlugin this attribute not use.
     *
     * @return plugin name.
     */
    default String named() {
        return "";
    }

    /**
     * plugin is executed.
     * if return true this plugin can not execute.
     *
     * @param exchange the current server exchange
     * @return default false.
     */
    default boolean skip(ServerWebExchange exchange) {
        return false;
    }

    /**
     * plugin is executed.
     * if return true this plugin can not execute.
     *
     * <p>the same for:
     * <pre>
     * <code>Objects.equals(rpcType, typeA.getName())
     * || Objects.equals(rpcType, typeB.getName())
     * || Objects.equals(rpcType, type...getName())
     * </code>
     * </pre>
     *
     * @param exchange the current server exchange
     * @param rpcTypes the skip rpc type list
     * @return current rpcType == someone rpcType
     */
    default boolean skip(ServerWebExchange exchange, RpcTypeEnum... rpcTypes) {
        if (ArrayUtils.isEmpty(rpcTypes)) {
            return false;
        }
        ShenyuContext shenyuContext = exchange.getAttribute(Constants.CONTEXT);
        Objects.requireNonNull(shenyuContext);
        // plain loop: this runs for several plugins on every request (#8424)
        for (RpcTypeEnum rpcType : rpcTypes) {
            if (Objects.equals(shenyuContext.getRpcType(), rpcType.getName())) {
                return true;
            }
        }
        return false;
    }

    /**
     * the plugin execute skip except some rpc types.
     * if return true this plugin can not execute.
     *
     * <p>the same for:
     * <pre>
     * <code>!Objects.equals(rpcType, typeA.getName())
     * &amp;&amp; !Objects.equals(rpcType, typeB.getName())
     * &amp;&amp; !Objects.equals(rpcType, type...getName())
     * </code>
     * </pre>
     *
     * @param exchange the current server exchange
     * @param exceptRpcTypes the except rpc type list
     * @return current rpcType != someone exceptRpcType
     */
    default boolean skipExcept(ServerWebExchange exchange, RpcTypeEnum... exceptRpcTypes) {
        return !skip(exchange, exceptRpcTypes);
    }

    /**
     * Skip the non http call.
     * if return true this plugin can not execute.
     *
     * @param exchange the current server exchange
     * @return http/spring cloud return true, others false.
     */
    default boolean skipExceptHttpLike(ServerWebExchange exchange) {
        return !skip(exchange, RpcTypeEnum.HTTP, RpcTypeEnum.SPRING_CLOUD, RpcTypeEnum.AI);
    }

    /**
     * Plugin before operation.
     *
     * <p>The gateway invokes this immediately before calling {@link #execute}, during chain
     * subscription. Together with {@link #after}, it brackets construction of the plugin's
     * publisher, not its asynchronous completion.</p>
     *
     * @param exchange context
     */
    default void before(ServerWebExchange exchange) {
        exchange.getAttributes().put(Constants.PLUGIN_START_TIME + named(), System.currentTimeMillis());
    }

    /**
     * Plugin after operation.
     *
     * <p>The gateway invokes this when {@link #execute} returns or throws, before subscribing
     * to the returned publisher. These construction-time semantics are retained for compatibility
     * with plugin overrides, including WASM callbacks. The gateway chain timing separately measures
     * the entire subscription through its terminal signal.</p>
     *
     * @param exchange context
     */
    default void after(ServerWebExchange exchange) {
        long currentTimeMillis = System.currentTimeMillis();
        String startTimeKey = Constants.PLUGIN_START_TIME + named();
        long startTime = (long) exchange.getAttributes().get(startTimeKey);
        LOG.debug("shenyu traceId:{}, plugin named:{}, cost:{}", TraceIdUtils.traceId(exchange), named(), currentTimeMillis - startTime);
        exchange.getAttributes().remove(startTimeKey);
    }
}

