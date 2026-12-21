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

package org.apache.shenyu.web.handler;

import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.util.Objects;
import java.util.function.BiConsumer;

/**
 * Plugin lifecycle shared by the legacy cursor and graph continuation.
 *
 * @since 2.7.3
 */
public final class PluginInvocation {

    private PluginInvocation() {
    }

    /**
     * Invoke a plugin inside the execution path's subscription.
     *
     * @param plugin current plugin
     * @param exchange current exchange
     * @param continuation successor to use for both skipped and executing plugins
     * @return the plugin or successor publisher
     */
    public static Mono<Void> invoke(final ShenyuPlugin plugin, final ServerWebExchange exchange, final ShenyuPluginChain continuation) {
        return invoke(plugin, exchange, continuation, null);
    }

    static Mono<Void> invoke(final ShenyuPlugin plugin, final ServerWebExchange exchange, final ShenyuPluginChain continuation,
                             final BiConsumer<ShenyuPlugin, ServerWebExchange> prepare) {
        if (plugin.skip(exchange)) {
            return continuation.execute(exchange);
        }
        if (Objects.nonNull(prepare)) {
            prepare.accept(plugin, exchange);
        }
        try {
            plugin.before(exchange);
            return plugin.execute(exchange, continuation);
        } finally {
            // The hook closes publisher construction, even on synchronous failure.
            plugin.after(exchange);
        }
    }
}
