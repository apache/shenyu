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

package org.apache.shenyu.plugin.redirect;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.convert.rule.RedirectHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.UriUtils;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.springframework.http.server.reactive.ServerHttpRequest;
import org.springframework.web.reactive.DispatcherHandler;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.util.Objects;
import java.util.Set;

/**
 * Redirect Dispatcher Plugin.
 * Handles redirects to a local root path by redispatching the mutated request after {@link RedirectPlugin}.
 */
public class RedirectDispatcherPlugin implements ShenyuPlugin {

    private final DispatcherHandler dispatcherHandler;

    private volatile int order = PluginEnum.REDIRECT_DISPATCHER.getCode();

    /**
     * Create the redirect dispatcher plugin.
     *
     * @param dispatcherHandler the handler that dispatches the mutated request
     */
    public RedirectDispatcherPlugin(final DispatcherHandler dispatcherHandler) {
        this.dispatcherHandler = dispatcherHandler;
    }

    @Override
    public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
        // consume the handle so a later dispatcher pass does not dispatch the same request again.
        RedirectHandle redirectHandle = (RedirectHandle) exchange.getAttributes().remove(Constants.REDIRECT_HANDLE);
        if (Objects.isNull(redirectHandle)) {
            return chain.execute(exchange);
        }
        String redirectUri = redirectHandle.getRedirectURI();
        if (StringUtils.isBlank(redirectUri) || !redirectUri.startsWith(Constants.URI_ROOT_PATH_PREFIX)) {
            return chain.execute(exchange);
        }
        ServerHttpRequest request = exchange.getRequest().mutate()
                .uri(Objects.requireNonNull(UriUtils.createUri(redirectUri))).build();
        ServerWebExchange mutated = exchange.mutate().request(request).build();
        return dispatcherHandler.handle(mutated);
    }

    @Override
    public Set<String> sortAfter() {
        return Set.of(PluginEnum.REDIRECT.getName());
    }

    @Override
    public Set<String> sortBefore() {
        return Set.of(PluginEnum.REQUEST.getName(), PluginEnum.HYSTRIX.getName(), PluginEnum.SENTINEL.getName(),
                PluginEnum.GENERAL_CONTEXT.getName(), PluginEnum.DIVIDE.getName(), PluginEnum.SPRING_CLOUD.getName());
    }

    @Override
    public String named() {
        return PluginEnum.REDIRECT_DISPATCHER.getName();
    }

    @Override
    public int getOrder() {
        return order;
    }

    @Override
    public int setOrder(final int newOrder) {
        int previous = order;
        this.order = newOrder;
        return previous;
    }
}
