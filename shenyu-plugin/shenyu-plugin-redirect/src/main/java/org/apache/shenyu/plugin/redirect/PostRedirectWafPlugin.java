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

import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.utils.RequestUrlUtils;
import org.apache.shenyu.plugin.waf.AbstractWafPlugin;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.util.Set;

/**
 * Re-checks the request with the WAF plugin's selectors and rules after the redirect plugin
 * stashed a root-path redirect handle.
 * It runs before the redirect dispatcher redispatches the request, is not configured separately,
 * and reuses the WAF plugin's data, selectors and rules.
 */
public class PostRedirectWafPlugin extends AbstractWafPlugin {

    private volatile int order = PluginEnum.POST_REDIRECT_WAF.getCode();

    @Override
    public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
        // re-check WAF only when a root-path redirect awaits redispatch.
        return RequestUrlUtils.hasRootRedirectUri(exchange) ? super.execute(exchange, chain) : chain.execute(exchange);
    }

    @Override
    public Set<String> sortAfter() {
        return Set.of(PluginEnum.REDIRECT.getName());
    }

    @Override
    public Set<String> sortBefore() {
        return Set.of(PluginEnum.REDIRECT_DISPATCHER.getName(), PluginEnum.REQUEST.getName(), PluginEnum.HYSTRIX.getName(),
                PluginEnum.SENTINEL.getName(), PluginEnum.GENERAL_CONTEXT.getName(), PluginEnum.DIVIDE.getName(),
                PluginEnum.SPRING_CLOUD.getName());
    }

    @Override
    public String named() {
        return PluginEnum.POST_REDIRECT_WAF.getName();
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
