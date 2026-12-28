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

package org.apache.shenyu.web.filter;

import org.apache.commons.collections4.CollectionUtils;
import org.springframework.web.reactive.DispatcherHandler;
import org.springframework.web.server.ServerWebExchange;
import org.springframework.web.server.WebFilterChain;
import reactor.core.publisher.Mono;

import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Objects;
import java.util.Set;

/**
 * The type health filter.
 */
public final class HealthFilter extends AbstractWebFilter {

    private static final String PATH_SEPARATOR = "/";

    private final DispatcherHandler dispatcherHandler;
    
    private final Set<String> paths;
    
    /**
     * Instantiates a new Health filter.
     *
     * @param dispatcherHandler the dispatcher handler
     * @param paths the paths
     */
    public HealthFilter(final DispatcherHandler dispatcherHandler, final List<String> paths) {
        this.dispatcherHandler = dispatcherHandler;
        if (CollectionUtils.isEmpty(paths)) {
            this.paths = new HashSet<>(Arrays.asList("/actuator", "/health_check"));
        } else {
            this.paths = new HashSet<>(paths); 
        }
    }
    
    @Override
    protected Mono<Boolean> doMatcher(final ServerWebExchange exchange, final WebFilterChain chain) {
        final String rawPath = exchange.getRequest().getURI().getRawPath();
        return Mono.just(paths.stream().anyMatch(path -> matchesPath(rawPath, path)));
    }

    private boolean matchesPath(final String rawPath, final String path) {
        if (Objects.isNull(path) || path.isEmpty()) {
            return false;
        }
        String prefix = path;
        while (prefix.length() > 1 && prefix.endsWith(PATH_SEPARATOR)) {
            prefix = prefix.substring(0, prefix.length() - 1);
        }
        if (PATH_SEPARATOR.equals(prefix)) {
            return rawPath.startsWith(prefix);
        }
        return rawPath.equals(prefix) || rawPath.startsWith(prefix + PATH_SEPARATOR);
    }
    
    @Override
    protected Mono<Void> doFilter(final ServerWebExchange exchange) {
        return dispatcherHandler.handle(exchange);
    }
}
