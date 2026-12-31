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
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.stream.Collectors;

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
        List<String> configuredPaths = CollectionUtils.isEmpty(paths)
                ? Arrays.asList("/actuator", "/health_check") : paths;
        this.paths = configuredPaths.stream()
                .filter(Objects::nonNull)
                .map(String::trim)
                .filter(path -> !path.isEmpty())
                .map(HealthFilter::normalizePath)
                .collect(Collectors.toSet());
    }
    
    @Override
    protected Mono<Boolean> doMatcher(final ServerWebExchange exchange, final WebFilterChain chain) {
        return Mono.just(matchesPath(exchange.getRequest().getURI().getRawPath()));
    }

    private boolean matchesPath(final String rawPath) {
        if (paths.contains(PATH_SEPARATOR) || paths.contains(rawPath)) {
            return true;
        }
        // Only "/" separates segments here; matrix parameters (";") do not match a configured path.
        return paths.stream().anyMatch(path -> rawPath.startsWith(path + PATH_SEPARATOR));
    }

    private static String normalizePath(final String path) {
        String normalized = path;
        while (normalized.length() > 1 && normalized.endsWith(PATH_SEPARATOR)) {
            normalized = normalized.substring(0, normalized.length() - 1);
        }
        return normalized;
    }
    
    @Override
    protected Mono<Void> doFilter(final ServerWebExchange exchange) {
        return dispatcherHandler.handle(exchange);
    }
}
