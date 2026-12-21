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

import com.github.benmanes.caffeine.cache.Cache;
import com.github.benmanes.caffeine.cache.Caffeine;
import org.apache.shenyu.common.constant.Constants;
import org.springframework.http.server.PathContainer;
import org.springframework.util.AntPathMatcher;
import org.springframework.web.server.ServerWebExchange;
import org.springframework.web.util.pattern.PathPattern;
import org.springframework.web.util.pattern.PathPatternParser;

import java.util.Objects;

/**
 * The type Path match utils.
 */
public class PathMatchUtils {

    private static final AntPathMatcher COMPARATOR_MATCHER = new AntPathMatcher();

    private static final String PARSED_PATH_ATTRIBUTE = PathMatchUtils.class.getName() + ".parsedPath";

    private static final Cache<String, AntPathMatcher> MATCHER_CACHE = Caffeine.newBuilder()
            .maximumSize(Constants.CACHE_MAX_COUNT)
            .build();

    private static final Cache<String, PathPattern> PATH_PATTERN_CACHE = Caffeine.newBuilder()
            .maximumSize(Constants.CACHE_MAX_COUNT)
            .build();
    
    /**
     * Replace literal URL placeholders with their actual values.
     *
     * @param path the total path
     * @param target the literal text to replace
     * @param replacement the replacement content
     * @return the string
     */
    public static String replaceAll(final String path, final String target, final String replacement) {
        return path.replace(target, replacement);
    }
    
    /**
     * Match boolean.
     *
     * @param matchUrls the path pattern
     * @param realPath the real path
     * @return the boolean
     */
    public static boolean match(final String matchUrls, final String realPath) {
        AntPathMatcher matcher = MATCHER_CACHE.get(matchUrls, key -> {
            AntPathMatcher result = new AntPathMatcher();
            result.setCachePatterns(true);
            return result;
        });
        return matcher.match(matchUrls, realPath);
    }

    /**
     * Compare two path patterns for a concrete path.
     *
     * @param left the left path pattern
     * @param right the right path pattern
     * @param realPath the concrete path
     * @return a negative value when left is more specific
     */
    public static int compare(final String left, final String right, final String realPath) {
        return COMPARATOR_MATCHER.getPatternComparator(realPath).compare(left, right);
    }
    
    /**
     * Path pattern boolean.
     *
     * @param pathPattern the path pattern
     * @param realPath the real path
     * @return the boolean
     */
    public static boolean pathPattern(final String pathPattern, final String realPath) {
        return pathPattern(pathPattern, realPath, null);
    }

    /**
     * Match the current effective raw path. Reuse the request path when its value matches.
     * The exchange keeps only the most recent alternative path, so a different rewrite replaces it.
     *
     * @param pathPattern the path pattern
     * @param realPath the effective raw path
     * @param exchange current exchange, or null for string-only callers
     * @return whether the path matches
     */
    public static boolean pathPattern(final String pathPattern, final String realPath, final ServerWebExchange exchange) {
        PathPattern pattern = PATH_PATTERN_CACHE.get(pathPattern, PathPatternParser.defaultInstance::parse);
        return pattern.matches(parsedPath(realPath, exchange));
    }

    private static PathContainer parsedPath(final String realPath, final ServerWebExchange exchange) {
        if (Objects.isNull(exchange)) {
            return PathContainer.parsePath(realPath);
        }
        final PathContainer requestPath = exchange.getRequest().getPath();
        if (Objects.nonNull(requestPath) && realPath.equals(requestPath.value())) {
            return requestPath;
        }
        // A later plugin can rewrite the URI again. Keep just one value and check it on every lookup.
        final PathContainer cached = exchange.getAttribute(PARSED_PATH_ATTRIBUTE);
        if (Objects.nonNull(cached) && realPath.equals(cached.value())) {
            return cached;
        }
        final PathContainer parsed = PathContainer.parsePath(realPath);
        exchange.getAttributes().put(PARSED_PATH_ATTRIBUTE, parsed);
        return parsed;
    }
}
