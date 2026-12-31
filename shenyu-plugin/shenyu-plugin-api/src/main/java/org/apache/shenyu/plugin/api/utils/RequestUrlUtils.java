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

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.convert.rule.RedirectHandle;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.springframework.web.server.ServerWebExchange;
import org.springframework.web.util.UriComponentsBuilder;

import java.net.URI;
import java.util.Objects;

/**
 * RequestUrlUtils.
 */
public final class RequestUrlUtils {

    private RequestUrlUtils() {
    }

    /**
     * Build the final request uri.
     *
     * @param exchange the exchange
     * @param domain   the domain
     * @return request uri
     */
    public static URI buildRequestUri(final ServerWebExchange exchange, final String domain) {
        String path = domain;
        final String rewriteUri = exchange.getAttribute(Constants.REWRITE_URI);
        if (StringUtils.isNoneBlank(rewriteUri)) {
            path = path + rewriteUri;
        } else {
            ShenyuContext shenyuContext = exchange.getAttribute(Constants.CONTEXT);
            Objects.requireNonNull(shenyuContext);
            String realUrl = shenyuContext.getRealUrl();
            if (StringUtils.isNoneBlank(realUrl)) {
                path = path + realUrl;
            }
        }
        URI uri = exchange.getRequest().getURI();
        if (Boolean.TRUE.equals(exchange.getAttribute(Constants.PRESERVE_RAW_QUERY))) {
            return appendRawQuery(path, uri.getRawQuery());
        }
        if (StringUtils.isNotEmpty(uri.getRawQuery()) && uri.getRawQuery().contains("%")
                || StringUtils.isNotEmpty(path) && path.contains("%")) {
            path = path + "?" + RequestQueryCodecUtil.getCodecQuery(exchange);
            return UriComponentsBuilder.fromUriString(path).build(true).toUri();
        } else {
            if (StringUtils.isNotEmpty(uri.getQuery())) {
                path = path + "?" + uri.getQuery();
            }
            Objects.requireNonNull(path);
            return UriComponentsBuilder.fromUriString(path).build(false).toUri();
        }
    }

    private static URI appendRawQuery(final String path, final String rawQuery) {
        // Encode the target path independently; the request's raw query is already encoded.
        final URI target = UriComponentsBuilder.fromUriString(path).build(path.contains("%")).toUri();
        if (Objects.isNull(rawQuery) || Objects.nonNull(target.getRawQuery())) {
            return target;
        }
        final String targetUri = target.toString();
        final int fragment = targetUri.indexOf('#');
        if (fragment < 0) {
            return URI.create(targetUri + "?" + rawQuery);
        }
        return URI.create(targetUri.substring(0, fragment) + "?" + rawQuery + targetUri.substring(fragment));
    }
    
    /**
     * Get the rewritten raw path.
     *
     * @param exchange the exchange
     * @return the rewritten raw path
     */
    public static String getRewrittenRawPath(final ServerWebExchange exchange) {
        RedirectHandle redirectHandle = (RedirectHandle) exchange.getAttributes().get(Constants.REDIRECT_HANDLE);
        if (Objects.nonNull(redirectHandle)) {
            String redirectUri = redirectHandle.getRedirectURI();
            if (StringUtils.isNotBlank(redirectUri) && redirectUri.startsWith(Constants.URI_ROOT_PATH_PREFIX)) {
                return redirectUri;
            }
        }
        // match the new selector/rule of RewritePlugin
        ShenyuContext shenyuContext = exchange.getAttribute(Constants.CONTEXT);
        if (Objects.nonNull(shenyuContext)) {
            final String rewriteUri = exchange.getAttribute(Constants.REWRITE_URI);
            final String rewriteContextPath = exchange.getAttribute(Constants.REWRITE_CONTEXT_PATH);
            if (StringUtils.isNotBlank(rewriteContextPath)) {
                return resolveContextPath(rewriteContextPath, rewriteUri, shenyuContext.getRealUrl());
            }
            final String contextPath = exchange.getAttribute(Constants.CONTEXT_PATH);
            if (StringUtils.isNotBlank(contextPath)) {
                return resolveContextPath(contextPath, rewriteUri, shenyuContext.getRealUrl());
            }
            if (StringUtils.isNotBlank(rewriteUri)) {
                return rewriteUri;
            }
        }
        return exchange.getRequest().getURI().getRawPath();
    }

    private static String resolveContextPath(final String contextPath, final String rewriteUri, final String realUrl) {
        if (StringUtils.isBlank(rewriteUri)) {
            return contextPath + realUrl;
        }
        // RewritePlugin runs its regex over the prefixed path, so the replacement may already
        // carry the context path; prefixing it again would duplicate the context path.
        return rewriteUri.equals(contextPath) || rewriteUri.startsWith(contextPath + Constants.PATH_SEPARATOR)
                ? rewriteUri : contextPath + rewriteUri;
    }

    /**
     * Checks whether the exchange has a rewritten raw path as resolved by
     * {@link #getRewrittenRawPath(ServerWebExchange)}. Returns {@code true} when the exchange context exists
     * and {@code REWRITE_URI} or {@code REWRITE_CONTEXT_PATH} is non-blank.
     *
     * @param exchange the exchange
     * @return {@code true} when a rewritten raw path is available
     */
    public static boolean hasRewrittenRawPath(final ServerWebExchange exchange) {
        if (Objects.isNull(exchange.getAttribute(Constants.CONTEXT))) {
            return false;
        }
        return StringUtils.isNotBlank(exchange.getAttribute(Constants.REWRITE_URI))
                || StringUtils.isNotBlank(exchange.getAttribute(Constants.REWRITE_CONTEXT_PATH));
    }

    /**
     * Whether the redirect plugin stashed a handle that redispatches a root path.
     *
     * @param exchange the current server exchange
     * @return true when a root-path redirect awaits redispatch
     */
    public static boolean hasRootRedirectUri(final ServerWebExchange exchange) {
        RedirectHandle redirectHandle = (RedirectHandle) exchange.getAttributes().get(Constants.REDIRECT_HANDLE);
        if (Objects.isNull(redirectHandle)) {
            return false;
        }
        String redirectUri = redirectHandle.getRedirectURI();
        return StringUtils.isNotBlank(redirectUri) && redirectUri.startsWith(Constants.URI_ROOT_PATH_PREFIX);
    }
}
