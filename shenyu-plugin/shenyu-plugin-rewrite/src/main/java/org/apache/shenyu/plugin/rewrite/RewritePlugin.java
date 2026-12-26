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

package org.apache.shenyu.plugin.rewrite;

import com.google.re2j.Matcher;
import com.google.re2j.Pattern;
import com.google.re2j.PatternSyntaxException;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.RewriteHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.common.utils.RewriteHandleUtils;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
import org.apache.shenyu.plugin.base.PreparedRewriteRevision;
import org.apache.shenyu.plugin.base.cache.MetaDataCache;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.base.utils.PathMatchUtils;
import org.apache.shenyu.plugin.rewrite.handler.RewritePluginDataHandler;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.ThreadLocalRandom;

/**
 * Rewrite Plugin.
 */
public class RewritePlugin extends AbstractShenyuPlugin {

    private static final int FULL_PERCENTAGE = 100;

    private static final Logger LOG = LoggerFactory.getLogger(RewritePlugin.class);
    
    @Override
    protected String getRawPath(final ServerWebExchange exchange) {
        String rewriteContextPath = exchange.getAttribute(Constants.REWRITE_CONTEXT_PATH);
        if (StringUtils.isBlank(rewriteContextPath)) {
            return super.getRawPath(exchange);
        }
        // match the new selector/rule of RewritePlugin
        ShenyuContext shenyuContext = exchange.getAttribute(Constants.CONTEXT);
        Objects.requireNonNull(shenyuContext);
        return rewriteContextPath + shenyuContext.getRealUrl();
    }
    
    @Override
    public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
        return Mono.deferContextual(context -> {
            PreparedRewriteRevision revision = context.getOrDefault(PreparedRewriteRevision.class, null);
            return Objects.isNull(revision) ? super.execute(exchange, chain) : executeRevision(exchange, chain, revision);
        });
    }

    @Override
    protected Mono<Void> doExecute(final ServerWebExchange exchange, final ShenyuPluginChain chain, final SelectorData selector, final RuleData rule) {
        return Mono.deferContextual(context -> {
            PreparedRewriteRevision view = context.getOrDefault(PreparedRewriteRevision.class, null);
            RewriteHandle handle = Objects.isNull(view) ? RewritePluginDataHandler.CACHED_HANDLE.get().obtainHandle(CacheKeyUtils.INST.getKey(rule)) : view.handle(rule.getId());
            return rewrite(exchange, chain, rule, handle);
        });
    }

    private Mono<Void> rewrite(final ServerWebExchange exchange, final ShenyuPluginChain chain, final RuleData rule, final RewriteHandle rewriteHandle) {
        if (Objects.isNull(rewriteHandle)) {
            LOG.error("uri rewrite rule can not configuration：{}", rule.getHandle());
            return chain.execute(exchange);
        }
        String rewriteUri = this.getRawPath(exchange);
        // the default percentage compatible with older versions is 100
        final Integer percentage = Optional.ofNullable(rewriteHandle.getPercentage()).orElse(FULL_PERCENTAGE);
        if (StringUtils.isNoneBlank(rewriteHandle.getRegex(), rewriteHandle.getReplace())
                && ThreadLocalRandom.current().nextInt(FULL_PERCENTAGE) < percentage) {
            try {
                final String regex = rewriteHandle.getRegex();
                final String replacement = rewriteHandle.getReplace();
                final int placeholderStart = RewriteHandleUtils.pathPlaceholderStart(regex, replacement);
                if (placeholderStart >= 0) {
                    rewriteUri = PathMatchUtils.replaceAll(replacement, regex.substring(placeholderStart), rewriteUri.substring(placeholderStart));
                } else if (placeholderStart == RewriteHandleUtils.GUARDED_REGEX) {
                    // A named replacement that used to enter placeholder mode must not overwrite the upstream path on a miss.
                    final Matcher matcher = Pattern.compile(regex).matcher(rewriteUri);
                    rewriteUri = matcher.find() ? matcher.replaceAll(replacement) : null;
                } else {
                    // re2j keeps the match linear in the request path, a backtracking engine can stall the event loop here.
                    rewriteUri = Pattern.compile(regex).matcher(rewriteUri).replaceAll(replacement);
                }
            } catch (IllegalArgumentException | IndexOutOfBoundsException | PatternSyntaxException ex) {
                // an unusable rule must not break the request, skip the rewrite and keep the original uri.
                LOG.error("failed to rewrite the uri [{}] with rule [{}], regex: {}, replace: {}",
                        rewriteUri, rule.getId(), rewriteHandle.getRegex(), rewriteHandle.getReplace(), ex);
                return chain.execute(exchange);
            }
            if (Objects.isNull(rewriteUri)) {
                return chain.execute(exchange);
            }
            if (Boolean.TRUE.equals(rewriteHandle.getRewriteMetaData())) {
                rewriteMetadata(exchange, rewriteUri);
            }
            exchange.getAttributes().put(Constants.REWRITE_URI, rewriteUri);
        }
        return chain.execute(exchange);
    }

    private void rewriteMetadata(final ServerWebExchange exchange, final String rewriteUri) {
        // An absent context path contributes an empty prefix to the metadata lookup key.
        String contextPath = StringUtils.defaultString(Optional.ofNullable((String) exchange.getAttribute(Constants.REWRITE_CONTEXT_PATH))
                .orElseGet(() -> exchange.getAttribute(Constants.CONTEXT_PATH)));
        MetaData metadata = MetaDataCache.getInstance().obtain(contextPath + rewriteUri);
        Map<String, Object> attributes = exchange.getAttributes();
        Optional.ofNullable(exchange.getAttribute(Constants.META_DATA))
                .ifPresent(previous -> attributes.put(Constants.OLD_CONTEXT_PATH_META_DATA, previous));
        if (Objects.nonNull(metadata)) {
            attributes.put(Constants.META_DATA, metadata);
        }
        ShenyuContext context = Objects.requireNonNull(exchange.getAttribute(Constants.CONTEXT));
        context.setRpcType(Objects.nonNull(metadata) && Boolean.TRUE.equals(metadata.getEnabled()) ? metadata.getRpcType() : RpcTypeEnum.HTTP.getName());
    }

    @Override
    public String named() {
        return PluginEnum.REWRITE.getName();
    }

    @Override
    public int getOrder() {
        return PluginEnum.REWRITE.getCode();
    }
}
