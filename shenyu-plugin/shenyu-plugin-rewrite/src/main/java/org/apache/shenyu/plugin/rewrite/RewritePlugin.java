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
                    final Pattern pattern = Pattern.compile(regex);
                    rewriteUri = pattern.matcher(rewriteUri).find()
                            ? replaceAll(pattern, rewriteUri, replacement)
                            : null;
                } else {
                    // re2j keeps the match linear in the request path, a backtracking engine can stall the event loop here.
                    rewriteUri = replaceAll(Pattern.compile(regex), rewriteUri, replacement);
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


    /**
     * Apply {@code replacement} like {@link Matcher#replaceAll(String)}, but treat an absent optional
     * named group as empty text instead of the literal {@code "null"} that RE2J inserts for <code>${name}</code>.
     * The replacement is expanded in a single pass with the same rules as RE2J's appendReplacement,
     * so removing an absent named reference never joins the neighbouring template text into a new
     * reference, and a backslash-escaped <code>${name}</code> stays literal.
     *
     * @param pattern compiled rewrite regex
     * @param input request path
     * @param replacement rewrite template
     * @return rewritten path
     */
    private static String replaceAll(final Pattern pattern, final String input, final String replacement) {
        final Matcher matcher = pattern.matcher(input);
        if (pattern.namedGroups().isEmpty() || !replacement.contains("${")) {
            return matcher.replaceAll(replacement);
        }
        final StringBuilder result = new StringBuilder();
        int copied = 0;
        boolean matched = false;
        while (matcher.find()) {
            matched = true;
            result.append(input, copied, matcher.start());
            appendExpandedReplacement(result, matcher, replacement);
            copied = matcher.end();
        }
        if (!matched) {
            return input;
        }
        result.append(input, copied, input.length());
        return result.toString();
    }

    /**
     * Expand one replacement template against the current match, following RE2J's
     * appendReplacement: a backslash quotes the next character, {@code $n} inserts a numbered
     * group and <code>${name}</code> inserts a named group. Unlike RE2J, an absent named group
     * contributes empty text instead of {@code "null"}; an absent numbered group is already empty.
     *
     * @param result rewritten output
     * @param matcher matcher positioned on the current match
     * @param replacement rewrite template
     */
    private static void appendExpandedReplacement(final StringBuilder result, final Matcher matcher,
                                                  final String replacement) {
        final int length = replacement.length();
        int literalStart = 0;
        int index = 0;
        while (index < length - 1) {
            final char current = replacement.charAt(index);
            if (current == '\\') {
                // Drop the backslash and copy the quoted character literally, as RE2J does.
                result.append(replacement, literalStart, index);
                literalStart = index + 1;
                index += 2;
            } else if (current == '$' && replacement.charAt(index + 1) >= '0' && replacement.charAt(index + 1) <= '9') {
                result.append(replacement, literalStart, index);
                final int last = appendNumberedGroup(result, matcher, replacement, index);
                literalStart = last + 1;
                index = last + 1;
            } else if (current == '$' && replacement.charAt(index + 1) == '{') {
                result.append(replacement, literalStart, index);
                final int last = appendNamedGroup(result, matcher, replacement, index);
                literalStart = last + 1;
                index = last + 1;
            } else {
                index++;
            }
        }
        result.append(replacement, literalStart, length);
    }

    /**
     * Expand a {@code $n} reference, reading as many digits as still name an existing group.
     *
     * @param result rewritten output
     * @param matcher matcher positioned on the current match
     * @param replacement rewrite template
     * @param dollar index of the dollar sign
     * @return index of the last character of the consumed reference
     */
    private static int appendNumberedGroup(final StringBuilder result, final Matcher matcher,
                                           final String replacement, final int dollar) {
        final int groupCount = matcher.groupCount();
        int group = replacement.charAt(dollar + 1) - '0';
        int index = dollar + 2;
        while (index < replacement.length()) {
            final char digit = replacement.charAt(index);
            if (digit < '0' || digit > '9' || group * 10 + digit - '0' > groupCount) {
                break;
            }
            group = group * 10 + digit - '0';
            index++;
        }
        if (group > groupCount) {
            throw new IndexOutOfBoundsException("n > number of groups: " + group);
        }
        final String value = matcher.group(group);
        if (Objects.nonNull(value)) {
            result.append(value);
        }
        return index - 1;
    }

    /**
     * Expand a <code>${name}</code> reference; an absent group contributes empty text.
     *
     * @param result rewritten output
     * @param matcher matcher positioned on the current match
     * @param replacement rewrite template
     * @param dollar index of the dollar sign
     * @return index of the closing brace
     */
    private static int appendNamedGroup(final StringBuilder result, final Matcher matcher,
                                        final String replacement, final int dollar) {
        int end = dollar + 2;
        while (end < replacement.length() && replacement.charAt(end) != '}' && replacement.charAt(end) != ' ') {
            end++;
        }
        if (end == replacement.length() || replacement.charAt(end) != '}') {
            throw new IllegalArgumentException("named capture group is missing trailing '}'");
        }
        final String value = matcher.group(replacement.substring(dollar + 2, end));
        if (Objects.nonNull(value)) {
            result.append(value);
        }
        return end;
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
