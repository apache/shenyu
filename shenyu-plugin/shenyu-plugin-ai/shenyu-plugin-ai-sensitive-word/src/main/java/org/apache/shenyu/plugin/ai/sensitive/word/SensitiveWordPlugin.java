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

package org.apache.shenyu.plugin.ai.sensitive.word;

import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.SensitiveWordHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.exception.ResponsiveException;
import org.apache.shenyu.plugin.api.utils.WebFluxResultUtils;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
import org.apache.shenyu.plugin.base.utils.AiPassthroughPolicy;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.base.utils.ServerWebExchangeUtils;
import org.apache.shenyu.plugin.ai.sensitive.word.ac.AhoCorasick;
import org.apache.shenyu.plugin.ai.sensitive.word.handler.SensitiveWordPluginDataHandler;
import org.apache.shenyu.plugin.ai.sensitive.word.handler.SensitiveWordPluginDataHandler.CachedDictionary;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.data.redis.core.ReactiveRedisTemplate;
import org.springframework.http.HttpStatus;
import org.springframework.http.codec.HttpMessageReader;
import org.springframework.http.server.reactive.ServerHttpRequest;
import org.springframework.http.server.reactive.ServerHttpRequestDecorator;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.scheduler.Schedulers;

import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.atomic.AtomicLong;

/**
 * The sensitive word plugin, it rejects the request when its body contains a word of the dictionary
 * configured for the matched rule.
 *
 * <p>The dictionary is the union of the words configured on the rule itself and the redis set the
 * rule points at, so a small list can be kept next to the rule and a large one outside of shenyu.
 * A loaded dictionary is reused for the refresh interval of the rule handle, see
 * {@link SensitiveWordHandle}.
 *
 * <p>A JSON body is scanned both as the raw text and as its decoded string values, so a word
 * written with JSON escapes is rejected like its literal spelling while the body is forwarded
 * unchanged. The decoded scan covers the model visible text of the OpenAI chat and responses
 * protocols, including multimodal text parts, tool definitions and function arguments, because all
 * of it is carried by string members; object member names and non string values are not inspected,
 * see {@link JsonTextValues}. A body that is not a JSON object or array, and a malformed JSON body,
 * keep the plain text scan of the raw bytes only.
 */
public class SensitiveWordPlugin extends AbstractShenyuPlugin {

    private static final Logger LOG = LoggerFactory.getLogger(SensitiveWordPlugin.class);

    /**
     * The error code returned to a client whose request was rejected. It follows the waf plugin,
     * which rejects with 403 as well.
     */
    private static final int SENSITIVE_WORD_CODE = HttpStatus.FORBIDDEN.value();

    /**
     * The message returned to a client whose request was rejected. It never contains the matched
     * words: echoing them back would confirm the dictionary to the caller and would re-emit
     * forbidden content into the caller side logs.
     */
    private static final String REJECT_MESSAGE = "Request rejected: sensitive content detected";

    private final List<HttpMessageReader<?>> readers;

    public SensitiveWordPlugin(final List<HttpMessageReader<?>> readers) {
        this.readers = readers;
    }

    @Override
    protected Mono<Void> doExecute(final ServerWebExchange exchange,
                                   final ShenyuPluginChain chain,
                                   final SelectorData selector,
                                   final RuleData rule) {
        SensitiveWordHandle handle = SensitiveWordPluginDataHandler.CACHED_HANDLE.get()
                .obtainHandle(CacheKeyUtils.INST.getKey(rule));
        if (Objects.isNull(handle)) {
            return chain.execute(exchange);
        }
        ReactiveRedisTemplate<String, String> redisTemplate = SensitiveWordPluginDataHandler.REDIS_TEMPLATES.get()
                .obtainHandle(SensitiveWordPluginDataHandler.PLUGIN_NAME);
        if (Objects.isNull(redisTemplate)) {
            // The scanner is unavailable before the first configuration sync: the failure policy of
            // the rule applies here as well, so a fail-closed rule never lets an uninspected request
            // through.
            if (handle.isFailClosed()) {
                LOG.warn("sensitive word plugin: the redis template is not initialized and failClosed is set,"
                        + " the request is rejected");
                return WebFluxResultUtils.failedResult(
                        new ResponsiveException(SENSITIVE_WORD_CODE, REJECT_MESSAGE, exchange));
            }
            LOG.warn("sensitive word plugin: the redis template is not initialized, the request is not scanned");
            return chain.execute(exchange);
        }
        // The declared size is checked before the body is buffered, so that an oversized body is
        // never collected in memory. A body whose size is not declared (a chunked request) is
        // checked again once it has been read, see check(...).
        long declaredSize = exchange.getRequest().getHeaders().getContentLength();
        if (isOversized(handle, declaredSize)) {
            return oversized(exchange, chain, handle, declaredSize);
        }
        AiPassthroughPolicy.markIncompatible(exchange);
        AtomicLong receivedBytes = new AtomicLong();
        ServerWebExchange countedExchange = exchange.mutate()
                .request(new ByteCountingRequest(exchange.getRequest(), receivedBytes))
                .build();
        return ServerWebExchangeUtils.rewriteRequestBody(countedExchange, readers,
                        body -> check(countedExchange, redisTemplate, handle, body, receivedBytes.get()))
                .flatMap(chain::execute)
                .onErrorResume(error -> {
                    if (error instanceof ResponsiveException) {
                        return WebFluxResultUtils.failedResult((ResponsiveException) error);
                    }
                    return Mono.error(error);
                });
    }

    private Mono<String> check(final ServerWebExchange exchange,
                               final ReactiveRedisTemplate<String, String> redisTemplate,
                               final SensitiveWordHandle handle,
                               final String body,
                               final long bodyBytes) {
        // The body size is the number of bytes received before any reader decodes the body, the same
        // unit as the declared Content-Length check, so the limit does not depend on the charset.
        if (isOversized(handle, bodyBytes)) {
            if (handle.isFailClosed()) {
                LOG.warn("sensitive word plugin: the body of {} bytes exceeds maxBodySize {} and failClosed"
                        + " is set, the request is rejected", bodyBytes, handle.getMaxBodySize());
                return Mono.error(new ResponsiveException(SENSITIVE_WORD_CODE, REJECT_MESSAGE, exchange));
            }
            LOG.warn("sensitive word plugin: the body of {} bytes exceeds maxBodySize {},"
                    + " the body is not scanned", bodyBytes, handle.getMaxBodySize());
            return Mono.just(body);
        }
        return dictionary(exchange, redisTemplate, handle)
                .map(automaton -> search(automaton, body))
                .flatMap(matches -> {
                    if (matches.isEmpty()) {
                        return Mono.just(body);
                    }
                    // The matches are logged server side only: returning them to the caller would
                    // turn the gateway into an oracle of the dictionary and would push content that
                    // was just classified as forbidden into the caller side logs.
                    LOG.warn("sensitive word plugin: the request was rejected, matched words: {}", matches);
                    return Mono.error(new ResponsiveException(SENSITIVE_WORD_CODE, REJECT_MESSAGE, exchange));
                });
    }

    /**
     * Find the dictionary words in the body. The raw body keeps being scanned, so the plain text
     * behavior and the words carried by a non JSON body are unchanged. A JSON body is scanned a
     * second time through the decoded value of every string member, so a word written with JSON
     * escapes is found like its literal spelling; the walk stops at the first matching value.
     *
     * @param automaton the dictionary automaton
     * @param body the request body
     * @return the matched words, empty when the body is clean
     */
    private Set<String> search(final AhoCorasick automaton, final String body) {
        Set<String> matches = new LinkedHashSet<>(automaton.search(body));
        if (matches.isEmpty()) {
            JsonTextValues.anyMatch(body, value -> {
                Set<String> decoded = automaton.search(value);
                if (decoded.isEmpty()) {
                    return false;
                }
                matches.addAll(decoded);
                return true;
            });
        }
        return matches;
    }

    /**
     * Whether the request must not be scanned because of its size. The bound is expressed in bytes,
     * like the declared size of a request; a size that is not declared (-1) and a bound of zero
     * (unlimited) never match.
     *
     * @param handle the rule handle
     * @param size the size of the request or of its body
     * @return true when the size exceeds the bound of the rule
     */
    private boolean isOversized(final SensitiveWordHandle handle, final long size) {
        return handle.getMaxBodySize() > 0L && size > handle.getMaxBodySize();
    }

    /**
     * An oversized request that has not been read yet: with failClosed it is rejected, because the
     * gateway cannot tell whether it carries forbidden content, otherwise it is passed through
     * without being buffered.
     *
     * @param exchange the current server exchange
     * @param chain the plugin chain
     * @param handle the rule handle
     * @param size the declared size of the request
     * @return the result of the request
     */
    private Mono<Void> oversized(final ServerWebExchange exchange,
                                 final ShenyuPluginChain chain,
                                 final SensitiveWordHandle handle,
                                 final long size) {
        if (handle.isFailClosed()) {
            LOG.warn("sensitive word plugin: the request of {} bytes exceeds maxBodySize {}, failClosed is set,"
                    + " the request is rejected", size, handle.getMaxBodySize());
            return WebFluxResultUtils.failedResult(
                    new ResponsiveException(SENSITIVE_WORD_CODE, REJECT_MESSAGE, exchange));
        }
        LOG.warn("sensitive word plugin: the request of {} bytes exceeds maxBodySize {},"
                + " the body is not scanned", size, handle.getMaxBodySize());
        return chain.execute(exchange);
    }

    /**
     * Get the dictionary of the rule, it is the union of the words of the rule and of the redis set
     * it points at. The redis set is read when the cached automaton is missing or expired, and the
     * words of the rule are enforced even when the redis set cannot be read.
     *
     * @param exchange the current server exchange
     * @param redisTemplate the redis template
     * @param handle the rule handle
     * @return the automaton of the dictionary
     */
    private Mono<AhoCorasick> dictionary(final ServerWebExchange exchange,
                                         final ReactiveRedisTemplate<String, String> redisTemplate,
                                         final SensitiveWordHandle handle) {
        String redisKey = Objects.isNull(handle.getRedisKey())
                ? SensitiveWordHandle.DEFAULT_REDIS_KEY : handle.getRedisKey();
        String dictionaryKey = handle.dictionaryKey();
        CachedDictionary cached = SensitiveWordPluginDataHandler.DICTIONARIES.get().obtainHandle(dictionaryKey);
        Mono<AhoCorasick> automaton;
        if (Objects.nonNull(cached) && !cached.isExpired(handle.getRefreshIntervalSeconds())) {
            automaton = Mono.just(cached.getAutomaton());
        } else {
            // the rule words are only needed on a cache miss: parsing them on every
            // cache hit would repeat an O(n^2) parse for nothing (#7829)
            List<String> words = parseWords(handle.getWords());
            automaton = redisAutomaton(redisTemplate, redisKey, words)
                    .doOnNext(loaded -> SensitiveWordPluginDataHandler.DICTIONARIES.get()
                            .cachedHandle(dictionaryKey, new CachedDictionary(loaded)))
                    .onErrorResume(error -> {
                        LOG.error("sensitive word plugin: cannot read the dictionary from redis key {}", redisKey, error);
                        if (Objects.nonNull(cached)) {
                            return Mono.just(cached.getAutomaton());
                        }
                        if (!words.isEmpty()) {
                            // the words of the rule do not depend on redis, they are still enforced
                            return ruleWordsAutomaton(words);
                        }
                        if (handle.isFailClosed()) {
                            LOG.warn("sensitive word plugin: no dictionary is available and failClosed is set,"
                                    + " the request is rejected");
                            return Mono.error(new ResponsiveException(SENSITIVE_WORD_CODE, REJECT_MESSAGE, exchange));
                        }
                        // fail open: a broken redis must not take the traffic down
                        LOG.warn("sensitive word plugin: no dictionary is available, the request is passed through");
                        return Mono.just(AhoCorasick.empty());
                    });
        }
        // The cached path emits on the thread that subscribes to it, which is the netty event loop
        // of the request being filtered: hop once here so that the scan below never runs on it.
        return automaton.publishOn(Schedulers.boundedElastic());
    }

    /**
     * The dictionary built from the redis set: the redis driver emits on its own io threads and
     * building the automaton is cpu bound, so the construction hops to a bounded elastic worker.
     *
     * @param redisTemplate the redis template
     * @param redisKey the redis key holding the dictionary words
     * @param ruleWords the words of the rule
     * @return the automaton mono
     */
    Mono<AhoCorasick> redisAutomaton(final ReactiveRedisTemplate<String, String> redisTemplate,
                                     final String redisKey,
                                     final List<String> ruleWords) {
        return redisTemplate.opsForSet()
                .members(redisKey)
                .collectList()
                // the redis driver emits on its own io threads; building the automaton is cpu
                // bound, so hop to a bounded elastic worker before constructing it
                .publishOn(Schedulers.boundedElastic())
                .map(loaded -> AhoCorasick.of(merge(loaded, ruleWords)))
                .subscribeOn(Schedulers.boundedElastic());
    }

    /**
     * The automaton built from the rule words alone, deferred off the assembly thread so that
     * the cpu bound construction never runs on the caller (the netty event loop).
     *
     * @param ruleWords the words of the rule
     * @return the automaton mono
     */
    Mono<AhoCorasick> ruleWordsAutomaton(final List<String> ruleWords) {
        return Mono.fromCallable(() -> AhoCorasick.of(ruleWords))
                .subscribeOn(Schedulers.boundedElastic());
    }

    /**
     * The words of the rule, separated by commas or by newlines, so that a word may contain spaces.
     *
     * @param words the words configured on the rule
     * @return the distinct words, in the order they were configured
     */
    List<String> parseWords(final String words) {
        if (Objects.isNull(words) || words.trim().isEmpty()) {
            return Collections.emptyList();
        }
        List<String> parsed = new ArrayList<>();
        for (String word : words.split("[,\\n\\r]+")) {
            String trimmed = word.trim();
            if (!trimmed.isEmpty() && !parsed.contains(trimmed)) {
                parsed.add(trimmed);
            }
        }
        return parsed;
    }

    private List<String> merge(final List<String> loaded, final List<String> words) {
        if (words.isEmpty()) {
            return loaded;
        }
        List<String> merged = new ArrayList<>(loaded.size() + words.size());
        merged.addAll(loaded);
        merged.addAll(words);
        return merged;
    }

    @Override
    public String named() {
        return PluginEnum.SENSITIVE_WORD.getName();
    }

    @Override
    public int getOrder() {
        return PluginEnum.SENSITIVE_WORD.getCode();
    }

    /**
     * Counts the incoming body bytes before a message reader decodes them.
     */
    private static final class ByteCountingRequest extends ServerHttpRequestDecorator {

        private final AtomicLong bytes;

        private ByteCountingRequest(final ServerHttpRequest delegate, final AtomicLong bytes) {
            super(delegate);
            this.bytes = bytes;
        }

        @Override
        public Flux<DataBuffer> getBody() {
            return super.getBody().doOnNext(buffer -> bytes.addAndGet(buffer.readableByteCount()));
        }
    }
}
