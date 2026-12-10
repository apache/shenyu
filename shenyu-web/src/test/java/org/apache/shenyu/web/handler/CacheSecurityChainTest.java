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

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.impl.CacheRuleHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.PluginHandlerEventEnum;
import org.apache.shenyu.common.enums.SelectorTypeEnum;
import org.apache.shenyu.common.utils.Singleton;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.PluginHandlerEvent;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.cache.CachePlugin;
import org.apache.shenyu.plugin.cache.ICache;
import org.apache.shenyu.plugin.cache.cache.ResponseSingleFlight;
import org.apache.shenyu.plugin.cache.handler.CachePluginDataHandler;
import org.apache.shenyu.web.loader.ShenyuLoaderService;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.context.ApplicationContext;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.Disposable;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

class CacheSecurityChainTest {

    private org.apache.shenyu.web.observation.PluginObservationManager observations = org.apache.shenyu.web.observation.PluginObservationManager.disabled();

    private final Map<String, PluginData> previousPlugins = new HashMap<>();

    private final Map<String, byte[]> entries = new ConcurrentHashMap<>();

    private final AtomicInteger authenticationCalls = new AtomicInteger();

    private final AtomicInteger upstreamCalls = new AtomicInteger();

    private final SelectorData cacheSelector = new SelectorData();

    private final RuleData cacheRule = new RuleData();

    private final ShenyuConfig config = new ShenyuConfig();

    private ApplicationContext previousContext;

    private ICache previousCache;

    private ResponseSingleFlight previousSingleFlight;

    private List<SelectorData> previousSelectors;

    private SelectorData authenticationSelector;

    private String credentialHeader;

    private int authenticationOrder;

    private Sinks.One<Void> upstreamGate;

    @BeforeEach
    void setUp() {
        previousContext = SpringBeanUtils.getInstance().getApplicationContext();
        previousCache = Singleton.INST.get(ICache.class);
        previousSingleFlight = Singleton.INST.get(ResponseSingleFlight.class);
        ICache cache = mock(ICache.class);
        when(cache.getData(anyString())).thenAnswer(invocation -> Mono.justOrEmpty(entries.get(invocation.getArgument(0))));
        when(cache.cacheData(anyString(), any(byte[].class), anyLong())).thenAnswer(invocation -> {
            entries.put(invocation.getArgument(0), invocation.getArgument(1));
            return Mono.just(true);
        });
        Singleton.INST.single(ICache.class, cache);
        Singleton.INST.single(ResponseSingleFlight.class, new ResponseSingleFlight(64, 64, 5000L, 30000L, 1048576L));
        cacheSelector.setId("security-cache-selector");
        cacheSelector.setHandle("{}");
        cacheRule.setId("security-cache-rule");
        cacheRule.setSelectorId(cacheSelector.getId());
        CachePluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(cacheRule), new CacheRuleHandle());
        config.getScheduler().setEnabled(false);
        config.getSelectorMatchCache().getCache().setEnabled(false);
        config.getRuleMatchCache().getCache().setEnabled(false);
        ApplicationContext context = mock(ApplicationContext.class);
        when(context.getBean(ShenyuConfig.class)).thenReturn(config);
        SpringBeanUtils.getInstance().setApplicationContext(context);
    }

    @AfterEach
    void tearDown() {
        observations.close();
        previousPlugins.forEach((name, data) -> {
            BaseDataCache.getInstance().removePluginDataByPluginName(name);
            BaseDataCache.getInstance().cachePluginData(data);
        });
        if (Objects.nonNull(authenticationSelector)) {
            BaseDataCache.getInstance().removeSelectData(authenticationSelector);
            BaseDataCache.getInstance().removeRuleDataBySelectorId(authenticationSelector.getId());
        }
        if (Objects.nonNull(previousSelectors)) {
            previousSelectors.forEach(BaseDataCache.getInstance()::cacheSelectData);
        }
        CachePluginDataHandler.CACHED_HANDLE.get().removeHandle(CacheKeyUtils.INST.getKey(cacheRule));
        Singleton.INST.remove(ICache.class);
        Singleton.INST.remove(ResponseSingleFlight.class);
        if (Objects.nonNull(previousCache)) {
            Singleton.INST.single(ICache.class, previousCache);
        }
        if (Objects.nonNull(previousSingleFlight)) {
            Singleton.INST.single(ResponseSingleFlight.class, previousSingleFlight);
        }
        SpringBeanUtils.getInstance().setApplicationContext(previousContext);
    }

    @ParameterizedTest
    @CsvSource({"jwt,token", "keyAuth,X-Custom-Key", "sign,X-Signature", "basicAuth,X-Basic", "oauth2,X-OAuth", "casdoor,X-Casdoor", "customAuth,X-Tenant"})
    void shouldAuthenticateEveryRequestAfterWarmup(final String name, final String header) {
        final ShenyuWebHandler handler = handler(name, header);
        assertEquals("private-alice", invoke(handler, "/protected", "alice").getResponse().getBodyAsString().block());
        assertEquals(HttpStatus.UNAUTHORIZED, invoke(handler, "/protected", null).getResponse().getStatusCode());
        assertEquals(HttpStatus.UNAUTHORIZED, invoke(handler, "/protected", "invalid").getResponse().getStatusCode());
        assertEquals("private-bob", invoke(handler, "/protected", "bob").getResponse().getBodyAsString().block());
        assertEquals(4, authenticationCalls.get());
        assertEquals(2, upstreamCalls.get());
        assertTrue(entries.isEmpty());
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void shouldBypassSharingForMatchedAuthenticationRules(final boolean fullFlow) {
        final ShenyuWebHandler handler = handler("jwt", "token");
        authenticationSelector.setContinued(true);
        if (fullFlow) {
            authenticationSelector.setType(SelectorTypeEnum.FULL_FLOW.getCode());
        }
        RuleData rule = RuleData.builder().id("authentication-rule").selectorId(authenticationSelector.getId()).pluginName("jwt")
                .enabled(true).logged(false).sort(0).matchMode(0).conditionDataList(authenticationSelector.getConditionList()).build();
        BaseDataCache.getInstance().cacheRuleData(rule);
        invoke(handler, "/protected", "alice");
        assertEquals("private-bob", invoke(handler, "/protected", "bob").getResponse().getBodyAsString().block());
        assertEquals(HttpStatus.UNAUTHORIZED, invoke(handler, "/protected", null).getResponse().getStatusCode());
        assertTrue(entries.isEmpty());
    }

    @Test
    void shouldIgnoreExistingEntryAfterAuthenticationIsEnabled() {
        final ShenyuWebHandler handler = handler("jwt", "token");
        PluginData data = BaseDataCache.getInstance().obtainPluginData("jwt");
        data.setEnabled(false);
        invoke(handler, "/protected", "alice");
        assertFalse(entries.isEmpty());
        data.setEnabled(true);
        handler.onApplicationEvent(new PluginHandlerEvent(PluginHandlerEventEnum.ENABLED, data));
        assertEquals(HttpStatus.UNAUTHORIZED, invoke(handler, "/protected", null).getResponse().getStatusCode());
        assertEquals("private-bob", invoke(handler, "/protected", "bob").getResponse().getBodyAsString().block());
        assertEquals(2, upstreamCalls.get());
    }

    @Test
    void shouldRecognizeBuiltInAuthenticationWithoutRoleMetadata() {
        final ShenyuWebHandler handler = handler("jwt", "token");
        BaseDataCache.getInstance().obtainPluginData("jwt").setRole(null);
        invoke(handler, "/protected", "alice");
        assertEquals(HttpStatus.UNAUTHORIZED, invoke(handler, "/protected", null).getResponse().getStatusCode());
        assertTrue(entries.isEmpty());
    }

    @Test
    void shouldKeepCachingRoutesWithoutAuthentication() {
        final ShenyuWebHandler handler = handler("jwt", "token");
        invoke(handler, "/public", null);
        assertEquals("public", invoke(handler, "/public", null).getResponse().getBodyAsString().block());
        assertEquals(0, authenticationCalls.get());
        assertEquals(1, upstreamCalls.get());
        assertFalse(entries.isEmpty());
    }

    @Test
    void shouldCheckWafOnEveryCacheHit() {
        final ShenyuWebHandler handler = handler("waf", "X-Waf");
        invoke(handler, "/protected", "alice");
        invoke(handler, "/protected", "alice");
        assertEquals(HttpStatus.FORBIDDEN, invoke(handler, "/protected", "blocked").getResponse().getStatusCode());
        assertEquals(3, authenticationCalls.get());
        assertEquals(1, upstreamCalls.get());
    }

    @Test
    void shouldRejectUnauthenticatedFollowerBeforeLeaderCompletes() {
        final ShenyuWebHandler handler = handler("jwt", "token");
        upstreamGate = Sinks.one();
        MockServerWebExchange leader = request("/protected", "alice");
        Disposable subscription = handler.handle(leader).subscribe();
        try {
            assertEquals(1, upstreamCalls.get());
            MockServerWebExchange rejected = request("/protected", null);
            StepVerifier.create(handler.handle(rejected)).expectComplete().verify(Duration.ofSeconds(2));
            assertEquals(HttpStatus.UNAUTHORIZED, rejected.getResponse().getStatusCode());
            assertEquals(1, upstreamCalls.get());
            upstreamGate.tryEmitEmpty();
            assertEquals("private-alice", leader.getResponse().getBodyAsString().block());
        } finally {
            subscription.dispose();
        }
    }

    @Test
    void shouldCheckWafBeforeJoiningSingleFlight() {
        final ShenyuWebHandler handler = handler("waf", "X-Waf");
        upstreamGate = Sinks.one();
        MockServerWebExchange leader = request("/protected", "alice");
        Disposable subscription = handler.handle(leader).subscribe();
        try {
            assertEquals(HttpStatus.FORBIDDEN, invoke(handler, "/protected", "blocked").getResponse().getStatusCode());
            MockServerWebExchange follower = request("/protected", "alice");
            StepVerifier.create(handler.handle(follower)).then(() -> upstreamGate.tryEmitEmpty())
                    .expectComplete().verify(Duration.ofSeconds(2));
            assertEquals(3, authenticationCalls.get());
            assertEquals(1, upstreamCalls.get());
            assertEquals("private-alice", follower.getResponse().getBodyAsString().block());
        } finally {
            subscription.dispose();
        }
    }

    @Test
    void shouldNotCoalesceDifferentAuthenticatedIdentities() {
        final ShenyuWebHandler handler = handler("jwt", "token");
        upstreamGate = Sinks.one();
        MockServerWebExchange leader = request("/protected", "alice");
        MockServerWebExchange follower = request("/protected", "bob");
        Disposable subscription = handler.handle(leader).subscribe();
        try {
            StepVerifier.create(handler.handle(follower))
                    .then(() -> {
                        assertEquals(2, authenticationCalls.get());
                        assertEquals(2, upstreamCalls.get());
                        upstreamGate.tryEmitEmpty();
                    }).expectComplete().verify(Duration.ofSeconds(2));
            assertEquals("private-alice", leader.getResponse().getBodyAsString().block());
            assertEquals("private-bob", follower.getResponse().getBodyAsString().block());
            assertTrue(entries.isEmpty());
        } finally {
            subscription.dispose();
        }
    }

    @Test
    void shouldPreserveSingleFlightForPublicRequests() {
        final ShenyuWebHandler handler = handler("jwt", "token");
        upstreamGate = Sinks.one();
        MockServerWebExchange leader = request("/public", null);
        MockServerWebExchange follower = request("/public", null);
        Disposable subscription = handler.handle(leader).subscribe();
        try {
            StepVerifier.create(handler.handle(follower)).then(() -> upstreamGate.tryEmitEmpty())
                    .expectComplete().verify(Duration.ofSeconds(2));
            assertEquals(1, upstreamCalls.get());
            assertEquals("public", follower.getResponse().getBodyAsString().block());
        } finally {
            subscription.dispose();
        }
    }

    @Test
    void shouldHonorSecurityChecksAfterAdminSortAndReenable() {
        final ShenyuWebHandler handler = handler("jwt", "token");
        invoke(handler, "/public", null);
        PluginData data = BaseDataCache.getInstance().obtainPluginData("jwt");
        data.setSort(200);
        handler.onApplicationEvent(new PluginHandlerEvent(PluginHandlerEventEnum.SORTED, data));
        assertEquals(HttpStatus.UNAUTHORIZED, invoke(handler, "/protected", null).getResponse().getStatusCode());
        handler.onApplicationEvent(new PluginHandlerEvent(PluginHandlerEventEnum.DISABLED, data));
        handler.onApplicationEvent(new PluginHandlerEvent(PluginHandlerEventEnum.ENABLED, data));
        assertEquals(HttpStatus.UNAUTHORIZED, invoke(handler, "/protected", "invalid").getResponse().getStatusCode());
        assertEquals(2, authenticationCalls.get());
    }

    @Test
    void shouldBypassCacheForRoleLessCustomAuthenticationPlugin() {
        assertUnknownMatchablePluginBypassesCache(null);
    }

    @Test
    void shouldPreserveCacheSecurityWhenLifecycleObservationIsSampled() {
        observations = new org.apache.shenyu.web.observation.PluginObservationManager(128, 1, 128, 262144,
                org.apache.shenyu.common.metrics.PluginObservationSink.NOOP);
        assertUnknownMatchablePluginBypassesCache(null);
    }

    @Test
    void shouldBypassCacheForCustomPluginWithNonAuthenticationRole() {
        assertUnknownMatchablePluginBypassesCache("Custom");
    }

    private void assertUnknownMatchablePluginBypassesCache(final String role) {
        final ShenyuWebHandler handler = handler("myAuth", "X-Credential", 120);
        PluginData data = BaseDataCache.getInstance().obtainPluginData("myAuth");
        data.setRole(role);
        handler.onApplicationEvent(new PluginHandlerEvent(PluginHandlerEventEnum.SORTED, data));
        assertEquals("cache", handler.getPlugins().get(0).named());
        assertEquals("private-alice", invoke(handler, "/protected", "alice").getResponse().getBodyAsString().block());
        assertEquals(HttpStatus.UNAUTHORIZED, invoke(handler, "/protected", null).getResponse().getStatusCode());
        assertEquals("private-bob", invoke(handler, "/protected", "bob").getResponse().getBodyAsString().block());
        assertEquals(3, authenticationCalls.get());
        assertEquals(2, upstreamCalls.get());
        assertTrue(entries.isEmpty());
        invoke(handler, "/public", null);
        assertEquals("public", invoke(handler, "/public", null).getResponse().getBodyAsString().block());
        assertEquals(4, upstreamCalls.get());
        assertTrue(entries.isEmpty());
    }

    @ParameterizedTest
    @ValueSource(strings = {"jwt", "customAuth"})
    void shouldBypassSharingForSecurityPluginsOutsideTheBaseClass(final String name) {
        final ShenyuWebHandler handler = handler(name, "X-Credential");
        ShenyuPlugin security = new ShenyuPlugin() {
            @Override
            public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
                return new AuthenticationPlugin(name).doExecute(exchange, chain, authenticationSelector, null);
            }

            @Override
            public String named() {
                return name;
            }

            @Override
            public int getOrder() {
                return 30;
            }
        };
        handler.putExtPlugins(List.of(security));
        invoke(handler, "/protected", "alice");
        assertEquals("private-bob", invoke(handler, "/protected", "bob").getResponse().getBodyAsString().block());
        assertEquals(HttpStatus.UNAUTHORIZED, invoke(handler, "/protected", null).getResponse().getStatusCode());
        assertTrue(entries.isEmpty());
    }

    @Test
    void shouldRememberCredentialsRemovedBeforeCacheExecution() {
        final ShenyuWebHandler handler = handler("keyAuth", "X-Custom-Key");
        ShenyuPlugin request = new ShenyuPlugin() {
            @Override
            public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
                return chain.execute(exchange.mutate().request(exchange.getRequest().mutate().headers(headers -> {
                    String credential = headers.getFirst(HttpHeaders.AUTHORIZATION);
                    headers.remove(HttpHeaders.AUTHORIZATION);
                    headers.set("X-Origin-Credential", credential);
                }).build()).build());
            }

            @Override
            public String named() {
                return PluginEnum.REQUEST.getName();
            }

            @Override
            public int getOrder() {
                return PluginEnum.REQUEST.getCode();
            }
        };
        handler.putExtPlugins(List.of(request));
        for (String credential : List.of("alice", "bob")) {
            MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("http://gateway.example/public")
                    .header(HttpHeaders.AUTHORIZATION, credential));
            StepVerifier.create(handler.handle(exchange)).verifyComplete();
        }
        assertEquals(2, upstreamCalls.get());
        assertTrue(entries.isEmpty());
    }

    @Test
    void shouldBypassInsteadOfMovingCacheAcrossAnUpstreamPlugin() {
        final ShenyuWebHandler handler = handler("waf", "X-Waf");
        BaseDataCache.getInstance().obtainPluginData("waf").setSort(300);
        AtomicInteger proxyCalls = new AtomicInteger();
        ShenyuPlugin proxy = new ShenyuPlugin() {
            @Override
            public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
                proxyCalls.incrementAndGet();
                return chain.execute(exchange);
            }

            @Override
            public String named() {
                return PluginEnum.NETTY_HTTP_CLIENT.getName();
            }

            @Override
            public int getOrder() {
                return PluginEnum.NETTY_HTTP_CLIENT.getCode();
            }
        };
        handler.putExtPlugins(List.of(proxy));
        assertEquals("cache", handler.getPlugins().get(0).named());
        invoke(handler, "/protected", "alice");
        invoke(handler, "/protected", "alice");
        assertEquals(2, proxyCalls.get());
        assertEquals(2, authenticationCalls.get());
        assertTrue(entries.isEmpty());
    }

    @Test
    void shouldMoveCacheAcrossAConditionalRedirectPlugin() {
        final ShenyuWebHandler handler = handler("basicAuth", "X-Basic");
        registerPlugin(PluginEnum.REDIRECT.getName(), "HttpProcess");
        AtomicInteger redirectCalls = new AtomicInteger();
        handler.putExtPlugins(List.of(passThrough(PluginEnum.REDIRECT.getName(), redirectCalls)));
        assertEquals(List.of(PluginEnum.REDIRECT.getName(), "basicAuth", "cache", "security-test-upstream"),
                handler.getPlugins().stream().map(ShenyuPlugin::named).collect(Collectors.toList()));
        invoke(handler, "/public", null);
        assertEquals("public", invoke(handler, "/public", null).getResponse().getBodyAsString().block());
        assertEquals(2, redirectCalls.get());
        assertEquals(1, upstreamCalls.get());
        assertFalse(entries.isEmpty());
        assertEquals(HttpStatus.UNAUTHORIZED, invoke(handler, "/protected", null).getResponse().getStatusCode());
    }

    @Test
    void shouldReevaluateCachePlacementAfterDisablingABlockingPlugin() {
        final ShenyuWebHandler handler = handler("basicAuth", "X-Basic");
        registerPlugin(PluginEnum.MQTT.getName(), "Proxy");
        handler.putExtPlugins(List.of(passThrough(PluginEnum.MQTT.getName(), new AtomicInteger())));
        assertEquals("cache", handler.getPlugins().get(0).named());
        invoke(handler, "/public", null);
        invoke(handler, "/public", null);
        assertEquals(2, upstreamCalls.get());
        assertTrue(entries.isEmpty());

        handler.onApplicationEvent(new PluginHandlerEvent(PluginHandlerEventEnum.DISABLED,
                BaseDataCache.getInstance().obtainPluginData(PluginEnum.MQTT.getName())));
        assertEquals(List.of("basicAuth", "cache", "security-test-upstream"),
                handler.getPlugins().stream().map(ShenyuPlugin::named).collect(Collectors.toList()));
        invoke(handler, "/public", null);
        assertEquals("public", invoke(handler, "/public", null).getResponse().getBodyAsString().block());
        assertEquals(3, upstreamCalls.get());
        assertFalse(entries.isEmpty());
    }

    private ShenyuPlugin passThrough(final String name, final AtomicInteger calls) {
        return new ShenyuPlugin() {
            @Override
            public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
                calls.incrementAndGet();
                return chain.execute(exchange);
            }

            @Override
            public String named() {
                return name;
            }

            @Override
            public int getOrder() {
                return PluginEnum.getPluginEnumByName(name).getCode();
            }
        };
    }

    private void registerPlugin(final String name, final String role) {
        previousPlugins.put(name, BaseDataCache.getInstance().obtainPluginData(name));
        BaseDataCache.getInstance().cachePluginData(PluginData.builder().name(name).enabled(true).role(role)
                .sort(PluginEnum.getPluginEnumByName(name).getCode()).build());
    }

    private ShenyuWebHandler handler(final String name, final String header) {
        return handler(name, header, PluginEnum.getPluginEnumByName(name).getCode());
    }

    private ShenyuWebHandler handler(final String name, final String header, final int order) {
        credentialHeader = header;
        authenticationOrder = order;
        for (String plugin : List.of("cache", name)) {
            previousPlugins.put(plugin, BaseDataCache.getInstance().obtainPluginData(plugin));
            BaseDataCache.getInstance().cachePluginData(PluginData.builder().name(plugin).enabled(true)
                    .role("cache".equals(plugin) ? "Cache" : "Authentication")
                    .sort("cache".equals(plugin) ? PluginEnum.CACHE.getCode() : order).build());
        }
        previousSelectors = BaseDataCache.getInstance().obtainSelectorData(name);
        BaseDataCache.getInstance().removeSelectDataByPluginName(name);
        ConditionData condition = new ConditionData();
        condition.setParamType("uri");
        condition.setOperator("=");
        condition.setParamValue("/protected");
        authenticationSelector = SelectorData.builder().id("security-selector-" + name).pluginName(name).name(name)
                .enabled(true).continued(false).logged(false).sort(0).type(SelectorTypeEnum.CUSTOM_FLOW.getCode()).matchMode(0)
                .conditionList(List.of(condition)).build();
        BaseDataCache.getInstance().cacheSelectData(authenticationSelector);
        CachePlugin cache = new CachePlugin() {
            @Override
            public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
                return doExecute(exchange, chain, cacheSelector, cacheRule);
            }
        };
        ShenyuPlugin upstream = new ShenyuPlugin() {
            @Override
            public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
                upstreamCalls.incrementAndGet();
                String body = "/public".equals(exchange.getRequest().getPath().value()) ? "public"
                        : "private-" + exchange.getRequest().getHeaders().getFirst(credentialHeader);
                Mono<Void> response = Mono.defer(() -> write(exchange, body));
                return Objects.isNull(upstreamGate) ? response : upstreamGate.asMono().then(response);
            }

            @Override
            public int getOrder() {
                return PluginEnum.RESPONSE.getCode();
            }

            @Override
            public String named() {
                return "security-test-upstream";
            }
        };
        return new ShenyuWebHandler(List.of(cache, new AuthenticationPlugin(name), upstream), mock(ShenyuLoaderService.class), config, observations);
    }

    private MockServerWebExchange invoke(final ShenyuWebHandler handler, final String path, final String credential) {
        MockServerWebExchange exchange = request(path, credential);
        StepVerifier.create(handler.handle(exchange)).expectComplete().verify(Duration.ofSeconds(2));
        return exchange;
    }

    private MockServerWebExchange request(final String path, final String credential) {
        MockServerHttpRequest.BaseBuilder<?> builder = MockServerHttpRequest.get("http://gateway.example" + path);
        if (Objects.nonNull(credential)) {
            builder.header(credentialHeader, credential);
        }
        return MockServerWebExchange.from(builder.build());
    }

    private Mono<Void> write(final ServerWebExchange exchange, final String body) {
        return exchange.getResponse().writeWith(Mono.just(exchange.getResponse().bufferFactory().wrap(body.getBytes(StandardCharsets.UTF_8))));
    }

    private final class AuthenticationPlugin extends AbstractShenyuPlugin {

        private final String name;

        private AuthenticationPlugin(final String name) {
            this.name = name;
        }

        @Override
        protected Mono<Void> doExecute(final ServerWebExchange exchange, final ShenyuPluginChain chain, final SelectorData selector, final RuleData rule) {
            authenticationCalls.incrementAndGet();
            String credential = exchange.getRequest().getHeaders().getFirst(credentialHeader);
            if (!"alice".equals(credential) && !"bob".equals(credential)) {
                exchange.getResponse().setStatusCode("waf".equals(name) ? HttpStatus.FORBIDDEN : HttpStatus.UNAUTHORIZED);
                return exchange.getResponse().setComplete();
            }
            return chain.execute(exchange);
        }

        @Override
        public String named() {
            return name;
        }

        @Override
        public int getOrder() {
            return authenticationOrder;
        }
    }
}
