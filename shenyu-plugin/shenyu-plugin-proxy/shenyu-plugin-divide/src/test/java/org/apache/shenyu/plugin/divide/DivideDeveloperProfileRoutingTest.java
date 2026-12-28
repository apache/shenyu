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

package org.apache.shenyu.plugin.divide;

import org.apache.shenyu.common.config.ShenyuConfig.RuleMatchCache;
import org.apache.shenyu.common.config.ShenyuConfig.SelectorMatchCache;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.impl.DivideRuleHandle;
import org.apache.shenyu.common.dto.convert.rule.sticky.StickySessionConfig;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.apache.shenyu.plugin.base.circuitbreaker.UpstreamCircuitBreaker;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.base.utils.UpstreamRoutingContext;
import org.apache.shenyu.plugin.divide.canary.DefaultCanaryDecisionService;
import org.apache.shenyu.plugin.divide.handler.DividePluginDataHandler;
import org.apache.shenyu.plugin.divide.handler.DivideUpstreamDataHandler;
import org.apache.shenyu.plugin.httpclient.AbstractHttpClientPlugin;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.http.HttpCookie;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.security.authentication.AnonymousAuthenticationToken;
import org.springframework.security.authentication.UsernamePasswordAuthenticationToken;
import org.springframework.security.core.authority.SimpleGrantedAuthority;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.web.server.ResponseStatusException;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.net.URI;
import java.security.Principal;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

class DivideDeveloperProfileRoutingTest {

    private static final String NAMESPACE = "profile-routing-namespace";

    private static final String SERVICE = "profile-routing-service";

    private final DivideProfileRoutes profiles = new DivideProfileRoutes(NAMESPACE);

    private final DividePlugin plugin = new DividePlugin(new DefaultCanaryDecisionService(), profiles, UpstreamCircuitBreaker.getInstance());

    private final DividePluginDataHandler data = new DividePluginDataHandler(null, profiles, UpstreamCircuitBreaker.getInstance());

    private final DivideUpstreamDataHandler discovery = new DivideUpstreamDataHandler(null, profiles, UpstreamCircuitBreaker.getInstance());

    private final SelectorData selector = new SelectorData();

    private final RuleData rule = new RuleData();

    private DivideRuleHandle handle;

    @BeforeEach
    void setUp() {
        selector.setId(SERVICE);
        selector.setNamespaceId(NAMESPACE);
        rule.setId("profile-routing-rule");
        rule.setNamespaceId(NAMESPACE);
        rule.setSelectorId(SERVICE);
        rule.setHandle(GsonUtils.getGson().toJson(new DivideRuleHandle()));
        data.handlerRule(rule);
        handle = DividePluginDataHandler.CACHED_HANDLE.get().obtainHandle(CacheKeyUtils.INST.getKey(rule));
        ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        when(context.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(context);
        configure("strict");
    }

    @AfterEach
    void clean() {
        Upstream initial = Upstream.builder().url("initial:8080").protocol("http://").build();
        UpstreamCircuitBreaker.getInstance().reset(UpstreamCircuitBreaker.buildKey(SERVICE, initial));
        data.removeRule(rule);
        data.removePlugin(pluginData("{}"));
        data.removeSelector(selector);
    }

    @Test
    void profileSelectionUsesPrincipalAndContainsOperationsOverridesAndCookies() {
        refresh(NAMESPACE, node("a", "alice"), node("b", "bob"), node("common", "shared"), node("unlabelled", ""));
        StickySessionConfig sticky = new StickySessionConfig();
        sticky.setEnabled(true);
        sticky.setSecrets(List.of("sticky-test-secret"));
        handle.setSticky(sticky);
        ServerWebExchange alice = exchange("alice@example.org", MockServerHttpRequest.get("/users"));
        assertRoute(alice, "a", "personal_match");
        String cookie = alice.getResponse().getHeaders().getFirst(HttpHeaders.SET_COOKIE);
        assertNotNull(cookie);
        String[] binding = cookie.split(";", 2)[0].split("=", 2);
        assertRoute(exchange("bob@example.org", MockServerHttpRequest.get("/users").cookie(new HttpCookie(binding[0], binding[1]))), "b", "personal_match");
        assertRoute(exchange("bob@example.org", MockServerHttpRequest.get("/users").header(Constants.SPECIFY_DOMAIN, "a:8080")), "b", "personal_match");
        assertRoute(exchange(null, MockServerHttpRequest.get("/users?developer=alice").header("X-Developer", "alice@example.org")), "common", "shared_selection");
        assertRoute(exchange("other", MockServerHttpRequest.get("/users")), "common", "shared_selection");
    }

    @Test
    void anonymousAndUnauthenticatedSecurityTokensCannotUsePersonalMappings() {
        refresh(NAMESPACE, node("a", "alice"), node("common", "shared"));
        Principal anonymous = new AnonymousAuthenticationToken("key", "alice@example.org", List.of(new SimpleGrantedAuthority("ROLE_ANONYMOUS")));
        Principal pending = UsernamePasswordAuthenticationToken.unauthenticated("alice@example.org", "unused");
        for (Principal principal : List.of(anonymous, pending)) {
            assertRoute(exchange().mutate().principal(Mono.just(principal)).build(), "common", "shared_selection");
        }
        Principal authenticated = UsernamePasswordAuthenticationToken.authenticated("alice@example.org", null, List.of());
        assertRoute(exchange().mutate().principal(Mono.just(authenticated)).build(), "a", "personal_match");
    }

    @Test
    void configuredBreakerBlocksPersonalNodeBeforeSharedFallback() {
        refresh(NAMESPACE, node("a", "alice"), node("b", "bob"), node("common", "shared"));
        configure("shared");
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(1, 60000L);
        breaker.recordFailure(breakerKey("alice"));
        DividePlugin configured = new DividePlugin(new DefaultCanaryDecisionService(), profiles, breaker);
        ServerWebExchange request = exchange();
        configured.doExecute(request, ignored -> Mono.empty(), selector, rule).block();
        assertEquals("http://common:8080", request.getAttribute(Constants.HTTP_DOMAIN));
        assertEquals("shared_fallback", request.getAttribute(DividePlugin.PROFILE_REASON));
        assertSame(breaker, request.getAttribute(UpstreamCircuitBreaker.ATTRIBUTE));

        DividePluginDataHandler handler = new DividePluginDataHandler(null, profiles, breaker);
        handler.removeSelector(selector);
        handler.handlerSelector(selector);
        refresh(NAMESPACE, node("a", "alice"), node("b", "bob"), node("common", "shared"));
        ServerWebExchange restored = exchange();
        configured.doExecute(restored, ignored -> Mono.empty(), selector, rule).block();
        assertEquals("http://a:8080", restored.getAttribute(Constants.HTTP_DOMAIN));
        assertEquals("personal_match", restored.getAttribute(DividePlugin.PROFILE_REASON));
    }

    @Test
    void blockingAndHalfOpenAdmissionStayInsideSelectedPool() {
        refresh(NAMESPACE, node("a", "alice"), node("b", "bob"), node("common", "shared"));
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        String alice = breakerKey("alice");
        String bob = breakerKey("bob");
        try {
            block(alice);
            block(bob);
            expire(bob);
            assertRejected("strict_miss");
            configure("shared");
            assertRoute(exchange(), "common", "shared_fallback");
            assertTrue(breaker.isBlocking(bob));
            expire(alice);
            ServerWebExchange recovering = exchange();
            assertRoute(recovering, "a", "personal_match");
            assertEquals(Boolean.TRUE, recovering.getAttribute(UpstreamCircuitBreaker.HALF_OPEN_PROBE));
            assertFalse(breaker.isBlocking(alice));
            assertTrue(breaker.isBlocking(bob));
        } finally {
            breaker.reset(alice);
            breaker.reset(bob);
        }
    }

    @Test
    void relabelRemoveDrainReAddAndRollbackUseCurrentDiscovery() {
        refresh(NAMESPACE, node("a", "alice"));
        assertRoute(exchange(), "a", "personal_match");
        refresh(NAMESPACE, node("a", "bob"));
        assertRejected("strict_miss");
        configure("shared");
        assertRejected("shared_miss");
        DiscoveryUpstreamData draining = node("a", "alice");
        draining.setProps("{\"healthCheckEnabled\":false,\"draining\":true,\"labels\":{\"dev\":\"alice\"}}");
        refresh(NAMESPACE, draining, node("common", "shared"));
        assertRoute(exchange(), "common", "shared_fallback");
        refresh(NAMESPACE);
        assertRejected("shared_miss");
        refresh(NAMESPACE, node("restarted", "alice"));
        assertRoute(exchange(), "restarted", "personal_match");
        data.handlerPlugin(pluginData("{}"));
        refresh(NAMESPACE, node("ordinary", ""));
        assertRoute(exchange(), "ordinary", null);
    }

    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    void rejectConflictingSiblingRegardlessOfSyncOrdering(final boolean policyFirst) {
        data.removePlugin(pluginData("{}"));
        RuleData sibling = new RuleData();
        sibling.setId("sibling");
        sibling.setSelectorId(SERVICE);
        sibling.setNamespaceId(NAMESPACE);
        sibling.setHandle("{\"canary\":{\"enabled\":true,\"percentage\":100,\"stableLabels\":{\"x\":\"s\"},\"canaryLabels\":{\"x\":\"c\"}}}");
        if (policyFirst) {
            configure("strict");
        }
        data.handlerRule(sibling);
        if (!policyFirst) {
            configure("strict");
        }
        refresh(NAMESPACE, node("a", "alice"));
        try {
            assertRejected("invalid_configuration");
        } finally {
            data.removeRule(sibling);
        }
        assertRoute(exchange(), "a", "personal_match");
    }

    @ParameterizedTest
    @CsvSource({"delta,canary", "delta,retained", "delta,default", "snapshot,canary", "snapshot,default", "refresh,canary"})
    void movingRuleTransfersOnlyItsCurrentSelectorMembership(final String sync, final String replacement) {
        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(data), new SelectorMatchCache(), new RuleMatchCache());
        String target = SERVICE + "-target";
        String canary = "{\"canary\":{\"enabled\":true,\"percentage\":100,\"stableLabels\":{\"x\":\"s\"},\"canaryLabels\":{\"x\":\"c\"}}}";
        RuleData original = RuleData.builder().id("moving-canary").selectorId(SERVICE).pluginName("divide").namespaceId(NAMESPACE).sort(1).handle(canary).build();
        String targetHandle = "canary".equals(replacement) ? canary : "default".equals(replacement) ? "{}" : null;
        RuleData moved = RuleData.builder().id(original.getId()).selectorId(target).pluginName("divide").namespaceId(NAMESPACE).sort(1).handle(targetHandle).build();
        refresh(NAMESPACE, node("a", "alice"));
        subscriber.onRuleSubscribe(original);
        try {
            assertRejected("invalid_configuration");
            if ("snapshot".equals(sync)) {
                subscriber.applyRuleDataSnapshot(NAMESPACE, List.of(moved));
            } else if ("refresh".equals(sync)) {
                subscriber.refreshRuleDataAll();
                subscriber.onRuleRefresh(List.of(moved));
            } else {
                subscriber.onRuleSubscribe(moved);
            }
            BaseDataCache cache = BaseDataCache.getInstance();
            assertNull(cache.obtainRuleData(SERVICE));
            assertEquals(List.of(moved), cache.obtainRuleData(target));
            assertNull(DividePluginDataHandler.CACHED_HANDLE.get().obtainHandle(CacheKeyUtils.INST.getKey(original)));
            assertRoute(exchange(), "a", "personal_match");
            // A late DELETE for the old (selector, rule) must leave the replacement intact.
            subscriber.unRuleSubscribe(original);
            DivideRuleHandle targetRule = DividePluginDataHandler.CACHED_HANDLE.get().obtainHandle(CacheKeyUtils.INST.getKey(moved));
            assertNotNull(targetRule);
            if ("default".equals(replacement)) {
                assertNull(targetRule.getCanary());
            } else {
                assertTrue(targetRule.getCanary().isEnabled());
                Map<String, String> labels = targetRule.getCanary().getCanaryLabels();
                UpstreamRoutingContext partition = DividePluginDataHandler.routingContext(target, labels);
                assertSame(partition, DividePluginDataHandler.routingContext(target, labels));
                assertTrue(partition.matches(target, Map.of("x", "c")));
                assertFalse(partition.matches(SERVICE, labels));
            }
            moved.setHandle(" ");
            subscriber.onRuleSubscribe(moved);
            assertNull(DividePluginDataHandler.CACHED_HANDLE.get().obtainHandle(CacheKeyUtils.INST.getKey(moved)).getCanary());
        } finally {
            subscriber.unRuleSubscribe(original);
            subscriber.unRuleSubscribe(moved);
        }
    }

    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    void anEmptyReplacementReleasesRemovedConflicts(final boolean snapshot) {
        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(data), new SelectorMatchCache(), new RuleMatchCache());
        RuleData invalid = RuleData.builder().id("removed-conflict").selectorId(SERVICE).pluginName("divide").namespaceId(NAMESPACE).sort(1)
                .handle("{\"canary\":{\"percentage\":200}}").build();
        refresh(NAMESPACE, node("a", "alice"));
        try {
            subscriber.onRuleSubscribe(invalid);
            assertRejected("invalid_configuration");
            if (snapshot) {
                subscriber.applyRuleDataSnapshot(NAMESPACE, List.of());
            } else {
                subscriber.refreshRuleDataAll();
                subscriber.onRuleRefresh(List.of());
            }
            assertRoute(exchange(), "a", "personal_match");
        } finally {
            subscriber.unRuleSubscribe(invalid);
        }
    }

    @Test
    void invalidOrForeignUpdatesRejectUntilCorrected() {
        assertRejected("invalid_configuration");
        refresh("other", node("foreign", "alice"));
        assertRejected("invalid_configuration");
        refresh(NAMESPACE, node("a", "alice"));
        rule.setNamespaceId("other");
        assertRejected("invalid_configuration");
        rule.setNamespaceId(NAMESPACE);
        selector.setNamespaceId("other");
        assertRejected("invalid_configuration");
        selector.setNamespaceId(NAMESPACE);
        PluginData foreign = pluginData("{\"developerProfiles\":false}");
        foreign.setNamespaceId("other");
        data.handlerPlugin(foreign);
        assertRoute(exchange(), "a", "personal_match");
        assertThrows(IllegalArgumentException.class, () -> data.handlerPlugin(pluginData("{\"developerProfiles\":false}")));
        assertRejected("invalid_configuration");
        configure("strict");
        assertRoute(exchange(), "a", "personal_match");
    }

    @Test
    void requestDuringSameNamespaceDiscoveryWaitsForTheRefreshedMembers() throws Exception {
        refresh(NAMESPACE, node("old", "alice"));
        assertRoute(exchange(), "old", "personal_match");
        ServerWebExchange incoming = exchange();
        CountDownLatch applying = new CountDownLatch(1);
        CompletableFuture<Void> resume = new CompletableFuture<>();
        CompletableFuture<Void> writer = CompletableFuture.runAsync(() -> profiles.applyDiscovery(SERVICE, NAMESPACE, () -> {
            applying.countDown();
            resume.orTimeout(10, TimeUnit.SECONDS).join();
            refresh(NAMESPACE, node("new", "alice"));
        }));
        CountDownLatch requesting = new CountDownLatch(1);
        try {
            assertTrue(applying.await(5, TimeUnit.SECONDS));
            CompletableFuture<Void> request = CompletableFuture.runAsync(() -> {
                requesting.countDown();
                assertRoute(incoming, "new", "personal_match");
            });
            assertTrue(requesting.await(5, TimeUnit.SECONDS));
            assertThrows(TimeoutException.class, () -> request.get(250, TimeUnit.MILLISECONDS));
            resume.complete(null);
            request.get(5, TimeUnit.SECONDS);
        } finally {
            resume.complete(null);
            writer.get(5, TimeUnit.SECONDS);
        }
    }

    @Test
    void anInFlightPartitionCannotReadAConcurrentForeignDiscoverySnapshot() throws Exception {
        refresh(NAMESPACE, node("a", "alice"));
        ServerWebExchange request = exchange();
        assertRoute(request, "a", "personal_match");
        UpstreamRoutingContext partition = request.getRequiredAttribute(UpstreamRoutingContext.ATTRIBUTE);
        CountDownLatch started = new CountDownLatch(1);
        CompletableFuture<Void> refreshes = CompletableFuture.runAsync(() -> {
            started.countDown();
            for (int i = 0; i < 100; i++) {
                refresh("foreign", node("foreign", "alice"));
                refresh(NAMESPACE, node("a", "alice"));
            }
        });
        try {
            assertTrue(started.await(5, TimeUnit.SECONDS));
            for (int i = 0; i < 1000; i++) {
                assertTrue(partition.currentCandidates(SERVICE).stream().allMatch(node -> "a:8080".equals(node.getUrl())));
            }
        } finally {
            refreshes.get(10, TimeUnit.SECONDS);
        }
        configure("strict");
        assertEquals(1, partition.currentCandidates(SERVICE).size());
        data.removePlugin(pluginData("{}"));
        assertTrue(partition.currentCandidates(SERVICE).isEmpty());
    }

    @ParameterizedTest
    @CsvSource({"current,default", "current,fixed", "current,exponential", "failover,default", "failover,fixed", "failover,exponential"})
    void everyTransportAttemptRechecksTheOriginallySelectedPartition(final String strategy, final String backoff) {
        configure("shared");
        refresh(NAMESPACE, node("initial", "alice"));
        handle.setRetry(1);
        handle.setRetryStrategy(strategy);
        handle.setRetryBackOffSpec(backoff);
        List<String> sent = new ArrayList<>();
        AbstractHttpClientPlugin<String> http = new AbstractHttpClientPlugin<>(1024) {
            @Override
            protected Mono<String> doRequest(final ServerWebExchange exchange, final String method, final URI uri, final Flux<DataBuffer> body) {
                sent.add(uri.getHost());
                if (sent.size() == 1) {
                    refresh(NAMESPACE, node("initial", "bob"), node("replacement", "alice"), node("common", "shared"));
                    return Mono.error(new TimeoutException("first attempt"));
                }
                return Mono.just("response");
            }

            @Override
            public int getOrder() {
                return 0;
            }

            @Override
            public String named() {
                return "profile-test-http";
            }
        };
        StepVerifier.LastStep attempt = StepVerifier.withVirtualTime(() -> plugin.doExecute(exchange(), current -> {
            current.getAttributes().put(Constants.HTTP_URI, URI.create(current.getAttribute(Constants.HTTP_DOMAIN) + "/users"));
            return http.execute(current, ignored -> Mono.empty());
        }, selector, rule)).thenAwait(Duration.ofSeconds(4));
        if ("current".equals(strategy)) {
            attempt.expectErrorSatisfies(error -> assertEquals(HttpStatus.SERVICE_UNAVAILABLE, ((ResponseStatusException) error).getStatusCode())).verify();
            assertEquals(List.of("initial"), sent);
        } else {
            attempt.verifyComplete();
            assertEquals(List.of("initial", "replacement"), sent);
        }
    }

    private void configure(final String fallback) {
        data.handlerPlugin(pluginData(GsonUtils.getGson().toJson(Map.of("developerProfiles", Map.of(
                "selectors", Map.of(SERVICE, Map.of("labelKey", "dev", "sharedValue", "shared", "fallback", fallback)),
                "principals", Map.of("alice@example.org", Map.of("labelValue", "alice", "selectors", List.of(SERVICE)),
                        "bob@example.org", Map.of("labelValue", "bob", "selectors", List.of(SERVICE))))))));
    }

    private PluginData pluginData(final String config) {
        PluginData pluginData = new PluginData();
        pluginData.setConfig(config);
        pluginData.setNamespaceId(NAMESPACE);
        return pluginData;
    }

    private ServerWebExchange exchange() {
        return exchange("alice@example.org", MockServerHttpRequest.get("/users"));
    }

    private ServerWebExchange exchange(final String principal, final MockServerHttpRequest.BaseBuilder<?> request) {
        ServerWebExchange exchange = MockServerWebExchange.from(request.build()).mutate().principal(
                Objects.isNull(principal) ? Mono.empty() : Mono.just(() -> principal)).build();
        ShenyuContext context = new ShenyuContext();
        context.setRealUrl("/users");
        exchange.getAttributes().put(Constants.CONTEXT, context);
        return exchange;
    }

    private void assertRoute(final ServerWebExchange exchange, final String expected, final String reason) {
        plugin.doExecute(exchange, ignored -> Mono.empty(), selector, rule).block();
        assertEquals("http://" + expected + ":8080", exchange.getAttribute(Constants.HTTP_DOMAIN));
        assertEquals(reason, exchange.getAttribute(DividePlugin.PROFILE_REASON));
    }

    private void assertRejected(final String reason) {
        ServerWebExchange exchange = exchange();
        plugin.doExecute(exchange, ignored -> Mono.error(new AssertionError("unexpected dispatch")), selector, rule).block();
        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, exchange.getResponse().getStatusCode());
        assertNull(exchange.getAttribute(Constants.HTTP_DOMAIN));
        assertEquals(reason, exchange.getAttribute(DividePlugin.PROFILE_REASON));
    }

    private void refresh(final String namespace, final DiscoveryUpstreamData... members) {
        DiscoverySyncData sync = new DiscoverySyncData();
        sync.setNamespaceId(namespace);
        sync.setSelectorId(SERVICE);
        sync.setUpstreamDataList(List.of(members));
        discovery.handlerDiscoveryUpstreamData(sync);
    }

    private DiscoveryUpstreamData node(final String host, final String label) {
        Map<String, String> labels = label.isEmpty() ? Map.of() : Map.of("dev", label);
        return DiscoveryUpstreamData.builder().url(host + ":8080").protocol("http://").status(0)
                .props(GsonUtils.getGson().toJson(Map.of("healthCheckEnabled", false, "labels", labels))).build();
    }

    private String breakerKey(final String label) {
        Upstream node = UpstreamCacheManager.getInstance().findUpstreamListByLabels(SERVICE, Map.of("dev", label)).get(0);
        return UpstreamCircuitBreaker.buildKey(SERVICE, node);
    }

    private void block(final String key) {
        for (int index = 0; index < UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD; index++) {
            UpstreamCircuitBreaker.getInstance().recordFailure(key);
        }
    }

    private void expire(final String key) {
        Map<?, ?> breakers = (Map<?, ?>) ReflectionTestUtils.getField(UpstreamCircuitBreaker.getInstance(), "breakers");
        ReflectionTestUtils.setField(breakers.get(key), "openedAtMillis", 0L);
    }
}
