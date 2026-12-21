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

package org.apache.shenyu.plugin.resilience4j;

import io.github.resilience4j.circuitbreaker.CallNotPermittedException;
import io.github.resilience4j.circuitbreaker.CircuitBreaker;
import io.github.resilience4j.circuitbreaker.CircuitBreakerConfig;
import io.github.resilience4j.ratelimiter.RateLimiter;
import io.github.resilience4j.ratelimiter.RateLimiterConfig;
import io.github.resilience4j.ratelimiter.RequestNotPermitted;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.Resilience4JHandle;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.result.DefaultShenyuEntity;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResultEnum;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.resilience4j.executor.CombinedExecutor;
import org.apache.shenyu.plugin.resilience4j.executor.RateLimiterExecutor;
import org.apache.shenyu.plugin.resilience4j.factory.Resilience4JRegistryFactory;
import org.apache.shenyu.plugin.resilience4j.handler.Resilience4JHandler;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.MethodOrderer;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.TestMethodOrder;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.context.ApplicationContext;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.http.HttpStatus;
import org.springframework.http.HttpStatusCode;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.time.Duration;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Consumer;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.RETURNS_DEEP_STUBS;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.any;

/**
 * Resilience4J plugin test.
 */
@ExtendWith(MockitoExtension.class)
@TestMethodOrder(MethodOrderer.Alphanumeric.class)
public final class Resilience4JPluginTest {

    private static final String HANDLER = "{\"limitForPeriod\":\"1\",\"limitRefreshPeriod\":\"2000\",\"timeoutDurationRate\":\"500\",\"circuitEnable\":\"0\","
            + "\"failureRateThreshold\":\"50\",\"fallbackUri\":\"\",\"minimumNumberOfCalls\":\"50\","
            + "\"permittedNumberOfCallsInHalfOpenState\":\"1\",\"slidingWindowSize\":\"100\",\"slidingWindowType\":\"0\","
            + "\"timeoutDuration\":\"20000000\",\"waitIntervalFunctionInOpenState\":\"100000\"}";

    private static final int MARKER_LIMIT_FOR_PERIOD = 7;

    private static final int PREVIOUS_LIMIT_FOR_PERIOD = 3;

    private static final int UPDATED_LIMIT_FOR_PERIOD = 7;

    private static final int NON_STANDARD_STATUS = 520;

    private static final String RESILIENCE4J_FALLBACK_URI = "/fallback/resilience4j";

    @Mock
    private ShenyuPluginChain chain;

    private ServerWebExchange exchange;

    private Resilience4JPlugin resilience4JPlugin;

    private RateLimiter rateLimiter;

    private CircuitBreaker circuitBreaker;

    private final Resilience4JHandler handler = new Resilience4JHandler();

    @BeforeEach
    public void setup() {
        rateLimiter = mock(RateLimiter.class, RETURNS_DEEP_STUBS);
        circuitBreaker = mock(CircuitBreaker.class, RETURNS_DEEP_STUBS);
        ShenyuContext context = mock(ShenyuContext.class);
        exchange = MockServerWebExchange.from(MockServerHttpRequest.get("localhost").build());
        exchange.getAttributes().put(Constants.CONTEXT, context);
    }

    @Test
    public void normalTest() {
        RateLimiterExecutor rateLimiterExecutor = mock(RateLimiterExecutor.class);
        when(rateLimiterExecutor.run(any(), any(), any())).thenReturn(Mono.empty());
        resilience4JPlugin = new Resilience4JPlugin(new CombinedExecutor(), rateLimiterExecutor);
        RuleData data = mock(RuleData.class);
        data.setSelectorId("SHENYU");
        data.setId("SHENYU");
        Resilience4JHandle resilience4JHandle = GsonUtils.getGson().fromJson(HANDLER, Resilience4JHandle.class);
        Resilience4JHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(data), resilience4JHandle);
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        SelectorData selectorData = mock(SelectorData.class);
        StepVerifier.create(resilience4JPlugin.doExecute(exchange, chain, selectorData, data)).expectSubscription().verifyComplete();
    }

    @Test
    @SuppressWarnings({"rawtypes", "unchecked"})
    public void rateLimiterTest() {
        RuleData data = mock(RuleData.class);
        data.setSelectorId("SHENYU");
        data.setId("SHENYU");
        Resilience4JHandle resilience4JHandle = GsonUtils.getGson().fromJson(HANDLER, Resilience4JHandle.class);
        Resilience4JHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(data), resilience4JHandle);
        CombinedExecutor combinedExecutor = mock(CombinedExecutor.class);
        resilience4JPlugin = new Resilience4JPlugin(combinedExecutor, new RateLimiterExecutor());
        Mono mono = Mono.error(RequestNotPermitted.createRequestNotPermitted(rateLimiter)).onErrorResume(Mono::error);
        when(chain.execute(exchange)).thenReturn(mono);
        SelectorData selectorData = mock(SelectorData.class);
        StepVerifier.create(resilience4JPlugin.doExecute(exchange, chain, selectorData, data)).expectSubscription().expectError().verify();
    }

    @Test
    @SuppressWarnings({"rawtypes", "unchecked"})
    public void circuitBreakerTest() {
        RuleData data = mock(RuleData.class);
        data.setSelectorId("SHENYU");
        data.setId("SHENYU");
        Resilience4JHandle resilience4JHandle = GsonUtils.getGson().fromJson(HANDLER, Resilience4JHandle.class);
        Resilience4JHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(data), resilience4JHandle);
        CombinedExecutor combinedExecutor = new CombinedExecutor();
        resilience4JPlugin = new Resilience4JPlugin(combinedExecutor, new RateLimiterExecutor());
        Mono mono = Mono.error(CallNotPermittedException.createCallNotPermittedException(circuitBreaker)).onErrorResume(throwable -> {
            if (throwable instanceof CallNotPermittedException) {
                exchange.getResponse().setStatusCode(HttpStatus.INTERNAL_SERVER_ERROR);
            }
            return Mono.error(throwable);
        });
        when(chain.execute(exchange)).thenReturn(mono);
        when(data.getSelectorId()).thenReturn("circuitBreaker");
        when(data.getId()).thenReturn("ruleData");
        Resilience4JHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(data), resilience4JHandle);
        SelectorData selectorData = mock(SelectorData.class);
        StepVerifier.create(resilience4JPlugin.doExecute(exchange, chain, selectorData, data))
                .expectSubscription()
                .expectError()
                .verify();
        assertEquals(HttpStatus.INTERNAL_SERVER_ERROR, exchange.getResponse().getStatusCode());
    }

    @Test
    public void nonContinuedSelectorDefaultRuleTest() {
        SelectorData selectorData = setUpNonContinuedSelector("nonContinuedSelector");
        RuleData defaultRule = defaultRuleOf(selectorData);
        try {
            StepVerifier.create(resilience4JPlugin.doExecute(exchange, chain, selectorData, defaultRule)).expectSubscription().verifyComplete();
        } finally {
            handler.removeSelector(selectorData);
        }
    }

    @Test
    public void nonContinuedSelectorDefaultRuleRejectsOverLimitTest() {
        ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        when(context.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(context);
        SelectorData selectorData = setUpNonContinuedSelector("nonContinuedLimitedSelector");
        RuleData defaultRule = defaultRuleOf(selectorData);
        String key = CacheKeyUtils.INST.getKey(defaultRule);
        try {
            StepVerifier.create(resilience4JPlugin.doExecute(exchange, chain, selectorData, defaultRule)).expectSubscription().verifyComplete();
            // the first request registered the limiter, so the registry returns it whatever config is passed here
            RateLimiter limiter = Resilience4JRegistryFactory.rateLimiter(key, RateLimiterConfig.ofDefaults());
            RateLimiterConfig config = limiter.getRateLimiterConfig();
            assertEquals(Constants.LIMIT_FOR_PERIOD, config.getLimitForPeriod());
            assertEquals(Duration.ofMillis(Constants.LIMIT_REFRESH_PERIOD), config.getLimitRefreshPeriod());
            assertEquals(Duration.ofMillis(Constants.TIMEOUT_DURATION_RATE), config.getTimeoutDuration());
            // reserve every permit up to twice the timeout ahead, then restore the timeout: the next free permit stays
            // more than one timeout away, so the next request is rejected even if it arrives up to one timeout later
            limiter.changeTimeoutDuration(Duration.ofMillis(2L * Constants.TIMEOUT_DURATION_RATE));
            long reserved = 0;
            while (limiter.reservePermission() >= 0) {
                reserved++;
            }
            limiter.changeTimeoutDuration(config.getTimeoutDuration());
            assertTrue(reserved >= Constants.LIMIT_FOR_PERIOD - 1);
            StepVerifier.create(resilience4JPlugin.doExecute(exchange, chain, selectorData, defaultRule)).expectSubscription().verifyComplete();
            assertEquals(HttpStatus.TOO_MANY_REQUESTS, exchange.getResponse().getStatusCode());
        } finally {
            handler.removeSelector(selectorData);
            SpringBeanUtils.getInstance().setApplicationContext(null);
        }
    }

    @Test
    public void removeSelectorClearsDefaultRuleLimiterTest() {
        assertDefaultRuleLimiterClearedBy("removedNonContinuedSelector", handler::removeSelector);
    }

    @Test
    public void continuedSelectorUpdateClearsDefaultRuleLimiterTest() {
        assertDefaultRuleLimiterClearedBy("continuedAfterUpdateSelector", selectorData -> {
            selectorData.setContinued(true);
            handler.handlerSelector(selectorData);
        });
    }

    @Test
    public void removeSelectorDuringRequestLeavesNoDefaultRuleLimiterTest() {
        assertNoDefaultRuleLimiterAfterChangeDuringRequest("removedDuringRequestSelector", handler::removeSelector);
    }

    @Test
    public void continuedSelectorUpdateDuringRequestLeavesNoDefaultRuleLimiterTest() {
        assertNoDefaultRuleLimiterAfterChangeDuringRequest("continuedDuringRequestSelector", selectorData -> {
            selectorData.setContinued(true);
            handler.handlerSelector(selectorData);
        });
    }

    @Test
    public void ruleUpdateDuringRequestRegistersLimiterOfNewHandleTest() {
        RuleData rule = ruleWithLimitForPeriod(PREVIOUS_LIMIT_FOR_PERIOD);
        handler.handlerRule(rule);
        String key = CacheKeyUtils.INST.getKey(rule);
        resilience4JPlugin = new Resilience4JPlugin(new CombinedExecutor(), new RateLimiterExecutor());
        // the rule is updated while the request is inside the plugin; before the per-key lock this was after
        // the previous handle had been read and before the executor registered a limiter built from it
        when(chain.execute(exchange)).thenAnswer(invocation -> {
            handler.handlerRule(ruleWithLimitForPeriod(UPDATED_LIMIT_FOR_PERIOD));
            return Mono.empty();
        });
        try {
            StepVerifier.create(resilience4JPlugin.doExecute(exchange, chain, mock(SelectorData.class), rule)).expectSubscription().verifyComplete();
            // the registry returns the limiter the request registered, whatever config is passed here
            RateLimiter registered = Resilience4JRegistryFactory.rateLimiter(key, RateLimiterConfig.ofDefaults());
            assertEquals(UPDATED_LIMIT_FOR_PERIOD, registered.getRateLimiterConfig().getLimitForPeriod());
        } finally {
            handler.removeRule(rule);
        }
    }

    @Test
    public void circuitBreakerFromCachedHandleTest() {
        // no handle JSON on the rule: the configuration can only come from the cached handle
        RuleData rule = new RuleData();
        rule.setSelectorId("combinedSelector");
        rule.setId("combinedRule");
        Resilience4JHandle resilience4JHandle = new Resilience4JHandle();
        resilience4JHandle.setCircuitEnable(Constants.CIRCUIT_ENABLE);
        resilience4JHandle.setFailureRateThreshold(37F);
        String key = CacheKeyUtils.INST.getKey(rule);
        Resilience4JHandler.CACHED_HANDLE.get().cachedHandle(key, resilience4JHandle);
        resilience4JPlugin = new Resilience4JPlugin(new CombinedExecutor(), new RateLimiterExecutor());
        when(chain.execute(exchange)).thenReturn(Mono.fromRunnable(() -> exchange.getResponse().setStatusCode(HttpStatus.OK)));
        SelectorData selectorData = mock(SelectorData.class);
        try {
            StepVerifier.create(resilience4JPlugin.doExecute(exchange, chain, selectorData, rule)).expectSubscription().verifyComplete();
            // the request registered the breaker, so the registry returns it whatever config is passed here
            CircuitBreaker registered = Resilience4JRegistryFactory.circuitBreaker(key, CircuitBreakerConfig.ofDefaults());
            assertEquals(37F, registered.getCircuitBreakerConfig().getFailureRateThreshold());
        } finally {
            Resilience4JHandler.CACHED_HANDLE.get().removeHandle(key);
            Resilience4JRegistryFactory.remove(key);
        }
    }

    @Test
    public void upstream500ReportsCircuitBreakerMetricTest() {
        RuleData rule = circuitRule("upstream500Selector", "upstream500Rule", RESILIENCE4J_FALLBACK_URI);
        AtomicReference<HttpStatusCode> observedStatus = new AtomicReference<>(HttpStatus.ACCEPTED);
        AtomicInteger circuitBreakerCounter = new AtomicInteger();
        exchange.getAttributes().put(Constants.METRICS_RESILIENCE4J, metricsCallback(observedStatus, circuitBreakerCounter));
        resilience4JPlugin = new Resilience4JPlugin(new CombinedExecutor(), new RateLimiterExecutor());
        when(chain.execute(exchange)).thenReturn(Mono.fromRunnable(
                () -> exchange.getResponse().setStatusCode(HttpStatus.INTERNAL_SERVER_ERROR)));
        try {
            StepVerifier.create(resilience4JPlugin.doExecute(exchange, chain, mock(SelectorData.class), rule))
                    .expectError(Resilience4JPlugin.CircuitBreakerStatusCodeException.class).verify();
            // the response status is still cleared for the downstream error handler, but the metric observes the failure
            assertNull(exchange.getResponse().getStatusCode());
            assertEquals(HttpStatus.INTERNAL_SERVER_ERROR, observedStatus.get());
            assertEquals(1, circuitBreakerCounter.get());
        } finally {
            cleanUpCircuitRule(rule);
        }
    }

    @Test
    public void upstream500WithFallbackUriReportsCircuitBreakerMetricTest() {
        RuleData rule = circuitRule("upstream500FallbackSelector", "upstream500FallbackRule", "http://localhost:8080/fallback");
        AtomicReference<HttpStatusCode> observedStatus = new AtomicReference<>(HttpStatus.ACCEPTED);
        AtomicInteger circuitBreakerCounter = new AtomicInteger();
        exchange.getAttributes().put(Constants.METRICS_RESILIENCE4J, metricsCallback(observedStatus, circuitBreakerCounter));
        resilience4JPlugin = new Resilience4JPlugin(new CombinedExecutor(), new RateLimiterExecutor());
        when(chain.execute(exchange)).thenReturn(Mono.fromRunnable(
                () -> exchange.getResponse().setStatusCode(HttpStatus.INTERNAL_SERVER_ERROR)));
        try {
            StepVerifier.create(resilience4JPlugin.doExecute(exchange, chain, mock(SelectorData.class), rule))
                    .expectError(Resilience4JPlugin.CircuitBreakerStatusCodeException.class).verify();
            assertEquals(HttpStatus.INTERNAL_SERVER_ERROR, observedStatus.get());
            assertEquals(1, circuitBreakerCounter.get());
        } finally {
            cleanUpCircuitRule(rule);
        }
    }

    @Test
    public void upstreamNonStandardStatusReportsCircuitBreakerMetricTest() {
        RuleData rule = circuitRule("upstreamRawStatusSelector", "upstreamRawStatusRule", RESILIENCE4J_FALLBACK_URI);
        AtomicReference<HttpStatusCode> observedStatus = new AtomicReference<>(HttpStatus.ACCEPTED);
        AtomicInteger circuitBreakerCounter = new AtomicInteger();
        exchange.getAttributes().put(Constants.METRICS_RESILIENCE4J, metricsCallback(observedStatus, circuitBreakerCounter));
        resilience4JPlugin = new Resilience4JPlugin(new CombinedExecutor(), new RateLimiterExecutor());
        when(chain.execute(exchange)).thenReturn(Mono.fromRunnable(
                () -> exchange.getResponse().setStatusCode(HttpStatusCode.valueOf(NON_STANDARD_STATUS))));
        try {
            StepVerifier.create(resilience4JPlugin.doExecute(exchange, chain, mock(SelectorData.class), rule))
                    .expectError(Resilience4JPlugin.CircuitBreakerStatusCodeException.class).verify();
            assertEquals(NON_STANDARD_STATUS, observedStatus.get().value());
            assertEquals(0, circuitBreakerCounter.get());
        } finally {
            cleanUpCircuitRule(rule);
        }
    }

    private static RuleData circuitRule(final String selectorId, final String ruleId, final String fallbackUri) {
        RuleData rule = new RuleData();
        rule.setSelectorId(selectorId);
        rule.setId(ruleId);
        Resilience4JHandle handle = new Resilience4JHandle();
        handle.setCircuitEnable(Constants.CIRCUIT_ENABLE);
        handle.setFallbackUri(fallbackUri);
        Resilience4JHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(rule), handle);
        return rule;
    }

    private static void cleanUpCircuitRule(final RuleData rule) {
        String key = CacheKeyUtils.INST.getKey(rule);
        Resilience4JHandler.CACHED_HANDLE.get().removeHandle(key);
        Resilience4JRegistryFactory.remove(key);
    }

    private static Consumer<HttpStatusCode> metricsCallback(final AtomicReference<HttpStatusCode> observedStatus,
                                                            final AtomicInteger circuitBreakerCounter) {
        return status -> {
            observedStatus.set(status);
            if (Objects.equals(HttpStatus.TOO_MANY_REQUESTS, status)
                    || Objects.equals(HttpStatus.INTERNAL_SERVER_ERROR, status)) {
                circuitBreakerCounter.incrementAndGet();
            }
        };
    }

    @Test
    public void combinedNullResponseStatusTriggersCircuitBreakerExceptionTest() {
        RuleData rule = cachedCircuitRule("combinedNullStatusSel", "rule1", null);
        String key = CacheKeyUtils.INST.getKey(rule);
        resilience4JPlugin = new Resilience4JPlugin(new CombinedExecutor(), new RateLimiterExecutor());
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        SelectorData selectorData = mock(SelectorData.class);
        try {
            StepVerifier.create(resilience4JPlugin.doExecute(exchange, chain, selectorData, rule))
                    .expectErrorSatisfies(throwable -> {
                        Resilience4JPlugin.CircuitBreakerStatusCodeException ex =
                                (Resilience4JPlugin.CircuitBreakerStatusCodeException) throwable;
                        assertEquals(HttpStatus.INTERNAL_SERVER_ERROR, ex.getStatusCode());
                    })
                    .verify();
            assertNull(exchange.getResponse().getStatusCode());
            assertNull(exchange.getResponse().getHeaders().getLocation());
        } finally {
            Resilience4JHandler.CACHED_HANDLE.get().removeHandle(key);
            Resilience4JRegistryFactory.remove(key);
        }
    }

    @Test
    public void combinedNon2xxStatusThrowsCircuitBreakerExceptionAndBypassesFallbackTest() {
        RuleData rule = cachedCircuitRule("combinedNon2xxSel", "rule1", "https://example.com/fallback");
        String key = CacheKeyUtils.INST.getKey(rule);
        resilience4JPlugin = new Resilience4JPlugin(new CombinedExecutor(), new RateLimiterExecutor());
        when(chain.execute(exchange)).thenReturn(Mono.fromRunnable(() -> exchange.getResponse().setStatusCode(HttpStatus.BAD_GATEWAY)));
        SelectorData selectorData = mock(SelectorData.class);
        try {
            StepVerifier.create(resilience4JPlugin.doExecute(exchange, chain, selectorData, rule))
                    .expectErrorSatisfies(throwable -> {
                        Resilience4JPlugin.CircuitBreakerStatusCodeException ex =
                                (Resilience4JPlugin.CircuitBreakerStatusCodeException) throwable;
                        assertEquals(HttpStatus.BAD_GATEWAY, ex.getStatusCode());
                    })
                    .verify();
            assertNull(exchange.getResponse().getStatusCode());
            assertNull(exchange.getResponse().getHeaders().getLocation());
        } finally {
            Resilience4JHandler.CACHED_HANDLE.get().removeHandle(key);
            Resilience4JRegistryFactory.remove(key);
        }
    }

    @Test
    public void fallbackNotifiesMetricsCallbackWithFinalStatusCodeTest() {
        RuleData rule = cachedCircuitRule("combinedMetricsFallbackSel", "rule1", "https://example.com/fallback");
        String key = CacheKeyUtils.INST.getKey(rule);
        resilience4JPlugin = new Resilience4JPlugin(new CombinedExecutor(), new RateLimiterExecutor());
        AtomicReference<HttpStatusCode> capturedStatus = new AtomicReference<>();
        Consumer<HttpStatusCode> metricsConsumer = capturedStatus::set;
        exchange.getAttributes().put(Constants.METRICS_RESILIENCE4J, metricsConsumer);
        when(chain.execute(exchange)).thenReturn(Mono.error(new RuntimeException("downstream error")));
        SelectorData selectorData = mock(SelectorData.class);
        try {
            StepVerifier.create(resilience4JPlugin.doExecute(exchange, chain, selectorData, rule))
                    .verifyComplete();
            assertEquals(HttpStatus.FOUND, exchange.getResponse().getStatusCode());
            assertEquals("https://example.com/fallback", exchange.getResponse().getHeaders().getLocation().toString());
            assertEquals(HttpStatus.FOUND, capturedStatus.get());
        } finally {
            Resilience4JHandler.CACHED_HANDLE.get().removeHandle(key);
            Resilience4JRegistryFactory.remove(key);
        }
    }

    @Test
    public void uncachedRulePassesThroughToChainTest() {
        CombinedExecutor combinedExecutor = mock(CombinedExecutor.class);
        RateLimiterExecutor rateLimiterExecutor = mock(RateLimiterExecutor.class);
        resilience4JPlugin = new Resilience4JPlugin(combinedExecutor, rateLimiterExecutor);
        RuleData uncachedRule = new RuleData();
        uncachedRule.setSelectorId("uncachedSel");
        uncachedRule.setId("uncachedRule");
        SelectorData selectorData = mock(SelectorData.class);
        exchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
        when(chain.execute(exchange)).thenReturn(Mono.empty());

        StepVerifier.create(resilience4JPlugin.doExecute(exchange, chain, selectorData, uncachedRule))
                .verifyComplete();
        verify(chain).execute(exchange);
        verify(combinedExecutor, never()).run(any(), any(), any());
        verify(rateLimiterExecutor, never()).run(any(), any(), any());
    }

    @Test
    public void rateLimiterOverLimitReturns429AndNotifiesMetricsTest() {
        final ApplicationContext previousContext = SpringBeanUtils.getInstance().getApplicationContext();
        ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        when(context.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(context);
        final RuleData rule = new RuleData();
        rule.setSelectorId("rateLimiterPluginSel");
        rule.setId("rateLimiterPluginRule");
        Resilience4JHandle handle = new Resilience4JHandle();
        handle.setCircuitEnable(Constants.CIRCUIT_DISABLE);
        handle.setLimitForPeriod(1);
        handle.setLimitRefreshPeriod(60_000);
        handle.setTimeoutDurationRate(0);
        final String key = CacheKeyUtils.INST.getKey(rule);
        Resilience4JHandler.CACHED_HANDLE.get().cachedHandle(key, handle);
        resilience4JPlugin = new Resilience4JPlugin(new CombinedExecutor(), new RateLimiterExecutor());
        final AtomicInteger upstreamSubscriptions = new AtomicInteger(0);
        when(chain.execute(any())).thenReturn(Mono.fromRunnable(upstreamSubscriptions::incrementAndGet));
        final SelectorData selectorData = mock(SelectorData.class);
        try {
            StepVerifier.create(resilience4JPlugin.doExecute(exchange, chain, selectorData, rule))
                    .verifyComplete();
            assertEquals(1, upstreamSubscriptions.get());

            MockServerWebExchange secondExchange = MockServerWebExchange.from(MockServerHttpRequest.get("localhost").build());
            secondExchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
            AtomicReference<HttpStatusCode> capturedStatus = new AtomicReference<>();
            Consumer<HttpStatusCode> metricsConsumer = capturedStatus::set;
            secondExchange.getAttributes().put(Constants.METRICS_RESILIENCE4J, metricsConsumer);

            StepVerifier.create(resilience4JPlugin.doExecute(secondExchange, chain, selectorData, rule))
                    .verifyComplete();
            assertEquals(1, upstreamSubscriptions.get());
            assertEquals(HttpStatus.TOO_MANY_REQUESTS, secondExchange.getResponse().getStatusCode());
            assertEquals(HttpStatus.TOO_MANY_REQUESTS, capturedStatus.get());
            DefaultShenyuEntity entity = GsonUtils.getInstance().fromJson(
                    secondExchange.getResponse().getBodyAsString().block(), DefaultShenyuEntity.class);
            assertEquals(ShenyuResultEnum.TOO_MANY_REQUESTS.getCode(), entity.getCode());
            assertEquals(ShenyuResultEnum.TOO_MANY_REQUESTS.getMsg(), entity.getMessage());
        } finally {
            Resilience4JHandler.CACHED_HANDLE.get().removeHandle(key);
            Resilience4JRegistryFactory.remove(key);
            SpringBeanUtils.getInstance().setApplicationContext(previousContext);
        }
    }

    private void assertDefaultRuleLimiterClearedBy(final String selectorId, final Consumer<SelectorData> selectorChange) {
        SelectorData selectorData = setUpNonContinuedSelector(selectorId);
        RuleData defaultRule = defaultRuleOf(selectorData);
        String key = CacheKeyUtils.INST.getKey(defaultRule);
        try {
            StepVerifier.create(resilience4JPlugin.doExecute(exchange, chain, selectorData, defaultRule)).expectSubscription().verifyComplete();
            RateLimiter registered = Resilience4JRegistryFactory.rateLimiter(key, RateLimiterConfig.ofDefaults());
            // the request registered it: the refresh period is the one of the default handle, not the resilience4j default
            assertEquals(Duration.ofMillis(Constants.LIMIT_REFRESH_PERIOD), registered.getRateLimiterConfig().getLimitRefreshPeriod());
            selectorChange.accept(selectorData);
            assertNull(Resilience4JHandler.CACHED_HANDLE.get().obtainHandle(key));
            // a leaked limiter would be returned as is, a removed one is created again
            assertNotSame(registered, Resilience4JRegistryFactory.rateLimiter(key, RateLimiterConfig.ofDefaults()));
        } finally {
            handler.removeSelector(selectorData);
        }
    }

    private void assertNoDefaultRuleLimiterAfterChangeDuringRequest(final String selectorId, final Consumer<SelectorData> selectorChange) {
        SelectorData selectorData = registerNonContinuedSelector(selectorId);
        RuleData defaultRule = defaultRuleOf(selectorData);
        String key = CacheKeyUtils.INST.getKey(defaultRule);
        // the change lands while the request is inside the plugin; before the per-key lock this was after
        // the default handle had been read and before the executor registered the limiter of the default rule
        when(chain.execute(exchange)).thenAnswer(invocation -> {
            selectorChange.accept(selectorData);
            return Mono.empty();
        });
        try {
            StepVerifier.create(resilience4JPlugin.doExecute(exchange, chain, selectorData, defaultRule)).expectSubscription().verifyComplete();
            assertNull(Resilience4JHandler.CACHED_HANDLE.get().obtainHandle(key));
            // a limiter registered after the change would be returned as is; with none left the marker config is used
            RateLimiterConfig marker = RateLimiterConfig.custom().limitForPeriod(MARKER_LIMIT_FOR_PERIOD).build();
            assertEquals(MARKER_LIMIT_FOR_PERIOD, Resilience4JRegistryFactory.rateLimiter(key, marker).getRateLimiterConfig().getLimitForPeriod());
        } finally {
            handler.removeSelector(selectorData);
        }
    }

    private SelectorData setUpNonContinuedSelector(final String selectorId) {
        SelectorData selectorData = registerNonContinuedSelector(selectorId);
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        return selectorData;
    }

    private SelectorData registerNonContinuedSelector(final String selectorId) {
        SelectorData selectorData = SelectorData.builder().id(selectorId).continued(false).build();
        handler.handlerSelector(selectorData);
        resilience4JPlugin = new Resilience4JPlugin(new CombinedExecutor(), new RateLimiterExecutor());
        return selectorData;
    }

    private static RuleData ruleWithLimitForPeriod(final int limitForPeriod) {
        RuleData rule = new RuleData();
        rule.setSelectorId("updatedDuringRequestSelector");
        rule.setId("updatedDuringRequestRule");
        rule.setHandle("{\"limitForPeriod\":\"" + limitForPeriod + "\"}");
        return rule;
    }

    private static RuleData defaultRuleOf(final SelectorData selectorData) {
        // AbstractShenyuPlugin passes a synthetic default rule without a handle for a non-continued selector
        RuleData defaultRule = new RuleData();
        defaultRule.setSelectorId(selectorData.getId());
        defaultRule.setId(Constants.DEFAULT_RULE);
        return defaultRule;
    }

    private static RuleData cachedCircuitRule(final String selectorId, final String ruleId, final String fallbackUri) {
        RuleData rule = new RuleData();
        rule.setSelectorId(selectorId);
        rule.setId(ruleId);
        Resilience4JHandle handle = new Resilience4JHandle();
        handle.setCircuitEnable(Constants.CIRCUIT_ENABLE);
        handle.setFallbackUri(fallbackUri);
        Resilience4JHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(rule), handle);
        return rule;
    }
}
