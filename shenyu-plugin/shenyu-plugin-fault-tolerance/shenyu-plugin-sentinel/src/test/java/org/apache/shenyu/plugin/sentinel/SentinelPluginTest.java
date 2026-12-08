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

package org.apache.shenyu.plugin.sentinel;

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.SentinelHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.metrics.MetricsPlugin;
import org.apache.shenyu.plugin.metrics.constant.LabelNames;
import org.apache.shenyu.plugin.metrics.reporter.MetricsReporter;
import org.apache.shenyu.plugin.metrics.spi.MetricsRegister;
import org.apache.shenyu.plugin.sentinel.fallback.SentinelFallbackHandler;
import org.apache.shenyu.plugin.sentinel.handler.SentinelRuleHandle;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.http.HttpStatus;
import org.springframework.http.HttpStatusCode;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Hooks;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.net.InetSocketAddress;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.function.Consumer;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class SentinelPluginTest {

    private SentinelPlugin sentinelPlugin;

    private ServerWebExchange exchange;

    private SelectorData selectorData;

    @Mock
    private SentinelRuleHandle sentinelRuleHandle;

    @Mock
    private SentinelFallbackHandler sentinelFallbackHandler;

    @Mock
    private ShenyuPluginChain chain;

    @BeforeEach
    public void setUp() {
        this.chain = mock(ShenyuPluginChain.class);
        this.selectorData = mock(SelectorData.class);
        this.exchange = MockServerWebExchange.from(MockServerHttpRequest.get("localhost")
                .remoteAddress(new InetSocketAddress(8090))
                .build());
        sentinelFallbackHandler = new SentinelFallbackHandler();
        sentinelRuleHandle = new SentinelRuleHandle();
        ShenyuContext context = mock(ShenyuContext.class);
        exchange.getAttributes().put(Constants.CONTEXT, context);
        when(chain.execute(exchange)).thenReturn(Mono.empty());

        ConfigurableApplicationContext applicationContext = mock(ConfigurableApplicationContext.class);
        SpringBeanUtils.getInstance().setApplicationContext(applicationContext);
        when(applicationContext.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());

        sentinelPlugin = new SentinelPlugin(sentinelFallbackHandler);
    }

    /**
     * Test Sentinel Flow.
     */
    @Test
    public void testSentinelPluginFlowException() {
        RuleData data = new RuleData();
        data.setSelectorId("sentinel");
        data.setName("testSentinelPluginFlowException");
        SentinelHandle sentinelHandle = new SentinelHandle();
        sentinelHandle.setFlowRuleEnable(1);
        sentinelHandle.setFlowRuleCount(0);
        sentinelHandle.setFlowRuleGrade(1);
        sentinelHandle.setFlowRuleControlBehavior(0);
        sentinelHandle.setDegradeRuleEnable(0);
        sentinelHandle.setDegradeRuleCount(1d);
        sentinelHandle.setDegradeRuleGrade(1);
        sentinelHandle.setDegradeRuleTimeWindow(10);
        sentinelHandle.setDegradeRuleMinRequestAmount(5);
        sentinelHandle.setDegradeRuleStatIntervals(10);
        sentinelHandle.setDegradeRuleSlowRatioThreshold(0.5d);
        data.setHandle(GsonUtils.getGson().toJson(sentinelHandle));
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        sentinelRuleHandle.handlerRule(data);
        StepVerifier.create(sentinelPlugin.doExecute(exchange, chain, selectorData, data))
                .expectSubscription().verifyComplete();

        // remove rule
        sentinelRuleHandle.removeRule(data);
    }

    /**
     * Test chain.execute doOnSuccess return HttpStatus.OK.
     */
    @Test
    public void testSentinelPluginHttpStatusOK() {
        RuleData data = new RuleData();
        data.setSelectorId("sentinel");
        data.setName("testSentinelPluginNullPointException");
        SentinelHandle sentinelHandle = new SentinelHandle();
        sentinelHandle.setFlowRuleEnable(1);
        sentinelHandle.setFlowRuleCount(10);
        sentinelHandle.setFlowRuleGrade(0);
        sentinelHandle.setFlowRuleControlBehavior(0);
        sentinelHandle.setDegradeRuleCount(2d);
        sentinelHandle.setDegradeRuleGrade(2);
        sentinelHandle.setDegradeRuleTimeWindow(5);
        sentinelHandle.setDegradeRuleMinRequestAmount(5);
        sentinelHandle.setDegradeRuleStatIntervals(10);
        sentinelHandle.setDegradeRuleSlowRatioThreshold(0.5d);
        data.setHandle(GsonUtils.getGson().toJson(sentinelHandle));
        sentinelRuleHandle.handlerRule(data);

        Mono mono = Mono.empty().doOnSuccess(v -> exchange.getResponse().setStatusCode(HttpStatus.OK));
        when(chain.execute(exchange)).thenReturn(mono);
        StepVerifier.create(sentinelPlugin.doExecute(exchange, chain, selectorData, data))
                .expectSubscription().verifyComplete();

        // remove rule
        sentinelRuleHandle.removeRule(data);
    }

    /**
     * Test chain.execute doOnSuccess return other status.
     */
    @Test
    public void testSentinelPluginNotHttpStatusOK() {
        RuleData data = new RuleData();
        data.setSelectorId("sentinel");
        data.setName("testSentinelPluginNullPointException");
        SentinelHandle sentinelHandle = new SentinelHandle();
        sentinelHandle.setFlowRuleEnable(1);
        sentinelHandle.setFlowRuleCount(10);
        sentinelHandle.setFlowRuleGrade(0);
        sentinelHandle.setFlowRuleControlBehavior(0);
        sentinelHandle.setDegradeRuleCount(2d);
        sentinelHandle.setDegradeRuleGrade(2);
        sentinelHandle.setDegradeRuleTimeWindow(5);
        sentinelHandle.setDegradeRuleMinRequestAmount(5);
        sentinelHandle.setDegradeRuleStatIntervals(10);
        sentinelHandle.setDegradeRuleSlowRatioThreshold(0.5d);
        data.setHandle(GsonUtils.getGson().toJson(sentinelHandle));
        sentinelRuleHandle.handlerRule(data);

        Mono mono = Mono.empty().doOnSuccess(v -> exchange.getResponse().setStatusCode(HttpStatus.TOO_MANY_REQUESTS));
        when(chain.execute(exchange)).thenReturn(mono);
        StepVerifier.create(sentinelPlugin.doExecute(exchange, chain, selectorData, data)).expectComplete().verify();

        // remove rule
        sentinelRuleHandle.removeRule(data);
    }

    /**
     * Test non-standard and standard upstream error status codes preserve the upstream response.
     *
     * @param statusCode upstream HTTP status code
     */
    @ParameterizedTest
    @ValueSource(ints = {499, 520, 502})
    public void testSentinelPluginNonStandardStatus(final int statusCode) {
        RuleData data = upstreamErrorRule("testSentinelPluginNonStandardStatus");
        AtomicBoolean responseWritten = new AtomicBoolean(false);
        HttpStatusCode expectedStatus = HttpStatusCode.valueOf(statusCode);
        respondWith(expectedStatus, responseWritten);

        try {
            StepVerifier.create(sentinelPlugin.doExecute(exchange, chain, selectorData, data))
                    .expectSubscription().verifyComplete();
            assertEquals(expectedStatus, exchange.getResponse().getStatusCode());
            assertTrue(responseWritten.get());
            assertNull(exchange.getResponse().getHeaders().getLocation());
        } finally {
            sentinelRuleHandle.removeRule(data);
        }
    }

    /**
     * Test a successful upstream status code without an HttpStatus constant passes through without the fallback.
     */
    @Test
    public void testSentinelPluginNonStandardSuccessStatus() {
        RuleData data = upstreamErrorRule("testSentinelPluginNonStandardSuccessStatus");
        AtomicBoolean responseWritten = new AtomicBoolean(false);
        HttpStatusCode expectedStatus = HttpStatusCode.valueOf(299);
        respondWith(expectedStatus, responseWritten);

        try {
            StepVerifier.create(sentinelPlugin.doExecute(exchange, chain, selectorData, data))
                    .expectSubscription().verifyComplete();
            assertEquals(expectedStatus, exchange.getResponse().getStatusCode());
            // only the fallback handler subscribes to the stored response here, so the flag stays unset
            assertFalse(responseWritten.get());
            assertNull(exchange.getResponse().getHeaders().getLocation());
        } finally {
            sentinelRuleHandle.removeRule(data);
        }
    }

    /**
     * The Metrics plugin's Sentinel callback accepts every status code Sentinel passes to it.
     *
     * @param statusCode upstream HTTP status code
     */
    @ParameterizedTest
    @ValueSource(ints = {499, 520, 502})
    public void testMetricsSentinelCallbackAcceptsUpstreamStatus(final int statusCode) {
        RuleData data = upstreamErrorRule("testMetricsSentinelCallbackAcceptsUpstreamStatus");
        HttpStatusCode expectedStatus = HttpStatusCode.valueOf(statusCode);
        respondWith(expectedStatus, new AtomicBoolean(false));
        MetricsRegister metricsRegister = mock(MetricsRegister.class);
        List<Throwable> dropped = new CopyOnWriteArrayList<>();

        try {
            MetricsReporter.register(metricsRegister);
            // Sentinel calls the Metrics callback in doFinally, where Reactor drops anything it throws.
            Hooks.onErrorDropped(dropped::add);
            StepVerifier.create(new MetricsPlugin().execute(exchange, sentinelChain(data)))
                    .expectSubscription().verifyComplete();
            assertEquals(expectedStatus, exchange.getResponse().getStatusCode());
            assertTrue(dropped.isEmpty(), () -> "Sentinel dropped " + dropped);
            verify(metricsRegister, never()).counterIncrement(eq(LabelNames.SENTINEL_REQUEST_RESTRICT_TOTAL), any(), anyLong());
            verify(metricsRegister, never()).counterIncrement(eq(LabelNames.SENTINEL_REQUEST_CIRCUITBREAKER_TOTAL), any(), anyLong());
        } finally {
            Hooks.resetOnErrorDropped();
            MetricsReporter.clean();
            sentinelRuleHandle.removeRule(data);
        }
    }

    /**
     * The Metrics plugin's Sentinel callback still counts a request that Sentinel rejects.
     */
    @Test
    public void testMetricsSentinelCallbackCountsFlowLimitedRequest() {
        RuleData data = new RuleData();
        data.setSelectorId("sentinel");
        data.setName("testMetricsSentinelCallbackCountsFlowLimitedRequest");
        SentinelHandle sentinelHandle = new SentinelHandle();
        sentinelHandle.setFlowRuleEnable(1);
        sentinelHandle.setFlowRuleCount(0);
        sentinelHandle.setFlowRuleGrade(1);
        sentinelHandle.setFlowRuleControlBehavior(0);
        sentinelHandle.setDegradeRuleEnable(0);
        // without a fallback URI Sentinel answers the rejection itself with 429
        sentinelHandle.setFallbackUri("");
        data.setHandle(GsonUtils.getGson().toJson(sentinelHandle));
        sentinelRuleHandle.handlerRule(data);
        MetricsRegister metricsRegister = mock(MetricsRegister.class);

        try {
            MetricsReporter.register(metricsRegister);
            StepVerifier.create(new MetricsPlugin().execute(exchange, sentinelChain(data)))
                    .expectSubscription().verifyComplete();
            assertEquals(HttpStatus.TOO_MANY_REQUESTS, exchange.getResponse().getStatusCode());
            verify(metricsRegister).counterIncrement(LabelNames.SENTINEL_REQUEST_RESTRICT_TOTAL, null, 1L);
        } finally {
            MetricsReporter.clean();
            sentinelRuleHandle.removeRule(data);
        }
    }

    /**
     * The HttpStatus constructor stays available for code compiled against it.
     *
     * @throws ReflectiveOperationException if the constructor is missing
     */
    @Test
    public void testSentinelFallbackExceptionKeepsHttpStatusConstructor() throws ReflectiveOperationException {
        SentinelPlugin.SentinelFallbackException exception = SentinelPlugin.SentinelFallbackException.class
                .getConstructor(HttpStatus.class).newInstance(HttpStatus.BAD_GATEWAY);
        assertEquals(HttpStatus.BAD_GATEWAY, exception.getStatusCode());
        assertEquals(HttpStatusCode.valueOf(520),
                new SentinelPlugin.SentinelFallbackException(HttpStatusCode.valueOf(520)).getStatusCode());
    }

    private RuleData upstreamErrorRule(final String name) {
        RuleData data = new RuleData();
        data.setSelectorId("sentinel");
        data.setName(name);
        SentinelHandle sentinelHandle = new SentinelHandle();
        sentinelHandle.setFlowRuleEnable(1);
        sentinelHandle.setFlowRuleCount(10);
        sentinelHandle.setFlowRuleGrade(0);
        sentinelHandle.setFlowRuleControlBehavior(0);
        sentinelHandle.setDegradeRuleCount(2d);
        sentinelHandle.setDegradeRuleGrade(2);
        sentinelHandle.setDegradeRuleTimeWindow(5);
        sentinelHandle.setDegradeRuleMinRequestAmount(5);
        sentinelHandle.setDegradeRuleStatIntervals(10);
        sentinelHandle.setDegradeRuleSlowRatioThreshold(0.5d);
        data.setHandle(GsonUtils.getGson().toJson(sentinelHandle));
        sentinelRuleHandle.handlerRule(data);
        return data;
    }

    private void respondWith(final HttpStatusCode status, final AtomicBoolean responseWritten) {
        when(chain.execute(exchange)).thenReturn(Mono.defer(() -> {
            exchange.getResponse().setStatusCode(status);
            exchange.getAttributes().put(Constants.RESPONSE_MONO, Mono.fromRunnable(() -> responseWritten.set(true)));
            Consumer<HttpStatusCode> consumer = exchange.getAttribute(Constants.WATCHER_HTTP_STATUS);
            if (Objects.nonNull(consumer)) {
                consumer.accept(exchange.getResponse().getStatusCode());
            }
            return Mono.empty();
        }));
    }

    private ShenyuPluginChain sentinelChain(final RuleData rule) {
        ShenyuPluginChain metricsChain = mock(ShenyuPluginChain.class);
        when(metricsChain.execute(exchange)).thenReturn(Mono.defer(() -> sentinelPlugin.doExecute(exchange, chain, selectorData, rule)));
        return metricsChain;
    }

    @Test
    public void testNamed() {
        final String result = sentinelPlugin.named();
        assertEquals(PluginEnum.SENTINEL.getName(), result);
    }

    @Test
    public void testGetOrder() {
        final int result = sentinelPlugin.getOrder();
        assertEquals(PluginEnum.SENTINEL.getCode(), result);
    }
}
