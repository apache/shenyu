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

package org.apache.shenyu.plugin.logging.common;

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.plugin.api.RemoteAddressResolver;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.logging.common.collector.LogCollector;
import org.apache.shenyu.plugin.logging.common.config.GenericApiConfig;
import org.apache.shenyu.plugin.logging.common.config.GenericGlobalConfig;
import org.apache.shenyu.plugin.logging.common.entity.ShenyuRequestLog;
import org.apache.shenyu.plugin.logging.common.handler.AbstractLogPluginDataHandler;
import org.apache.shenyu.plugin.logging.desensitize.api.matcher.KeyWordMatch;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.context.ApplicationContext;
import org.springframework.context.support.GenericApplicationContext;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.time.LocalDateTime;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;

/**
 * Tests how the logging plugin reads the optional {@code maskStatus} rule handle field.
 */
public final class AbstractLoggingPluginMaskStatusTest {

    private static final String PLUGIN_ID = "mask-status-test";

    private final RecordingLogCollector collector = new RecordingLogCollector();

    private final TestLoggingPlugin plugin = new TestLoggingPlugin(collector);

    private final TestLogPluginDataHandler dataHandler = new TestLogPluginDataHandler(collector);

    private ApplicationContext previousContext;

    private GenericApplicationContext applicationContext;

    @BeforeEach
    public void setUp() {
        previousContext = SpringBeanUtils.getInstance().getApplicationContext();
        applicationContext = new GenericApplicationContext();
        applicationContext.registerBean(RemoteAddressResolver.class, () -> new RemoteAddressResolver() {
        });
        applicationContext.registerBean(DefaultShenyuResult.class);
        applicationContext.refresh();
        SpringBeanUtils.getInstance().setApplicationContext(applicationContext);
    }

    @AfterEach
    public void tearDown() {
        AbstractLogPluginDataHandler.getPluginGlobalConfigMap().remove(PLUGIN_ID);
        SpringBeanUtils.getInstance().setApplicationContext(previousContext);
        applicationContext.close();
    }

    @ParameterizedTest
    @ValueSource(strings = {"{\"keyword\":\"requestBody\"}", "{\"keyword\":\"requestBody\",\"maskStatus\":null}",
        "{\"keyword\":\"requestBody\",\"maskStatus\":false}"})
    public void testKeywordWithoutMaskingKeepsTheRequestAndSkipsDesensitize(final String handleJson) {
        RuleData rule = updateRuleHandle(handleJson);

        ShenyuRequestLog log = execute(rule);

        assertNotNull(log);
        assertEquals("hello", log.getRequestBody());
        assertEquals(0, collector.desensitizeCalls.get());
    }

    @Test
    public void testEnabledMaskStatusDesensitizes() {
        RuleData rule = updateRuleHandle("{\"keyword\":\"requestBody\",\"maskStatus\":true}");

        ShenyuRequestLog log = execute(rule);

        assertNotNull(log);
        assertEquals(1, collector.desensitizeCalls.get());
    }

    private RuleData updateRuleHandle(final String handleJson) {
        RuleData rule = new RuleData();
        rule.setId(PLUGIN_ID + "-rule");
        rule.setSelectorId(PLUGIN_ID + "-selector");
        rule.setHandle(handleJson);
        dataHandler.handlerRule(rule);
        return rule;
    }

    private ShenyuRequestLog execute(final RuleData rule) {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("http://localhost/mask-status")
                .remoteAddress(new InetSocketAddress("127.0.0.1", 8000)).contentType(MediaType.TEXT_PLAIN).body("hello"));
        ShenyuContext context = new ShenyuContext();
        context.setStartDateTime(LocalDateTime.now());
        exchange.getAttributes().put(Constants.CONTEXT, context);
        SelectorData selector = new SelectorData();
        selector.setId(PLUGIN_ID + "-selector");
        selector.setPluginId(PLUGIN_ID);
        AtomicReference<String> forwardedRequest = new AtomicReference<>();
        plugin.doExecute(exchange, decorated -> forward(decorated, forwardedRequest), selector, rule).block();
        assertEquals("hello", forwardedRequest.get());
        assertEquals("response", exchange.getResponse().getBodyAsString().block());
        return collector.log.get();
    }

    private Mono<Void> forward(final ServerWebExchange exchange, final AtomicReference<String> forwardedRequest) {
        return DataBufferUtils.join(exchange.getRequest().getBody()).doOnNext(buffer -> {
            forwardedRequest.set(buffer.toString(StandardCharsets.UTF_8));
            DataBufferUtils.release(buffer);
        }).then(Mono.defer(() -> {
            exchange.getResponse().setStatusCode(HttpStatus.CREATED);
            exchange.getResponse().getHeaders().setContentType(MediaType.TEXT_PLAIN);
            return exchange.getResponse().writeWith(Flux.just(exchange.getResponse().bufferFactory().wrap("response".getBytes(StandardCharsets.UTF_8))));
        }));
    }

    // Keep the handler's Singleton entry separate from production configuration classes.
    private static final class TestGlobalConfig extends GenericGlobalConfig {
    }

    private static final class TestLogPluginDataHandler extends AbstractLogPluginDataHandler<TestGlobalConfig, GenericApiConfig> {

        private final LogCollector<ShenyuRequestLog> collector;

        private TestLogPluginDataHandler(final LogCollector<ShenyuRequestLog> collector) {
            this.collector = collector;
        }

        @Override
        protected LogCollector<ShenyuRequestLog> logCollector() {
            return collector;
        }

        @Override
        protected void doRefreshConfig(final TestGlobalConfig globalLogConfig) {
        }

        @Override
        public String pluginNamed() {
            return PluginEnum.LOGGING_KAFKA.getName();
        }
    }

    private static final class TestLoggingPlugin extends AbstractLoggingPlugin<ShenyuRequestLog> {

        private final LogCollector<ShenyuRequestLog> collector;

        private TestLoggingPlugin(final LogCollector<ShenyuRequestLog> collector) {
            this.collector = collector;
        }

        @Override
        protected LogCollector<ShenyuRequestLog> logCollector() {
            return collector;
        }

        @Override
        protected PluginEnum pluginEnum() {
            return PluginEnum.LOGGING_KAFKA;
        }

        @Override
        protected ShenyuRequestLog doLogExecute(final ServerWebExchange exchange, final SelectorData selector, final RuleData rule) {
            return new ShenyuRequestLog();
        }
    }

    private static final class RecordingLogCollector implements LogCollector<ShenyuRequestLog> {

        private final AtomicReference<ShenyuRequestLog> log = new AtomicReference<>();

        private final AtomicInteger desensitizeCalls = new AtomicInteger();

        @Override
        public void start() {
        }

        @Override
        public void close() {
        }

        @Override
        public void desensitize(final ShenyuRequestLog requestLog, final KeyWordMatch keyWordMatch, final String desensitizeAlg) {
            desensitizeCalls.incrementAndGet();
        }

        @Override
        public void collect(final ShenyuRequestLog requestLog) {
            log.set(requestLog);
        }
    }
}
