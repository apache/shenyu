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

package org.apache.shenyu.plugin.cryptor.plugin;

import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.exception.ResponsiveException;
import org.apache.shenyu.plugin.api.result.DefaultShenyuEntity;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResultEnum;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.cryptor.handler.AbstractCryptorPluginDataHandler;
import org.apache.shenyu.plugin.cryptor.handler.CryptorRequestPluginDataHandler;
import org.apache.shenyu.plugin.cryptor.handler.CryptorRuleHandler;
import org.apache.shenyu.plugin.cryptor.strategy.AesStrategy;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.EnumSource;
import org.springframework.context.ApplicationContext;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.util.Base64;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Test case for {@link AbstractCryptorPlugin}.
 *
 * <p>The base class is exercised through a plugin which only reports what the base class hands over
 * to it, so that the lookup, the validation and the conversion of the rule handle are covered
 * independently of {@link CryptorRequestPlugin} and {@link CryptorResponsePlugin}.</p>
 */
class AbstractCryptorPluginTest {

    private static final String SELECTOR_ID = "cryptor-plugin-selector";

    private static final String RULE_ID = "cryptor-plugin-rule";

    private static final String RULE_HANDLE_KEY = CacheKeyUtils.INST.getKey(SELECTOR_ID, RULE_ID);

    private static final String AES_KEY = Base64.getEncoder()
            .encodeToString("0123456789abcdef".getBytes(StandardCharsets.UTF_8));

    private final ShenyuPluginChain chain = mock(ShenyuPluginChain.class);

    private final CryptorRequestPluginDataHandler dataHandler = new CryptorRequestPluginDataHandler();

    private RuleData ruleData;

    private SelectorData selectorData;

    private MockServerWebExchange exchange;

    private StubCryptorPlugin plugin;

    @BeforeEach
    void setUp() {
        this.ruleData = rule(null);
        this.selectorData = new SelectorData();
        this.selectorData.setId(SELECTOR_ID);
        this.exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/cryptor").build());
        this.plugin = spy(new StubCryptorPlugin(ShenyuResultEnum.CRYPTOR_REQUEST_ERROR_CONFIGURATION));
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        when(applicationContext.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(applicationContext);
    }

    @AfterEach
    void tearDown() {
        AbstractCryptorPluginDataHandler.CACHED_HANDLE.get().removeHandle(RULE_HANDLE_KEY);
        SpringBeanUtils.getInstance().setApplicationContext(null);
    }

    @Test
    void shouldPassTheRequestToTheChainWhenTheRuleHasNoHandle() {
        // a mono of its own, so that the result can be told apart from any other empty mono
        Mono<Void> chainResult = Mono.defer(Mono::empty);
        when(chain.execute(exchange)).thenReturn(chainResult);
        assertNull(AbstractCryptorPluginDataHandler.CACHED_HANDLE.get().obtainHandle(RULE_HANDLE_KEY));

        Mono<Void> result = plugin.doExecute(exchange, chain, selectorData, ruleData);

        assertSame(chainResult, result);
        verify(chain).execute(exchange);
        verify(plugin, never()).doExecute0(any(), any(), any(), any(), any());
    }

    @ParameterizedTest
    @EnumSource(value = ShenyuResultEnum.class, names = {"CRYPTOR_REQUEST_ERROR_CONFIGURATION", "CRYPTOR_RESPONSE_ERROR_CONFIGURATION"})
    void shouldAnswerWithTheErrorOfThePluginWhenTheHandleIsInvalid(final ShenyuResultEnum errorEnum) {
        this.plugin = spy(new StubCryptorPlugin(errorEnum));
        // the way is missing, so the handle is invalid
        dataHandler.handlerRule(rule("{\"strategyName\":\"aes\",\"fieldNames\":\"name\",\"decryptKey\":\"key\"}"));

        StepVerifier.create(plugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();

        DefaultShenyuEntity error = writtenError();
        assertEquals(errorEnum.getCode(), error.getCode());
        assertEquals(errorEnum.getMsg() + "[way]", error.getMessage());
        verify(plugin, never()).doExecute0(any(), any(), any(), any(), any());
        verifyNoInteractions(chain);
    }

    @ParameterizedTest
    @CsvSource(delimiter = '|', value = {
        "{\"strategyName\":\"aes\",\"fieldNames\":\"name\",\"decryptKey\":\"key\"}|way",
        "{\"way\":\"\",\"strategyName\":\"aes\",\"fieldNames\":\"name\",\"decryptKey\":\"key\"}|way",
        "{\"way\":\"decrypt\",\"fieldNames\":\"name\",\"decryptKey\":\"key\"}|strategyName",
        "{\"way\":\"decrypt\",\"strategyName\":\"aes\",\"decryptKey\":\"key\"}|fieldNames",
        "{\"way\":\"decrypt\",\"strategyName\":\"aes\",\"fieldNames\":\"name\"}|decryptKey",
        "{\"way\":\"encrypt\",\"strategyName\":\"aes\",\"fieldNames\":\"name\"}|encryptKey"
    })
    void shouldNameTheMissingPropertyOfAnInvalidHandle(final String handleJson, final String missingProperty) {
        dataHandler.handlerRule(rule(handleJson));

        StepVerifier.create(plugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();

        ShenyuResultEnum errorEnum = ShenyuResultEnum.CRYPTOR_REQUEST_ERROR_CONFIGURATION;
        DefaultShenyuEntity error = writtenError();
        assertEquals(errorEnum.getCode(), error.getCode());
        assertEquals(errorEnum.getMsg() + "[" + missingProperty + "]", error.getMessage());
        verify(plugin, never()).doExecute0(any(), any(), any(), any(), any());
        verifyNoInteractions(chain);
    }

    @Test
    void shouldHandTheCachedHandleToThePluginWhenTheHandleIsValid() {
        dataHandler.handlerRule(rule(json(handle("decrypt", "name", "field"))));
        CryptorRuleHandler cachedHandle = AbstractCryptorPluginDataHandler.CACHED_HANDLE.get().obtainHandle(RULE_HANDLE_KEY);

        Mono<Void> result = plugin.doExecute(exchange, chain, selectorData, ruleData);

        verify(plugin).doExecute0(exchange, chain, selectorData, ruleData, cachedHandle);
        verifyNoInteractions(chain);
        StepVerifier.create(result).verifyComplete();
    }

    @ParameterizedTest
    @CsvSource(delimiter = '|', value = {
        "name||all",
        "one,two|field|all",
        "name|field|field"
    })
    void shouldApplyTheDefaultMapTypeBeforeThePluginRuns(final String fieldNames, final String mapType,
                                                         final String expectedMapType) {
        dataHandler.handlerRule(rule(json(handle("decrypt", fieldNames, mapType))));
        CryptorRuleHandler cachedHandle = AbstractCryptorPluginDataHandler.CACHED_HANDLE.get().obtainHandle(RULE_HANDLE_KEY);

        plugin.doExecute(exchange, chain, selectorData, ruleData);

        verify(plugin).doExecute0(exchange, chain, selectorData, ruleData, cachedHandle);
        assertEquals(expectedMapType, cachedHandle.getMapType());
    }

    @Test
    void shouldConvertTheConfiguredField() throws Exception {
        CryptorRuleHandler handle = handle("encrypt", "name", "field");
        String originalBody = "{\"name\":\"shenyu\",\"other\":\"untouched\"}";

        String converted = plugin.convert(originalBody, handle, exchange);

        assertEquals("shenyu", new AesStrategy().decrypt(AES_KEY, Base64.getDecoder().decode(converted)));
    }

    @Test
    void shouldLeaveAMissingFieldToThePlugin() {
        CryptorRuleHandler handle = handle("encrypt", "name", "field");
        String originalBody = "{\"other\":\"value\"}";
        doReturn("field-error").when(plugin).fieldErrorParse(originalBody, exchange);

        String converted = plugin.convert(originalBody, handle, exchange);

        assertEquals("field-error", converted);
        verify(plugin).fieldErrorParse(originalBody, exchange);
    }

    private DefaultShenyuEntity writtenError() {
        String body = exchange.getResponse().getBodyAsString().block();
        return GsonUtils.getInstance().fromJson(body, DefaultShenyuEntity.class);
    }

    private static String json(final CryptorRuleHandler handle) {
        return GsonUtils.getInstance().toJson(handle);
    }

    private static CryptorRuleHandler handle(final String way, final String fieldNames, final String mapType) {
        CryptorRuleHandler handle = CryptorRuleHandler.newInstance();
        handle.setStrategyName("aes");
        handle.setWay(way);
        handle.setFieldNames(fieldNames);
        handle.setMapType(mapType);
        handle.setDecryptKey(AES_KEY);
        handle.setEncryptKey(AES_KEY);
        return handle;
    }

    private static RuleData rule(final String handle) {
        RuleData ruleData = new RuleData();
        ruleData.setId(RULE_ID);
        ruleData.setSelectorId(SELECTOR_ID);
        ruleData.setHandle(handle);
        return ruleData;
    }

    /**
     * A cryptor plugin which answers with the error of the given plugin and leaves the request untouched.
     */
    private static final class StubCryptorPlugin extends AbstractCryptorPlugin {

        private final ShenyuResultEnum errorEnum;

        private StubCryptorPlugin(final ShenyuResultEnum errorEnum) {
            this.errorEnum = errorEnum;
        }

        @Override
        protected Mono<Void> doExecute0(final ServerWebExchange exchange, final ShenyuPluginChain chain,
                                        final SelectorData selector, final RuleData rule, final CryptorRuleHandler ruleHandle) {
            return Mono.empty();
        }

        @Override
        protected ShenyuResultEnum checkErrorEnum() {
            return errorEnum;
        }

        @Override
        protected String fieldErrorParse(final String originalBody, final ServerWebExchange exchange) {
            throw new ResponsiveException(errorEnum, exchange);
        }

        @Override
        public int getOrder() {
            return PluginEnum.CRYPTOR_REQUEST.getCode();
        }

        @Override
        public String named() {
            return PluginEnum.CRYPTOR_REQUEST.getName();
        }
    }
}
