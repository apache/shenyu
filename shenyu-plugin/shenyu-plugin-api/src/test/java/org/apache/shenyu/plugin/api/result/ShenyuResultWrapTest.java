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

package org.apache.shenyu.plugin.api.result;

import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.context.ApplicationContext;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;

import static org.junit.jupiter.api.Assertions.assertSame;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Tests delegation to the configured ShenYu result for the remaining overloads.
 */
@ExtendWith(MockitoExtension.class)
class ShenyuResultWrapTest {

    @Mock
    private ConfigurableApplicationContext applicationContext;

    @Mock
    private ShenyuResult<Object> shenyuResult;

    private ApplicationContext previousApplicationContext;

    @BeforeEach
    void setUp() {
        previousApplicationContext = SpringBeanUtils.getInstance().getApplicationContext();
        when(applicationContext.getBean(ShenyuResult.class)).thenReturn(shenyuResult);
        SpringBeanUtils.getInstance().setApplicationContext(applicationContext);
    }

    @AfterEach
    void tearDown() {
        SpringBeanUtils.getInstance().setApplicationContext(previousApplicationContext);
    }

    @Test
    void testReturnsConfiguredShenyuResult() {
        assertSame(shenyuResult, ShenyuResultWrap.shenyuResult());
    }

    @Test
    void testErrorWithExchangeAndEnumPreservesMetadataAndData() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/error"));
        Object data = new Object();
        Object expected = new Object();
        when(shenyuResult.error(exchange, ShenyuResultEnum.TOO_MANY_REQUESTS.getCode(),
                ShenyuResultEnum.TOO_MANY_REQUESTS.getMsg(), data)).thenReturn(expected);

        Object actual = ShenyuResultWrap.error(exchange, ShenyuResultEnum.TOO_MANY_REQUESTS, data);

        assertSame(expected, actual);
        verify(shenyuResult).error(exchange, ShenyuResultEnum.TOO_MANY_REQUESTS.getCode(),
                ShenyuResultEnum.TOO_MANY_REQUESTS.getMsg(), data);
    }

    @Test
    void testErrorWithoutExchangePreservesEnumMetadataAndData() {
        Object data = new Object();
        Object expected = new Object();
        when(shenyuResult.error(ShenyuResultEnum.SIGN_IS_NOT_PASS.getCode(),
                ShenyuResultEnum.SIGN_IS_NOT_PASS.getMsg(), data)).thenReturn(expected);

        Object actual = ShenyuResultWrap.error(ShenyuResultEnum.SIGN_IS_NOT_PASS, data);

        assertSame(expected, actual);
        verify(shenyuResult).error(ShenyuResultEnum.SIGN_IS_NOT_PASS.getCode(),
                ShenyuResultEnum.SIGN_IS_NOT_PASS.getMsg(), data);
    }

    @Test
    void testErrorWithExchangeAndEnumUsesNullData() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/error"));
        Object expected = new Object();
        when(shenyuResult.error(exchange, ShenyuResultEnum.RULE_NOT_FOUND.getCode(),
                ShenyuResultEnum.RULE_NOT_FOUND.getMsg(), null)).thenReturn(expected);

        Object actual = ShenyuResultWrap.error(exchange, ShenyuResultEnum.RULE_NOT_FOUND);

        assertSame(expected, actual);
        verify(shenyuResult).error(exchange, ShenyuResultEnum.RULE_NOT_FOUND.getCode(),
                ShenyuResultEnum.RULE_NOT_FOUND.getMsg(), null);
    }
}
