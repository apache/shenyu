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

package org.apache.shenyu.plugin.transform;

import com.google.gson.JsonParser;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.enums.MatchModeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.base.condition.strategy.MatchStrategyFactory;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.mockito.Mockito;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.core.io.buffer.DataBufferLimitException;
import org.springframework.core.io.buffer.DefaultDataBufferFactory;
import org.springframework.http.HttpMethod;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.net.URI;
import java.util.List;

import static org.mockito.Mockito.mock;

/**
 * TThe param transform plugin test.
 */
@ExtendWith(MockitoExtension.class)
public final class RpcParamTransformPluginTest {

    private static final String ENCODED_PARAMS = "value=a%26b%3Dc&plus=a%2Bb&space=a+b&encoded=%2526"
            + "&empty=&repeat=first&repeat=second";
    
    private ShenyuPluginChain chain;
    
    private RpcParamTransformPlugin rpcParamTransformPlugin;
    
    /**
     * Sets up.
     */
    @BeforeEach
    public void setUp() {
        rpcParamTransformPlugin = new RpcParamTransformPlugin();
        chain = mock(ShenyuPluginChain.class);
    }
    
    /**
     * Test get order.
     */
    @Test
    public void testGetOrder() {
        int result = rpcParamTransformPlugin.getOrder();
        Assertions.assertEquals(PluginEnum.RPC_PARAM_TRANSFORM.getCode(), result);
    }
    
    /**
     * Test named.
     */
    @Test
    public void testNamed() {
        String result = rpcParamTransformPlugin.named();
        Assertions.assertEquals(PluginEnum.RPC_PARAM_TRANSFORM.getName(), result);
    }
    
    @ParameterizedTest
    @CsvSource({
            "HTTP, true",
            "SPRING_CLOUD, true",
            "DUBBO, false",
            "GRPC, false",
            "TARS, false",
            "SOFA, false"
    })
    public void testRequestMethodMatchingAndRpcTransformSkip(final RpcTypeEnum rpcType, final boolean expectedSkip) {
        ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/echo"));
        ShenyuContext context = new ShenyuContext();
        context.setRpcType(rpcType.getName());
        exchange.getAttributes().put(Constants.CONTEXT, context);

        Assertions.assertTrue(matchesRequestMethod(exchange, "POST"));
        Assertions.assertFalse(matchesRequestMethod(exchange, "GET"));
        Assertions.assertFalse(matchesRequestMethod(exchange, "post"), "req_method equality is case-sensitive");
        Assertions.assertFalse(matchesRequestMethod(exchange, rpcType.getName()));
        Assertions.assertEquals(expectedSkip, rpcParamTransformPlugin.skip(exchange));
    }

    /**
     * Test json body.
     */
    @Test
    public void testJsonBody() {
        ServerWebExchange exchange = MockServerWebExchange.from(
                MockServerHttpRequest.post("localhost").contentType(MediaType.APPLICATION_JSON).body("{}"));
        Mockito.when(chain.execute(exchange)).thenReturn(Mono.empty());
        ShenyuContext context = new ShenyuContext();
        context.setRpcType(RpcTypeEnum.DUBBO.getName());
        exchange.getAttributes().put(Constants.CONTEXT, context);
        Mono<Void> result = rpcParamTransformPlugin.execute(exchange, chain);
        StepVerifier.create(result).expectSubscription().verifyComplete();
    }
    
    /**
     * Test format body.
     */
    @Test
    public void testFormatBody() {
        final ServerWebExchange exchange = MockServerWebExchange.from(
                MockServerHttpRequest.post("localhost").contentType(MediaType.APPLICATION_FORM_URLENCODED)
                        .body(ENCODED_PARAMS + "&city=%E5%8C%97%E4%BA%AC"));
        Mockito.when(chain.execute(exchange)).thenReturn(Mono.empty());
        ShenyuContext context = new ShenyuContext();
        context.setRpcType(RpcTypeEnum.DUBBO.getName());
        exchange.getAttributes().put(Constants.CONTEXT, context);
        Mono<Void> result = rpcParamTransformPlugin.execute(exchange, chain);
        StepVerifier.create(result).expectSubscription().verifyComplete();
        Assertions.assertEquals(JsonParser.parseString("{\"value\":\"a&b=c\",\"plus\":\"a+b\",\"space\":\"a b\","
                        + "\"encoded\":\"%26\",\"empty\":\"\",\"repeat\":\"first\",\"city\":\"北京\"}"),
                JsonParser.parseString(exchange.getAttribute(Constants.PARAM_TRANSFORM)));
    }

    @Test
    public void testFormBodyUsesDeclaredCharsetForNamesAndValues() {
        // Decoding these two field names as UTF-8 collapses them into the same key.
        assertGb18030Form("%D0%D5%C3%FB=Alice&%B3%C7%CA%D0=%B1%B1%BE%A9", "{\"姓名\":\"Alice\",\"城市\":\"北京\"}");
    }

    @Test
    public void testFormBodyUsesSameCharsetForRawBytesAndPercentEscapes() {
        assertGb18030Form("城市=北京&%D0%D5%C3%FB=%C0%EE%C3%F7", "{\"城市\":\"北京\",\"姓名\":\"李明\"}");
    }

    private void assertGb18030Form(final String body, final String expectedJson) {
        MediaType form = MediaType.parseMediaType("application/x-www-form-urlencoded;charset=GB18030");
        byte[] bytes = body.getBytes(form.getCharset());
        ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/echo").contentType(form)
                .body(Mono.just(DefaultDataBufferFactory.sharedInstance.wrap(bytes))));
        ShenyuContext context = new ShenyuContext();
        context.setRpcType(RpcTypeEnum.DUBBO.getName());
        exchange.getAttributes().put(Constants.CONTEXT, context);
        Mockito.when(chain.execute(exchange)).thenReturn(Mono.empty());

        StepVerifier.create(rpcParamTransformPlugin.execute(exchange, chain)).verifyComplete();

        Mockito.verify(chain).execute(exchange);
        Assertions.assertEquals(JsonParser.parseString(expectedJson), JsonParser.parseString(exchange.getAttribute(Constants.PARAM_TRANSFORM)));
    }

    /**
     * Test query parameters.
     */
    @Test
    public void testQueryParams() {
        ServerWebExchange exchange = MockServerWebExchange.from(
                MockServerHttpRequest.method(HttpMethod.GET, URI.create("http://localhost/?" + ENCODED_PARAMS)).build());
        Mockito.when(chain.execute(exchange)).thenReturn(Mono.empty());
        ShenyuContext context = new ShenyuContext();
        context.setRpcType(RpcTypeEnum.DUBBO.getName());
        exchange.getAttributes().put(Constants.CONTEXT, context);
        Mono<Void> result = rpcParamTransformPlugin.execute(exchange, chain);
        StepVerifier.create(result).expectSubscription().verifyComplete();
        Assertions.assertEquals(JsonParser.parseString("{\"value\":\"a&b=c\",\"plus\":\"a+b\",\"space\":\"a b\","
                        + "\"encoded\":\"%26\",\"empty\":\"\",\"repeat\":\"second\"}"),
                JsonParser.parseString(exchange.getAttribute(Constants.PARAM_TRANSFORM)));
    }
    
    /**
     * Test no body.
     */
    @Test
    public void testNoBody() {
        ServerWebExchange exchange = MockServerWebExchange.from(
                MockServerHttpRequest.post("localhost"));
        Mockito.when(chain.execute(exchange)).thenReturn(Mono.empty());
        ShenyuContext context = new ShenyuContext();
        context.setRpcType(RpcTypeEnum.DUBBO.getName());
        exchange.getAttributes().put(Constants.CONTEXT, context);
        Mono<Void> result = rpcParamTransformPlugin.execute(exchange, chain);
        StepVerifier.create(result).expectSubscription().verifyComplete();
    }
    
    /**
     * Test simple body.
     */
    @Test
    public void testSimpleBody() {
        ServerWebExchange exchange = MockServerWebExchange.from(
                MockServerHttpRequest.post("localhost").body("test"));
        Mockito.when(chain.execute(exchange)).thenReturn(Mono.empty());
        ShenyuContext context = new ShenyuContext();
        context.setRpcType(RpcTypeEnum.DUBBO.getName());
        exchange.getAttributes().put(Constants.CONTEXT, context);
        Mono<Void> result = rpcParamTransformPlugin.execute(exchange, chain);
        StepVerifier.create(result).expectSubscription().verifyComplete();
    }

    /** An oversized JSON body is rejected with 413 before any aggregation reaches the chain. */
    @Test
    public void testJsonBodyOverLimitRejected() {
        ServerWebExchange exchange = MockServerWebExchange.from(
                MockServerHttpRequest.post("localhost").contentType(MediaType.APPLICATION_JSON).body("12345"));
        ShenyuContext context = new ShenyuContext();
        context.setRpcType(RpcTypeEnum.DUBBO.getName());
        exchange.getAttributes().put(Constants.CONTEXT, context);
        RpcParamTransformPlugin plugin = new RpcParamTransformPlugin(4);

        StepVerifier.create(plugin.execute(exchange, chain)).expectSubscription().verifyComplete();

        Assertions.assertEquals(HttpStatus.PAYLOAD_TOO_LARGE, exchange.getResponse().getStatusCode());
        Mockito.verifyNoInteractions(chain);
    }

    /** An oversized form body is rejected with 413 instead of being parsed. */
    @Test
    public void testFormBodyOverLimitRejected() {
        ServerWebExchange exchange = MockServerWebExchange.from(
                MockServerHttpRequest.post("localhost")
                        .contentType(MediaType.APPLICATION_FORM_URLENCODED).body("value=abcde"));
        ShenyuContext context = new ShenyuContext();
        context.setRpcType(RpcTypeEnum.DUBBO.getName());
        exchange.getAttributes().put(Constants.CONTEXT, context);
        RpcParamTransformPlugin plugin = new RpcParamTransformPlugin(4);

        StepVerifier.create(plugin.execute(exchange, chain)).expectSubscription().verifyComplete();

        Assertions.assertEquals(HttpStatus.PAYLOAD_TOO_LARGE, exchange.getResponse().getStatusCode());
        Mockito.verifyNoInteractions(chain);
    }

    /** A DataBufferLimitException raised by a later plugin is propagated unchanged for a JSON body. */
    @Test
    public void testLaterPluginDataBufferLimitExceptionIsNotMappedForJsonBody() {
        ServerWebExchange exchange = MockServerWebExchange.from(
                MockServerHttpRequest.post("localhost").contentType(MediaType.APPLICATION_JSON).body("{}"));
        ShenyuContext context = new ShenyuContext();
        context.setRpcType(RpcTypeEnum.DUBBO.getName());
        exchange.getAttributes().put(Constants.CONTEXT, context);
        DataBufferLimitException laterError = new DataBufferLimitException("later plugin");
        Mockito.when(chain.execute(exchange)).thenReturn(Mono.error(laterError));

        StepVerifier.create(rpcParamTransformPlugin.execute(exchange, chain))
                .expectSubscription()
                .expectErrorMatches(error -> error == laterError)
                .verify();

        Assertions.assertNotEquals(HttpStatus.PAYLOAD_TOO_LARGE, exchange.getResponse().getStatusCode());
    }

    /** A DataBufferLimitException raised by a later plugin is propagated unchanged for a form body. */
    @Test
    public void testLaterPluginDataBufferLimitExceptionIsNotMappedForFormBody() {
        ServerWebExchange exchange = MockServerWebExchange.from(
                MockServerHttpRequest.post("localhost")
                        .contentType(MediaType.APPLICATION_FORM_URLENCODED).body("value=a"));
        ShenyuContext context = new ShenyuContext();
        context.setRpcType(RpcTypeEnum.DUBBO.getName());
        exchange.getAttributes().put(Constants.CONTEXT, context);
        DataBufferLimitException laterError = new DataBufferLimitException("later plugin");
        Mockito.when(chain.execute(exchange)).thenReturn(Mono.error(laterError));

        StepVerifier.create(rpcParamTransformPlugin.execute(exchange, chain))
                .expectSubscription()
                .expectErrorMatches(error -> error == laterError)
                .verify();

        Assertions.assertNotEquals(HttpStatus.PAYLOAD_TOO_LARGE, exchange.getResponse().getStatusCode());
    }

    private static boolean matchesRequestMethod(final ServerWebExchange exchange, final String method) {
        ConditionData condition = new ConditionData();
        condition.setParamType("req_method");
        condition.setOperator("=");
        condition.setParamName("");
        condition.setParamValue(method);
        return MatchStrategyFactory.match(MatchModeEnum.AND.getCode(), List.of(condition), exchange);
    }
}
