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

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.result.DefaultShenyuEntity;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResultEnum;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.cryptor.handler.CryptorResponsePluginDataHandler;
import org.apache.shenyu.plugin.cryptor.handler.CryptorRuleHandler;
import org.apache.shenyu.plugin.cryptor.strategy.CryptorStrategyFactory;
import org.apache.shenyu.plugin.cryptor.strategy.RsaStrategy;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.junit.jupiter.MockitoExtension;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.springframework.context.ApplicationContext;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.http.codec.ServerCodecConfigurer;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.reactive.function.client.ClientResponse;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.security.KeyPair;
import java.security.KeyPairGenerator;
import java.util.Base64;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.when;

/**
 * Test case for {@link CryptorResponsePlugin}.
 */
@ExtendWith(MockitoExtension.class)
public class CryptorResponsePluginTest {

    private static KeyPair testKeyPair;

    private RuleData ruleData;

    private ShenyuPluginChain chain;

    private ServerWebExchange exchange;

    private CryptorResponsePlugin cryptorResponsePlugin;

    private CryptorResponsePluginDataHandler cryptorResponsePluginDataHandler;

    private SelectorData selectorData;

    @BeforeAll
    static void generateTestKeys() throws Exception {
        KeyPairGenerator generator = KeyPairGenerator.getInstance("RSA");
        generator.initialize(2048);
        testKeyPair = generator.generateKeyPair();
    }

    @BeforeEach
    public void setUp() {
        this.ruleData = new RuleData();
        this.ruleData.setSelectorId("test");
        this.ruleData.setName("test-cryptor-response-plugin");
        this.cryptorResponsePluginDataHandler = new CryptorResponsePluginDataHandler();
        this.chain = mock(ShenyuPluginChain.class);
        this.selectorData = new SelectorData();
        this.cryptorResponsePlugin = new CryptorResponsePlugin();
    }

    @AfterEach
    public void tearDown() {
        this.cryptorResponsePluginDataHandler.removeRule(this.ruleData);
    }

    @Test
    public void encryptTest() {
        MockServerHttpRequest request = MockServerHttpRequest
                .post("/test")
                .remoteAddress(new InetSocketAddress(8090))
                .header(HttpHeaders.CONTENT_TYPE, MediaType.APPLICATION_JSON_VALUE)
                .body("{\"code\":200,\"msg\":\"success\",\"data\":[\"test\"]}");
        this.exchange = spy(MockServerWebExchange.from(request));
        this.ruleData.setHandle("{\"strategyName\":\"rsa\","
                + "\"fieldNames\":\"data\","
                + "\"decryptKey\":\"MIIBVQIBADANBgkqhkiG9w0BAQEFAASCAT8wggE7AgEAAkEAtrfolGUtLhZVSpd5L/oAXbGW9Rn54mD96Ny"
                + "uWsxp/KCscDoeFScN7uSc3LwKk14wrC4X0+fSDxm0kMPTvgNBywIDAQABAkBFPvt4ycNOlQ4r364A3akn2PbR2s9V2NZBW"
                + "ukE5jVAlOvgCn6L/+tsVDSQgeVtOPd6rwM2a24iASDsNEbnVrwBAiEA34DwAmsa1phE5aGKM1bPHJiGgM8yolIYDWBaBCu"
                + "PTgECIQDRSOWA8rLJWP+Vijm/QB8C41Gw1V7WXC2Kuj07Jv5nywIgTDKCIODw8m5RNtRe8GfNDlu1p158TbidOJo7tiY/og"
                + "ECIQCaj0tvP83qBWA8AClFpQVCDL936RxxEwJPQduWo+WeoQIhAN7HKEW0E97il2RvCsgeArdt83WjZh7OhMhW6MLPrMjs\","
                + "\"encryptKey\":\"MFwwDQYJKoZIhvcNAQEBBQADSwAwSAJBALa36JRlLS4WVUqXeS/6AF2xlvUZ+eJg/ejcrlrMafygrHA6Hh"
                + "UnDe7knNy8CpNeMKwuF9Pn0g8ZtJDD074DQcsCAwEAAQ\\u003d\\u003d\","
                + "\"way\":\"encrypt\",\"mapType\":\"all\""
                + "}\n");
        ServerWebExchange.Builder builder = mock(ServerWebExchange.Builder.class);
        when(chain.execute(any())).thenReturn(Mono.empty());
        cryptorResponsePluginDataHandler.handlerRule(ruleData);
        ServerWebExchange exchangeNormal = generateServerWebExchange();
        Mono<Void> result = cryptorResponsePlugin.doExecute(exchangeNormal, chain, selectorData, ruleData);
        StepVerifier.create(result).expectSubscription().verifyComplete();
    }

    @Test
    public void decryptTest() {
        MockServerHttpRequest request = MockServerHttpRequest
                .post("/test")
                .remoteAddress(new InetSocketAddress(8090))
                .header(HttpHeaders.CONTENT_TYPE, MediaType.APPLICATION_JSON_VALUE)
                .body("{\"code\":200,\"msg\":\"success\",\"data\":"
                        + "\"kYPZgOAR2pEipskl5WURW/r3CMxNQJwbs4jbTAOfZNV39L4WkaTOqAeolV+rlKCKiXKvhfHWaxQOTMm9hQBxLA==\"}");
        this.exchange = spy(MockServerWebExchange.from(request));
        this.ruleData.setHandle("{\"strategyName\":\"rsa\","
                + "\"fieldNames\":\"data\","
                + "\"decryptKey\":\"MIIBVQIBADANBgkqhkiG9w0BAQEFAASCAT8wggE7AgEAAkEAtrfolGUtLhZVSpd5L/oAXbGW9Rn54mD96Ny"
                + "uWsxp/KCscDoeFScN7uSc3LwKk14wrC4X0+fSDxm0kMPTvgNBywIDAQABAkBFPvt4ycNOlQ4r364A3akn2PbR2s9V2NZBW"
                + "ukE5jVAlOvgCn6L/+tsVDSQgeVtOPd6rwM2a24iASDsNEbnVrwBAiEA34DwAmsa1phE5aGKM1bPHJiGgM8yolIYDWBaBCu"
                + "PTgECIQDRSOWA8rLJWP+Vijm/QB8C41Gw1V7WXC2Kuj07Jv5nywIgTDKCIODw8m5RNtRe8GfNDlu1p158TbidOJo7tiY/og"
                + "ECIQCaj0tvP83qBWA8AClFpQVCDL936RxxEwJPQduWo+WeoQIhAN7HKEW0E97il2RvCsgeArdt83WjZh7OhMhW6MLPrMjs\","
                + "\"encryptKey\":\"MFwwDQYJKoZIhvcNAQEBBQADSwAwSAJBALa36JRlLS4WVUqXeS/6AF2xlvUZ+eJg/ejcrlrMafygrHA6Hh"
                + "UnDe7knNy8CpNeMKwuF9Pn0g8ZtJDD074DQcsCAwEAAQ\\u003d\\u003d\","
                + "\"way\":\"decrypt\",\"mapType\":\"all\""
                + "}\n");
        ServerWebExchange.Builder builder = mock(ServerWebExchange.Builder.class);
        when(chain.execute(any())).thenReturn(Mono.empty());
        cryptorResponsePluginDataHandler.handlerRule(ruleData);
        ServerWebExchange exchangeNormal = generateServerWebExchange();
        Mono<Void> result = cryptorResponsePlugin.doExecute(exchangeNormal, chain, selectorData, ruleData);
        StepVerifier.create(result).expectSubscription().verifyComplete();
    }

    @Test
    public void multiJsonEncryptTest() {
        MockServerHttpRequest request = MockServerHttpRequest
                .post("/test")
                .remoteAddress(new InetSocketAddress(8090))
                .header(HttpHeaders.CONTENT_TYPE, MediaType.APPLICATION_JSON_VALUE)
                .body("{\"code\":200,\"msg\":\"success\",\"data\":{\"shenyu\":\"test\"}}");
        this.exchange = spy(MockServerWebExchange.from(request));
        this.ruleData.setHandle("{\"strategyName\":\"rsa\","
                + "\"fieldNames\":\"data.shenyu\","
                + "\"decryptKey\":\"MIIBVQIBADANBgkqhkiG9w0BAQEFAASCAT8wggE7AgEAAkEAtrfolGUtLhZVSpd5L/oAXbGW9Rn54mD96Ny"
                + "uWsxp/KCscDoeFScN7uSc3LwKk14wrC4X0+fSDxm0kMPTvgNBywIDAQABAkBFPvt4ycNOlQ4r364A3akn2PbR2s9V2NZBW"
                + "ukE5jVAlOvgCn6L/+tsVDSQgeVtOPd6rwM2a24iASDsNEbnVrwBAiEA34DwAmsa1phE5aGKM1bPHJiGgM8yolIYDWBaBCu"
                + "PTgECIQDRSOWA8rLJWP+Vijm/QB8C41Gw1V7WXC2Kuj07Jv5nywIgTDKCIODw8m5RNtRe8GfNDlu1p158TbidOJo7tiY/og"
                + "ECIQCaj0tvP83qBWA8AClFpQVCDL936RxxEwJPQduWo+WeoQIhAN7HKEW0E97il2RvCsgeArdt83WjZh7OhMhW6MLPrMjs\","
                + "\"encryptKey\":\"MFwwDQYJKoZIhvcNAQEBBQADSwAwSAJBALa36JRlLS4WVUqXeS/6AF2xlvUZ+eJg/ejcrlrMafygrHA6Hh"
                + "UnDe7knNy8CpNeMKwuF9Pn0g8ZtJDD074DQcsCAwEAAQ\\u003d\\u003d\","
                + "\"way\":\"encrypt\",\"mapType\":\"all\""
                + "}\n");
        ServerWebExchange.Builder builder = mock(ServerWebExchange.Builder.class);
        when(chain.execute(any())).thenReturn(Mono.empty());
        cryptorResponsePluginDataHandler.handlerRule(ruleData);
        ServerWebExchange exchangeNormal = generateServerWebExchange();
        Mono<Void> result = cryptorResponsePlugin.doExecute(exchangeNormal, chain, selectorData, ruleData);
        StepVerifier.create(result).expectSubscription().verifyComplete();
    }

    @Test
    public void multiJsonDecryptTest() {
        MockServerHttpRequest request = MockServerHttpRequest
                .post("/test")
                .remoteAddress(new InetSocketAddress(8090))
                .header(HttpHeaders.CONTENT_TYPE, MediaType.APPLICATION_JSON_VALUE)
                .body("{\"code\":200,\"msg\":\"success\",\"data\":{\"shenyu\":"
                        + "\"kYPZgOAR2pEipskl5WURW/r3CMxNQJwbs4jbTAOfZNV39L4WkaTOqAeolV+rlKCKiXKvhfHWaxQOTMm9hQBxLA==\"}}");
        this.exchange = spy(MockServerWebExchange.from(request));
        this.ruleData.setHandle("{\"strategyName\":\"rsa\","
                + "\"fieldNames\":\"data.shenyu\","
                + "\"decryptKey\":\"MIIBVQIBADANBgkqhkiG9w0BAQEFAASCAT8wggE7AgEAAkEAtrfolGUtLhZVSpd5L/oAXbGW9Rn54mD96Ny"
                + "uWsxp/KCscDoeFScN7uSc3LwKk14wrC4X0+fSDxm0kMPTvgNBywIDAQABAkBFPvt4ycNOlQ4r364A3akn2PbR2s9V2NZBW"
                + "ukE5jVAlOvgCn6L/+tsVDSQgeVtOPd6rwM2a24iASDsNEbnVrwBAiEA34DwAmsa1phE5aGKM1bPHJiGgM8yolIYDWBaBCu"
                + "PTgECIQDRSOWA8rLJWP+Vijm/QB8C41Gw1V7WXC2Kuj07Jv5nywIgTDKCIODw8m5RNtRe8GfNDlu1p158TbidOJo7tiY/og"
                + "ECIQCaj0tvP83qBWA8AClFpQVCDL936RxxEwJPQduWo+WeoQIhAN7HKEW0E97il2RvCsgeArdt83WjZh7OhMhW6MLPrMjs\","
                + "\"encryptKey\":\"MFwwDQYJKoZIhvcNAQEBBQADSwAwSAJBALa36JRlLS4WVUqXeS/6AF2xlvUZ+eJg/ejcrlrMafygrHA6Hh"
                + "UnDe7knNy8CpNeMKwuF9Pn0g8ZtJDD074DQcsCAwEAAQ\\u003d\\u003d\","
                + "\"way\":\"decrypt\",\"mapType\":\"all\""
                + "}\n");
        ServerWebExchange.Builder builder = mock(ServerWebExchange.Builder.class);
        when(chain.execute(any())).thenReturn(Mono.empty());
        Mono<Void> result = cryptorResponsePlugin.doExecute(exchange, chain, selectorData, ruleData);
        StepVerifier.create(result).expectSubscription().verifyComplete();
    }

    @Test
    public void namedTest() {
        final String result = cryptorResponsePlugin.named();
        assertEquals(PluginEnum.CRYPTOR_RESPONSE.getName(), result);
    }

    @Test
    public void getOrderTest() {
        final int result = cryptorResponsePlugin.getOrder();
        assertEquals(PluginEnum.CRYPTOR_RESPONSE.getCode(), result);
    }

    @ParameterizedTest
    @CsvSource({
        "encrypt, field, missing",
        "decrypt, field, missing",
        "encrypt, all, data.missing",
        "decrypt, all, data.missing",
        "encrypt, all, 'missingOne,missingTwo'",
        "decrypt, all, 'missingOne,missingTwo'"
    })
    void testMissingFieldsReturnConfigurationErrorInsteadOfOriginalBody(final String way, final String mapType, final String fields) {
        CryptorRuleHandler handle = bodyRule(way, mapType, fields);
        String originalBody = "{\"data\":{\"other\":\"confidential-marker\"}}";

        MockServerWebExchange responseExchange = writeResponse(handle, originalBody);

        String responseBody = responseExchange.getResponse().getBodyAsString().block();
        DefaultShenyuEntity error = GsonUtils.getInstance().fromJson(responseBody, DefaultShenyuEntity.class);
        assertEquals(ShenyuResultEnum.CRYPTOR_RESPONSE_ERROR_CONFIGURATION.getCode(), error.getCode());
        assertEquals(ShenyuResultEnum.CRYPTOR_RESPONSE_ERROR_CONFIGURATION.getMsg() + "[fieldNames]", error.getMessage());
        assertFalse(responseBody.contains("confidential-marker"));
        assertEquals(responseBody.getBytes(StandardCharsets.UTF_8).length, responseExchange.getResponse().getHeaders().getContentLength());
    }

    @ParameterizedTest
    @CsvSource({"encrypt, field", "encrypt, all", "decrypt, field", "decrypt, all"})
    void testExistingFieldIsStillTransformed(final String way, final String mapType) throws Exception {
        CryptorRuleHandler handle = bodyRule(way, mapType, "data");
        RsaStrategy strategy = new RsaStrategy();
        String input = "decrypt".equals(way) ? strategy.encrypt(handle.getEncryptKey(), "classified") : "classified";

        MockServerWebExchange responseExchange = writeResponse(handle, "{\"data\":\"" + input + "\",\"other\":\"unchanged\"}");

        String responseBody = responseExchange.getResponse().getBodyAsString().block();
        String transformed = responseBody;
        if ("all".equals(mapType)) {
            assertEquals("unchanged", GsonUtils.getInstance().toObjectMap(responseBody).get("other"));
            transformed = GsonUtils.getInstance().toObjectMap(responseBody).get("data").toString();
        }
        if ("encrypt".equals(way)) {
            assertFalse(responseBody.contains("classified"));
            assertEquals("classified", strategy.decrypt(handle.getDecryptKey(), Base64.getDecoder().decode(transformed)));
        } else {
            assertEquals("classified", transformed);
        }
    }

    @Test
    void testNestedFieldEncryptAndDecryptRewriteResponseBody() {
        CryptorRuleHandler encryptHandle = bodyRule(CryptorStrategyFactory.ENCRYPT, "all", "data.shenyu");
        MockServerWebExchange encryptedExchange = writeResponse(encryptHandle, "{\"code\":200,\"msg\":\"success\",\"data\":{\"shenyu\":\"test\"}}");
        assertEquals(HttpStatus.OK, encryptedExchange.getResponse().getStatusCode());
        String encryptedBody = encryptedExchange.getResponse().getBodyAsString().block();
        assertFalse(encryptedBody.contains("\"test\""));

        CryptorRuleHandler decryptHandle = bodyRule(CryptorStrategyFactory.DECRYPT, "all", "data.shenyu");
        MockServerWebExchange decryptedExchange = writeResponse(decryptHandle, encryptedBody);
        assertEquals(HttpStatus.OK, decryptedExchange.getResponse().getStatusCode());
        String decryptedBody = decryptedExchange.getResponse().getBodyAsString().block();
        assertEquals("{\"code\":200,\"msg\":\"success\",\"data\":{\"shenyu\":\"test\"}}", decryptedBody);
    }

    @Test
    void testDecryptionFailureReturnsDecryptionErrorResponse() {
        CryptorRuleHandler handle = bodyRule(CryptorStrategyFactory.DECRYPT, "all", "data");
        MockServerWebExchange responseExchange = writeResponse(handle, "{\"data\":\"not-valid-base64\",\"other\":\"secret-marker\"}");

        String responseBody = responseExchange.getResponse().getBodyAsString().block();
        DefaultShenyuEntity error = GsonUtils.getInstance().fromJson(responseBody, DefaultShenyuEntity.class);
        assertEquals(ShenyuResultEnum.DECRYPTION_ERROR.getCode(), error.getCode());
        assertEquals(ShenyuResultEnum.DECRYPTION_ERROR.getMsg(), error.getMessage());
        assertFalse(responseBody.contains("secret-marker"));
    }

    @Test
    void testEncryptionFailureReturnsEncryptionErrorResponse() {
        CryptorRuleHandler handle = bodyRule(CryptorStrategyFactory.ENCRYPT, "all", "data");
        handle.setEncryptKey("not-valid-key");
        MockServerWebExchange responseExchange = writeResponse(handle, "{\"data\":\"confidential-value\"}");

        String responseBody = responseExchange.getResponse().getBodyAsString().block();
        DefaultShenyuEntity error = GsonUtils.getInstance().fromJson(responseBody, DefaultShenyuEntity.class);
        assertEquals(ShenyuResultEnum.ENCRYPTION_ERROR.getCode(), error.getCode());
        assertEquals(ShenyuResultEnum.ENCRYPTION_ERROR.getMsg(), error.getMessage());
        assertFalse(responseBody.contains("confidential-value"));
    }

    @Test
    void testNonResponsiveExceptionPropagatesFromChain() {
        CryptorRuleHandler handle = bodyRule(CryptorStrategyFactory.ENCRYPT, "all", "data");
        ruleData.setHandle(GsonUtils.getInstance().toJson(handle));
        cryptorResponsePluginDataHandler.handlerRule(ruleData);
        MockServerWebExchange responseExchange = MockServerWebExchange.from(MockServerHttpRequest.get("/cryptor-response-error"));
        IllegalStateException failure = new IllegalStateException("downstream failed");
        when(chain.execute(any())).thenReturn(Mono.error(failure));

        StepVerifier.create(cryptorResponsePlugin.doExecute(responseExchange, chain, new SelectorData(), ruleData))
                .expectErrorSatisfies(error -> assertSame(failure, error))
                .verify();
    }

    private CryptorRuleHandler bodyRule(final String way, final String mapType, final String fields) {
        CryptorRuleHandler handle = CryptorRuleHandler.newInstance();
        handle.setStrategyName("rsa");
        handle.setWay(way);
        handle.setMapType(mapType);
        handle.setFieldNames(fields);
        handle.setEncryptKey(Base64.getEncoder().encodeToString(testKeyPair.getPublic().getEncoded()));
        handle.setDecryptKey(Base64.getEncoder().encodeToString(testKeyPair.getPrivate().getEncoded()));
        return handle;
    }

    private MockServerWebExchange writeResponse(final CryptorRuleHandler handle, final String originalBody) {
        final ApplicationContext previousContext = SpringBeanUtils.getInstance().getApplicationContext();
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        when(applicationContext.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(applicationContext);
        MockServerWebExchange responseExchange = MockServerWebExchange.from(MockServerHttpRequest.get("/cryptor-response-test"));
        ruleData.setHandle(GsonUtils.getInstance().toJson(handle));
        cryptorResponsePluginDataHandler.handlerRule(ruleData);
        doAnswer(invocation -> {
            ServerWebExchange downstream = invocation.getArgument(0);
            downstream.getResponse().setStatusCode(HttpStatus.OK);
            downstream.getResponse().getHeaders().setContentType(MediaType.APPLICATION_JSON);
            byte[] bytes = originalBody.getBytes(StandardCharsets.UTF_8);
            downstream.getResponse().getHeaders().setContentLength(bytes.length);
            return downstream.getResponse().writeWith(Mono.just(downstream.getResponse().bufferFactory().wrap(bytes)));
        }).when(chain).execute(any());
        try {
            StepVerifier.create(cryptorResponsePlugin.doExecute(responseExchange, chain, selectorData, ruleData)).verifyComplete();
            return responseExchange;
        } finally {
            cryptorResponsePluginDataHandler.removeRule(ruleData);
            SpringBeanUtils.getInstance().setApplicationContext(previousContext);
        }
    }

    private ServerWebExchange generateServerWebExchange() {
        ClientResponse.Builder builder;
        builder = ClientResponse.create(HttpStatus.OK, ServerCodecConfigurer.create().getReaders());
        ClientResponse clientResponse = builder.body(Flux.from(exchange.getRequest().getBody())).build();
        exchange.getAttributes().put(Constants.CLIENT_RESPONSE_ATTR, clientResponse);
        return this.exchange;
    }
}
