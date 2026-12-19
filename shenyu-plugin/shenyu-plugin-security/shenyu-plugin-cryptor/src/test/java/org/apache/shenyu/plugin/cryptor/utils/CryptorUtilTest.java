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

package org.apache.shenyu.plugin.cryptor.utils;

import org.apache.commons.lang3.tuple.Pair;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.api.exception.ResponsiveException;
import org.apache.shenyu.plugin.api.result.DefaultShenyuEntity;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResultEnum;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.cryptor.handler.CryptorRuleHandler;
import org.apache.shenyu.plugin.cryptor.strategy.CryptorStrategyFactory;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationContext;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.Base64;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Test case for {@link CryptorUtil}.
 */
public final class CryptorUtilTest {

    private static final String AES_KEY = Base64.getEncoder().encodeToString("0123456789abcdef".getBytes(StandardCharsets.UTF_8));

    private ApplicationContext previousApplicationContext;

    @BeforeEach
    public void setUp() {
        previousApplicationContext = SpringBeanUtils.getInstance().getApplicationContext();
        ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        when(context.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(context);
    }

    @AfterEach
    public void tearDown() {
        SpringBeanUtils.getInstance().setApplicationContext(previousApplicationContext);
    }

    @Test
    public void failUsesDecryptionErrorOnlyForDecryptModeTest() {
        MockServerWebExchange decryptExchange = MockServerWebExchange.from(MockServerHttpRequest.post("/decrypt").build());
        StepVerifier.create(CryptorUtil.fail(CryptorStrategyFactory.DECRYPT, decryptExchange)).verifyComplete();
        DefaultShenyuEntity decryptEntity = GsonUtils.getInstance().fromJson(
                decryptExchange.getResponse().getBodyAsString().block(), DefaultShenyuEntity.class);
        assertEquals(ShenyuResultEnum.DECRYPTION_ERROR.getCode(), decryptEntity.getCode());
        assertEquals(ShenyuResultEnum.DECRYPTION_ERROR.getMsg(), decryptEntity.getMessage());

        for (String mode : Arrays.asList(CryptorStrategyFactory.ENCRYPT, "other", null)) {
            MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/encrypt").build());
            StepVerifier.create(CryptorUtil.fail(mode, exchange)).verifyComplete();
            DefaultShenyuEntity entity = GsonUtils.getInstance().fromJson(
                    exchange.getResponse().getBodyAsString().block(), DefaultShenyuEntity.class);
            assertEquals(ShenyuResultEnum.ENCRYPTION_ERROR.getCode(), entity.getCode());
            assertEquals(ShenyuResultEnum.ENCRYPTION_ERROR.getMsg(), entity.getMessage());
        }
    }

    @Test
    public void checkParamValidationAndDefaultsTest() {
        CryptorRuleHandler missingWay = CryptorRuleHandler.newInstance();
        assertEquals(Pair.of(true, "way"), CryptorUtil.checkParam(missingWay));

        CryptorRuleHandler missingStrategy = aesHandle(CryptorStrategyFactory.DECRYPT, "data", "field");
        missingStrategy.setStrategyName("");
        assertEquals(Pair.of(true, "strategyName"), CryptorUtil.checkParam(missingStrategy));

        CryptorRuleHandler missingFields = aesHandle(CryptorStrategyFactory.DECRYPT, "", "field");
        assertEquals(Pair.of(true, "fieldNames"), CryptorUtil.checkParam(missingFields));

        CryptorRuleHandler missingDecryptKey = aesHandle(CryptorStrategyFactory.DECRYPT, "data", "");
        missingDecryptKey.setDecryptKey(null);
        assertEquals(Pair.of(true, "decryptKey"), CryptorUtil.checkParam(missingDecryptKey));
        assertEquals("all", missingDecryptKey.getMapType());

        CryptorRuleHandler missingEncryptKey = aesHandle(CryptorStrategyFactory.ENCRYPT, "data", "field");
        missingEncryptKey.setEncryptKey("");
        assertEquals(Pair.of(true, "encryptKey"), CryptorUtil.checkParam(missingEncryptKey));

        CryptorRuleHandler multiFieldDowngrade = aesHandle(CryptorStrategyFactory.ENCRYPT, "one,two", "field");
        assertEquals(Pair.of(false, ""), CryptorUtil.checkParam(multiFieldDowngrade));
        assertEquals("all", multiFieldDowngrade.getMapType());
    }

    @Test
    public void singleFieldCryptFailureThrowsResponsiveExceptionMatchingWayTest() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/crypt").build());
        String body = "{\"data\":\"invalid\"}";

        CryptorRuleHandler decryptHandle = aesHandle(CryptorStrategyFactory.DECRYPT, "data", "all");
        ResponsiveException decryptError = assertThrows(ResponsiveException.class,
                () -> CryptorUtil.crypt(decryptHandle, "not-valid-base64", body, exchange));
        assertEquals(ShenyuResultEnum.DECRYPTION_ERROR.getCode(), decryptError.getCode());
        assertEquals(ShenyuResultEnum.DECRYPTION_ERROR.getMsg(), decryptError.getMessage());
        assertSame(exchange, decryptError.getWebExchange());

        CryptorRuleHandler encryptHandle = aesHandle(CryptorStrategyFactory.ENCRYPT, "data", "all");
        encryptHandle.setEncryptKey("not-valid-key");
        ResponsiveException encryptError = assertThrows(ResponsiveException.class,
                () -> CryptorUtil.crypt(encryptHandle, "plaintext", body, exchange));
        assertEquals(ShenyuResultEnum.ENCRYPTION_ERROR.getCode(), encryptError.getCode());
        assertEquals(ShenyuResultEnum.ENCRYPTION_ERROR.getMsg(), encryptError.getMessage());

        CryptorRuleHandler unknownWayHandle = aesHandle("unknown", "data", "all");
        ResponsiveException unknownWayError = assertThrows(ResponsiveException.class,
                () -> CryptorUtil.crypt(unknownWayHandle, "plaintext", body, exchange));
        assertEquals(ShenyuResultEnum.ENCRYPTION_ERROR.getCode(), unknownWayError.getCode());
    }

    @Test
    public void multiFieldCryptFiltersInvalidPairsAndThrowsWhenAllFailTest() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/crypt").build());
        CryptorRuleHandler decryptHandle = aesHandle(CryptorStrategyFactory.DECRYPT, "one,two", "all");
        String cipherOne = CryptorStrategyFactory.match(aesHandle(CryptorStrategyFactory.ENCRYPT, "one", "all"), "secret-one");
        assertNotNull(cipherOne);

        String originalBody = "{\"one\":\"" + cipherOne + "\",\"two\":\"corrupted-cipher\"}";
        List<Pair<String, String>> mixedPairs = Arrays.asList(Pair.of("one", cipherOne), Pair.of("two", "corrupted-cipher"));
        String rewritten = CryptorUtil.crypt(decryptHandle, mixedPairs, originalBody, exchange);
        Map<String, Object> parsed = GsonUtils.getInstance().toObjectMap(rewritten);
        assertEquals("secret-one", parsed.get("one").toString());
        assertEquals("corrupted-cipher", parsed.get("two").toString());

        List<Pair<String, String>> allFailedPairs = Arrays.asList(Pair.of("one", "bad-1"), Pair.of("two", "bad-2"));
        ResponsiveException allDecryptFail = assertThrows(ResponsiveException.class,
                () -> CryptorUtil.crypt(decryptHandle, allFailedPairs, originalBody, exchange));
        assertEquals(ShenyuResultEnum.DECRYPTION_ERROR.getCode(), allDecryptFail.getCode());
        assertTrue(allDecryptFail.getMessage().contains("Decryption failed"));

        CryptorRuleHandler badEncryptHandle = aesHandle(CryptorStrategyFactory.ENCRYPT, "one,two", "all");
        badEncryptHandle.setEncryptKey("bad-key");
        ResponsiveException allEncryptFail = assertThrows(ResponsiveException.class,
                () -> CryptorUtil.crypt(badEncryptHandle, Arrays.asList(Pair.of("one", "a"), Pair.of("two", "b")), originalBody, exchange));
        assertEquals(ShenyuResultEnum.ENCRYPTION_ERROR.getCode(), allEncryptFail.getCode());
    }

    private static CryptorRuleHandler aesHandle(final String way, final String fieldNames, final String mapType) {
        CryptorRuleHandler handle = CryptorRuleHandler.newInstance();
        handle.setStrategyName("aes");
        handle.setWay(way);
        handle.setFieldNames(fieldNames);
        handle.setMapType(mapType);
        handle.setEncryptKey(AES_KEY);
        handle.setDecryptKey(AES_KEY);
        return handle;
    }
}
