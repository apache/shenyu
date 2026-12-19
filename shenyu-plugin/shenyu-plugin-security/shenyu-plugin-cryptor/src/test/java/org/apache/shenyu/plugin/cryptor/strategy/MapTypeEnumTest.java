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

package org.apache.shenyu.plugin.cryptor.strategy;

import org.apache.commons.lang3.tuple.Pair;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.cryptor.handler.CryptorRuleHandler;
import org.junit.jupiter.api.Test;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;

import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.Base64;
import java.util.Collections;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * Test case for {@link MapTypeEnum}.
 */
public final class MapTypeEnumTest {

    private static final String AES_KEY = Base64.getEncoder().encodeToString("0123456789abcdef".getBytes(StandardCharsets.UTF_8));

    @Test
    public void mapTypeResolvesCaseInsensitivelyAndDefaultsToAllTest() {
        assertEquals(MapTypeEnum.ALL, MapTypeEnum.mapType("all"));
        assertEquals(MapTypeEnum.ALL, MapTypeEnum.mapType("ALL"));
        assertEquals(MapTypeEnum.FIELD, MapTypeEnum.mapType("field"));
        assertEquals(MapTypeEnum.FIELD, MapTypeEnum.mapType("FIELD"));
        assertEquals(MapTypeEnum.ALL, MapTypeEnum.mapType("unknown"));
        assertEquals(MapTypeEnum.ALL, MapTypeEnum.mapType(""));
        assertEquals(MapTypeEnum.ALL, MapTypeEnum.mapType(null));
    }

    @Test
    public void mapSingleAndPairListBehaviorTest() {
        String originalBody = "{\"user\":{\"name\":\"alice\"},\"role\":\"admin\"}";

        assertEquals("replaced-value", MapTypeEnum.FIELD.map(originalBody, "replaced-value", "user.name"));

        String replacedSingle = MapTypeEnum.ALL.map(originalBody, "bob", "user.name");
        Map<String, Object> parsedSingle = GsonUtils.getInstance().toObjectMap(replacedSingle);
        assertEquals("admin", parsedSingle.get("role").toString());
        assertEquals("bob", GsonUtils.getInstance().toObjectMap(parsedSingle.get("user").toString()).get("name").toString());

        assertEquals(originalBody, MapTypeEnum.ALL.map(originalBody, null));
        assertEquals(originalBody, MapTypeEnum.ALL.map(originalBody, Collections.emptyList()));

        String replacedPairs = MapTypeEnum.ALL.map(originalBody,
                Arrays.asList(Pair.of("user.name", "carol"), Pair.of("role", "operator")));
        Map<String, Object> parsedPairs = GsonUtils.getInstance().toObjectMap(replacedPairs);
        assertEquals("operator", parsedPairs.get("role").toString());
        assertEquals("carol", GsonUtils.getInstance().toObjectMap(parsedPairs.get("user").toString()).get("name").toString());
    }

    @Test
    public void convertHandlesDelegationAndMissingFieldsTest() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/convert").build());
        String body = "{\"one\":\"alpha\",\"two\":\"beta\",\"keep\":\"stay\"}";

        CryptorRuleHandler singleUnderAll = aesEncryptHandle("one", "all");
        String singleConverted = MapTypeEnum.ALL.convert(body, singleUnderAll, exchange);
        Map<String, Object> singleMap = GsonUtils.getInstance().toObjectMap(singleConverted);
        assertNotEquals("alpha", singleMap.get("one").toString());
        assertEquals("beta", singleMap.get("two").toString());
        assertEquals("stay", singleMap.get("keep").toString());

        CryptorRuleHandler multiUnderField = aesEncryptHandle("one,two", "field");
        String multiConverted = MapTypeEnum.FIELD.convert(body, multiUnderField, exchange);
        Map<String, Object> multiMap = GsonUtils.getInstance().toObjectMap(multiConverted);
        assertNotEquals("alpha", multiMap.get("one").toString());
        assertNotEquals("beta", multiMap.get("two").toString());
        assertEquals("stay", multiMap.get("keep").toString());

        CryptorRuleHandler decryptHandle = aesDecryptHandle("one,two", "all");
        assertEquals(body, MapTypeEnum.ALL.convert(multiConverted, decryptHandle, exchange));

        assertNull(MapTypeEnum.FIELD.convert(body, aesEncryptHandle("missing", "field"), exchange));
        assertNull(MapTypeEnum.ALL.convert(body, aesEncryptHandle("missingOne,missingTwo", "all"), exchange));
    }

    private static CryptorRuleHandler aesEncryptHandle(final String fieldNames, final String mapType) {
        CryptorRuleHandler handle = CryptorRuleHandler.newInstance();
        handle.setStrategyName("aes");
        handle.setWay(CryptorStrategyFactory.ENCRYPT);
        handle.setFieldNames(fieldNames);
        handle.setMapType(mapType);
        handle.setEncryptKey(AES_KEY);
        return handle;
    }

    private static CryptorRuleHandler aesDecryptHandle(final String fieldNames, final String mapType) {
        CryptorRuleHandler handle = CryptorRuleHandler.newInstance();
        handle.setStrategyName("aes");
        handle.setWay(CryptorStrategyFactory.DECRYPT);
        handle.setFieldNames(fieldNames);
        handle.setMapType(mapType);
        handle.setDecryptKey(AES_KEY);
        return handle;
    }
}
