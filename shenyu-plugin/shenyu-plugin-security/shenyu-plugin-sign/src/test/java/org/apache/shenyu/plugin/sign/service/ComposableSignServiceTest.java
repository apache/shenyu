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

package org.apache.shenyu.plugin.sign.service;

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.common.dto.AppAuthData;
import org.apache.shenyu.common.dto.AuthPathData;
import org.apache.shenyu.plugin.sign.api.SignParameters;
import org.apache.shenyu.plugin.sign.api.VerifyResult;
import org.apache.shenyu.plugin.sign.extractor.DefaultExtractor;
import org.apache.shenyu.plugin.sign.provider.DefaultSignProvider;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;
import org.springframework.test.util.ReflectionTestUtils;

import java.net.URI;
import java.util.Arrays;
import java.util.Collections;
import java.util.function.BiFunction;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test for ComposableSignService#skipSignExchange.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class ComposableSignServiceTest {

    private ComposableSignService signService;

    @BeforeEach
    public void setUp() {
        this.signService = new ComposableSignService(new DefaultExtractor(), new DefaultSignProvider());
    }

    private boolean skipSignExchange(final String module, final String rpcType) {
        ShenyuContext context = new ShenyuContext();
        context.setModule(module);
        context.setRpcType(rpcType);
        return Boolean.TRUE.equals(ReflectionTestUtils.invokeMethod(this.signService, "skipSignExchange", context));
    }

    @Test
    public void testSkipSignExchangeForSupportedPlugins() {
        assertTrue(skipSignExchange("divide-http", "http"));
        assertTrue(skipSignExchange("springCloud-http", "http"));
        assertTrue(skipSignExchange("websocket-ws", "ws"));
    }

    @Test
    public void testSkipSignExchangeWithMismatchedRpcType() {
        assertFalse(skipSignExchange("divide-http", "grpc"));
        assertFalse(skipSignExchange("springCloud-grpc", "http"));
    }

    @Test
    public void testSkipSignExchangeForUnsupportedPlugin() {
        assertFalse(skipSignExchange("dubbo-http", "http"));
        assertFalse(skipSignExchange("grpc-http", "http"));
    }

    @Test
    public void testSkipSignExchangeWithMalformedModule() {
        assertFalse(skipSignExchange("http", "http"));
        assertFalse(skipSignExchange("divide-", ""));
        assertFalse(skipSignExchange("", "http"));
        assertFalse(skipSignExchange("divide-springCloud-http", "http"));
        assertFalse(skipSignExchange("divide-null", null));
        assertFalse(skipSignExchange("divide- ", " "));
    }

    @Test
    public void testMatchesDefaultModule() {
        assertTrue(ComposableSignService.matchesDefaultModule("divide-http", "http", "divide"));
        assertTrue(ComposableSignService.matchesDefaultModule("springCloud-springCloud", "springCloud", "springCloud"));
        assertFalse(ComposableSignService.matchesDefaultModule("divide-", "", "divide"));
        assertFalse(ComposableSignService.matchesDefaultModule("divide-null", null, "divide"));
        assertFalse(ComposableSignService.matchesDefaultModule("divide- ", " ", "divide"));
        assertFalse(ComposableSignService.matchesDefaultModule("divide-http", "dubbo", "divide"));
        assertFalse(ComposableSignService.matchesDefaultModule("custom-http", "http", "divide"));
        assertFalse(ComposableSignService.matchesDefaultModule(null, "http", "divide"));
    }

    @Test
    public void testVerifySignRejectsNullAndMismatchedSignatures() {
        BiFunction<String, SignParameters, String> fixedSign = (key, params) -> "abcdef0123456789";
        BiFunction<String, SignParameters, String> nullSign = (key, params) -> null;

        SignParameters validParams = new SignParameters("1.0.0", "appKey", "1700000000000", "abcdef0123456789", URI.create("/uri"), "MD5");
        VerifyResult validResult = ReflectionTestUtils.invokeMethod(this.signService, "verifySign", "secret", validParams, fixedSign, "req-1", "/uri");
        assertEquals(VerifyResult.success(), validResult);

        SignParameters prefixMatchParams = new SignParameters("1.0.0", "appKey", "1700000000000", "abcdef0123456780", URI.create("/uri"), "MD5");
        VerifyResult prefixMismatchResult = ReflectionTestUtils.invokeMethod(this.signService, "verifySign", "secret", prefixMatchParams, fixedSign, "req-2", "/uri");
        assertEquals(VerifyResult.fail(Constants.SIGN_VALUE_IS_ERROR), prefixMismatchResult);

        SignParameters nullSignatureParams = new SignParameters("1.0.0", "appKey", "1700000000000", null, URI.create("/uri"), "MD5");
        VerifyResult bothNullResult = ReflectionTestUtils.invokeMethod(this.signService, "verifySign", "secret", nullSignatureParams, nullSign, "req-3", "/uri");
        assertEquals(VerifyResult.fail(Constants.SIGN_VALUE_IS_ERROR), bothNullResult);
    }

    @Test
    public void testSignatureEquals() {
        assertTrue(ComposableSignService.signatureEquals("abcdef0123456789", "abcdef0123456789"));
        assertTrue(ComposableSignService.signatureEquals("", ""));
        assertFalse(ComposableSignService.signatureEquals("abcdef0123456789", "0bcdef0123456789"));
        assertFalse(ComposableSignService.signatureEquals("abcdef0123456789", "abcdef0123456780"));
        assertFalse(ComposableSignService.signatureEquals("abcdef0123456789", "abcdef012345678"));
        assertFalse(ComposableSignService.signatureEquals("abcdef0123456789", "ABCDEF0123456789"));
        assertFalse(ComposableSignService.signatureEquals(null, "abcdef0123456789"));
        assertFalse(ComposableSignService.signatureEquals("abcdef0123456789", null));
        assertFalse(ComposableSignService.signatureEquals(null, null));
    }

    private boolean pathAllowed(final String method, final String authorizedPath) throws Exception {
        final AppAuthData appAuthData = AppAuthData.builder().open(true).pathDataList(
                Collections.singletonList(AuthPathData.builder().appName("consumer").path(authorizedPath).enabled(true).build())).build();
        final SignParameters signParameters = new SignParameters("2.0.0", "key", "1", "sign", new URI("http://localhost" + "/openapi/demo/order"), "HS256");
        final VerifyResult result = ReflectionTestUtils.invokeMethod(signService, "verifyPath", appAuthData, signParameters, "req-1", "/openapi/demo/order", method);
        return result.isSuccess();
    }

    @Test
    public void plainAuthorizedPathAllowsEveryMethod() throws Exception {
        assertTrue(pathAllowed("GET", "/openapi/demo/**"));
        assertTrue(pathAllowed("POST", "/openapi/demo/**"));
    }

    @Test
    public void methodAuthorizedPathAllowsOnlyThatMethod() throws Exception {
        assertTrue(pathAllowed("GET", "GET /openapi/demo/**"));
        assertFalse(pathAllowed("POST", "GET /openapi/demo/**"));
    }

    @Test
    public void credentialMayHoldDifferentMethodsOfTheSamePath() throws Exception {
        final AppAuthData appAuthData = AppAuthData.builder().open(true).pathDataList(Arrays.asList(
                AuthPathData.builder().appName("consumer").path("GET /openapi/demo/order").enabled(true).build(),
                AuthPathData.builder().appName("consumer").path("PUT /openapi/demo/order").enabled(true).build())).build();
        final SignParameters get = new SignParameters("2.0.0", "key", "1", "sign", new URI("http://localhost/openapi/demo/order"), "HS256");
        final VerifyResult asGet = ReflectionTestUtils.invokeMethod(signService, "verifyPath", appAuthData, get, "req-1", "/openapi/demo/order", "GET");
        final VerifyResult asPut = ReflectionTestUtils.invokeMethod(signService, "verifyPath", appAuthData, get, "req-1", "/openapi/demo/order", "put");
        final VerifyResult asDelete = ReflectionTestUtils.invokeMethod(signService, "verifyPath", appAuthData, get, "req-1", "/openapi/demo/order", "DELETE");
        assertTrue(asGet.isSuccess());
        assertTrue(asPut.isSuccess());
        assertFalse(asDelete.isSuccess());
    }
}
