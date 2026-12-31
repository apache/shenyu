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

package org.apache.shenyu.plugin.api.utils;

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.convert.rule.RedirectHandle;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import org.springframework.http.HttpMethod;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;

import java.net.URI;
import java.util.Map;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests request target assembly and path selection after a rewrite.
 */
class RequestUrlUtilsTest {

    private static final String UPSTREAM = "https://backend.test";

    @Test
    void testUsesRealPathAndPlainQuery() {
        MockServerWebExchange exchange = exchange("/gateway?category=books&limit=10");
        addContext(exchange, "/catalog/items");
        exchange.getAttributes().put(Constants.REWRITE_URI, " ");

        URI target = RequestUrlUtils.buildRequestUri(exchange, UPSTREAM);

        assertEquals(URI.create("https://backend.test/catalog/items?category=books&limit=10"), target);
    }

    @Test
    void testUsesRewriteInsteadOfRealPath() {
        MockServerWebExchange exchange = exchange("/gateway");
        addContext(exchange, "/original");
        exchange.getAttributes().put(Constants.REWRITE_URI, "/rewritten");

        assertEquals(URI.create("https://backend.test/rewritten"), RequestUrlUtils.buildRequestUri(exchange, UPSTREAM));
    }

    @Test
    void testKeepsTargetWhenRealPathIsBlank() {
        MockServerWebExchange exchange = exchange("/gateway");
        addContext(exchange, "");

        assertEquals(URI.create("https://backend.test/base"), RequestUrlUtils.buildRequestUri(exchange, UPSTREAM + "/base"));
    }

    @Test
    void testEncodesQueryIndependentlyOfAnAlreadyEncodedPath() {
        MockServerWebExchange exchange = exchange("/gateway?name=a+b&flag&flag=");
        addContext(exchange, "/objects/a%2Fb");

        URI target = RequestUrlUtils.buildRequestUri(exchange, UPSTREAM);

        assertEquals("/objects/a%2Fb", target.getRawPath());
        assertEquals("name=a%20b&flag&flag=", target.getRawQuery());
    }

    @Test
    void testReencodesLegacyQueryWithoutDoubleEncoding() {
        MockServerWebExchange exchange = exchange("/gateway?name=a%26b&label=%2520");
        addContext(exchange, "/objects");

        URI target = RequestUrlUtils.buildRequestUri(exchange, UPSTREAM);

        assertEquals("name=a%26b&label=%2520", target.getRawQuery());
    }

    @Test
    void testInsertsRawQueryBeforeTargetFragment() {
        MockServerWebExchange exchange = exchange("/gateway?tag=a%2bb&flag&tag=c+d");
        exchange.getAttributes().put(Constants.REWRITE_URI, "/rewritten#section");
        exchange.getAttributes().put(Constants.PRESERVE_RAW_QUERY, true);

        URI target = RequestUrlUtils.buildRequestUri(exchange, UPSTREAM);

        assertEquals("/rewritten", target.getRawPath());
        assertEquals("tag=a%2bb&flag&tag=c+d", target.getRawQuery());
        assertEquals("section", target.getRawFragment());
    }

    @Test
    void testExplicitTargetQueryTakesPrecedence() {
        MockServerWebExchange exchange = exchange("/gateway?from=request");
        exchange.getAttributes().put(Constants.REWRITE_URI, "/rewritten?configured=1#section");
        exchange.getAttributes().put(Constants.PRESERVE_RAW_QUERY, true);

        URI target = RequestUrlUtils.buildRequestUri(exchange, UPSTREAM);

        assertEquals("configured=1", target.getRawQuery());
        assertEquals("section", target.getRawFragment());
    }

    @Test
    void testAbsentRawQueryDoesNotAddAQueryToTheTarget() {
        MockServerWebExchange exchange = exchange("/gateway");
        exchange.getAttributes().put(Constants.REWRITE_URI, "/rewritten");
        exchange.getAttributes().put(Constants.PRESERVE_RAW_QUERY, true);

        assertNull(RequestUrlUtils.buildRequestUri(exchange, UPSTREAM).getRawQuery());
    }

    @Test
    void testPreservesAnEmptyRequestQueryBeforeTheFragment() {
        MockServerWebExchange exchange = exchange("/gateway?");
        exchange.getAttributes().put(Constants.REWRITE_URI, "/rewritten#section");
        exchange.getAttributes().put(Constants.PRESERVE_RAW_QUERY, true);

        assertEquals("https://backend.test/rewritten?#section", RequestUrlUtils.buildRequestUri(exchange, UPSTREAM).toString());
    }

    @ParameterizedTest
    @MethodSource("rewriteAttributes")
    void testResolvesRewrittenRawPath(final Map<String, String> attributes, final String expected, final boolean hasRewrite) {
        MockServerWebExchange exchange = exchange("/gateway/a%2Fb?ignored=1");
        addContext(exchange, "/real%2Fpath");
        exchange.getAttributes().putAll(attributes);

        assertEquals(expected, RequestUrlUtils.getRewrittenRawPath(exchange));
        assertEquals(hasRewrite, RequestUrlUtils.hasRewrittenRawPath(exchange));
    }

    @Test
    void testPrefixesRealUrlEvenWhenItSharesTheContextPathPrefix() {
        MockServerWebExchange exchange = exchange("/gateway/http/nested");
        addContext(exchange, "/http/nested");
        exchange.getAttributes().put(Constants.CONTEXT_PATH, "/http");

        assertEquals("/http/http/nested", RequestUrlUtils.getRewrittenRawPath(exchange));
    }

    @Test
    void testFallsBackToOriginalRawPathWithoutContext() {
        MockServerWebExchange exchange = exchange("/gateway/a%2Fb?ignored=1");
        exchange.getAttributes().put(Constants.REWRITE_URI, "/rewritten");
        exchange.getAttributes().put(Constants.REWRITE_CONTEXT_PATH, "/new-context");

        assertEquals("/gateway/a%2Fb", RequestUrlUtils.getRewrittenRawPath(exchange));
        assertFalse(RequestUrlUtils.hasRewrittenRawPath(exchange));
    }

    @Test
    void testUsesRootRedirectUriBeforeRewriteUriAndKeepsHandle() {
        MockServerWebExchange exchange = exchange("/gateway/a%2Fb?ignored=1");
        addContext(exchange, "/real%2Fpath");
        exchange.getAttributes().put(Constants.REWRITE_URI, "/rewritten");
        RedirectHandle redirectHandle = redirectHandle("/redirected/path");
        exchange.getAttributes().put(Constants.REDIRECT_HANDLE, redirectHandle);

        assertEquals("/redirected/path", RequestUrlUtils.getRewrittenRawPath(exchange));
        assertTrue(RequestUrlUtils.hasRootRedirectUri(exchange));
        assertSame(redirectHandle, exchange.getAttribute(Constants.REDIRECT_HANDLE));
    }

    @Test
    void testUsesRootRedirectUriWithoutContext() {
        MockServerWebExchange exchange = exchange("/gateway");
        exchange.getAttributes().put(Constants.REDIRECT_HANDLE, redirectHandle("/redirected/path"));

        assertEquals("/redirected/path", RequestUrlUtils.getRewrittenRawPath(exchange));
        assertTrue(RequestUrlUtils.hasRootRedirectUri(exchange));
    }

    @Test
    void testFallsBackToRewriteUriWhenRedirectUriIsNotRootPath() {
        MockServerWebExchange exchange = exchange("/gateway/a%2Fb?ignored=1");
        addContext(exchange, "/real%2Fpath");
        exchange.getAttributes().put(Constants.REWRITE_URI, "/rewritten");
        RedirectHandle redirectHandle = redirectHandle("https://example.com/target");
        exchange.getAttributes().put(Constants.REDIRECT_HANDLE, redirectHandle);

        assertEquals("/rewritten", RequestUrlUtils.getRewrittenRawPath(exchange));
        assertFalse(RequestUrlUtils.hasRootRedirectUri(exchange));
        assertSame(redirectHandle, exchange.getAttribute(Constants.REDIRECT_HANDLE));
    }

    @Test
    void testFallsBackToRewriteUriWhenRedirectUriIsBlank() {
        MockServerWebExchange exchange = exchange("/gateway/a%2Fb?ignored=1");
        addContext(exchange, "/real%2Fpath");
        exchange.getAttributes().put(Constants.REWRITE_URI, "/rewritten");
        RedirectHandle redirectHandle = redirectHandle(null);
        exchange.getAttributes().put(Constants.REDIRECT_HANDLE, redirectHandle);

        assertEquals("/rewritten", RequestUrlUtils.getRewrittenRawPath(exchange));
        assertFalse(RequestUrlUtils.hasRootRedirectUri(exchange));
        assertSame(redirectHandle, exchange.getAttribute(Constants.REDIRECT_HANDLE));
    }

    @Test
    void testHasRootRedirectUriIsFalseWithoutRootHandle() {
        MockServerWebExchange exchange = exchange("/gateway");

        assertFalse(RequestUrlUtils.hasRootRedirectUri(exchange));

        exchange.getAttributes().put(Constants.REDIRECT_HANDLE, redirectHandle(null));

        assertFalse(RequestUrlUtils.hasRootRedirectUri(exchange));
    }

    private static Stream<Arguments> rewriteAttributes() {
        return Stream.of(
                Arguments.of(Map.of(Constants.REWRITE_CONTEXT_PATH, "/new", Constants.REWRITE_URI, "/rewritten",
                        Constants.CONTEXT_PATH, "/old"), "/new/rewritten", true),
                Arguments.of(Map.of(Constants.REWRITE_CONTEXT_PATH, "/new", Constants.REWRITE_URI, " ",
                        Constants.CONTEXT_PATH, "/old"), "/new/real%2Fpath", true),
                Arguments.of(Map.of(Constants.REWRITE_CONTEXT_PATH, " ", Constants.CONTEXT_PATH, "/old"), "/old/real%2Fpath", false),
                Arguments.of(Map.of(Constants.REWRITE_URI, "/no-context-rewrite"), "/no-context-rewrite", true),
                Arguments.of(Map.of(Constants.REWRITE_CONTEXT_PATH, "/new", Constants.REWRITE_URI, "/new/rewritten",
                        Constants.CONTEXT_PATH, "/old"), "/new/rewritten", true),
                Arguments.of(Map.of(Constants.CONTEXT_PATH, "/old", Constants.REWRITE_URI, "/old/rewritten"), "/old/rewritten", true));
    }

    private static RedirectHandle redirectHandle(final String redirectUri) {
        RedirectHandle redirectHandle = new RedirectHandle();
        redirectHandle.setRedirectURI(redirectUri);
        return redirectHandle;
    }

    private static MockServerWebExchange exchange(final String uri) {
        return MockServerWebExchange.from(MockServerHttpRequest.method(HttpMethod.GET, URI.create(uri)));
    }

    private static void addContext(final MockServerWebExchange exchange, final String realPath) {
        ShenyuContext context = new ShenyuContext();
        context.setRealUrl(realPath);
        exchange.getAttributes().put(Constants.CONTEXT, context);
    }
}
