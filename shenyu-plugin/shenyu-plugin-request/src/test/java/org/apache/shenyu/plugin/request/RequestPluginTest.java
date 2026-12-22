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

package org.apache.shenyu.plugin.request;

import com.google.common.collect.ImmutableMap;
import com.google.common.collect.Lists;
import org.apache.commons.collections4.ListUtils;
import org.apache.commons.lang3.tuple.Pair;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.RequestHandle;
import org.apache.shenyu.common.dto.convert.rule.RequestHandle.ShenyuCookie;
import org.apache.shenyu.common.dto.convert.rule.RequestHandle.ShenyuRequestHeader;
import org.apache.shenyu.common.dto.convert.rule.RequestHandle.ShenyuRequestParameter;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.UniqueHeaderEnum;
import org.apache.shenyu.common.enums.HeaderUniqueStrategyEnum;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.base.utils.DeferredRequestHeader;
import org.apache.shenyu.plugin.request.handler.RequestPluginHandler;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EmptySource;
import org.junit.jupiter.params.provider.ValueSource;
import org.junit.jupiter.params.provider.CsvSource;
import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.Mockito;
import org.mockito.internal.util.collections.Sets;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.http.HttpCookie;
import org.springframework.http.HttpMethod;
import org.springframework.http.HttpHeaders;
import org.springframework.http.server.reactive.ServerHttpRequest;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.util.LinkedMultiValueMap;
import org.springframework.util.MultiValueMap;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.net.URI;
import java.util.Arrays;
import java.util.List;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.when;

/**
 * Request plugin test.
 */
@ExtendWith(MockitoExtension.class)
public class RequestPluginTest {
    @Mock
    private ShenyuPluginChain chain;

    private ServerWebExchange exchange;

    private RequestPlugin requestPlugin;

    private RuleData ruleData;

    @BeforeEach
    public void setup() {
        this.exchange = MockServerWebExchange.from(MockServerHttpRequest
                .get("localhost")
                .cookie(new HttpCookie("addKey", "oldValue"))
                .cookie(new HttpCookie("replaceKey", "oldValue"))
                .cookie(new HttpCookie("removeKey", "value"))
                .cookie(new HttpCookie("setKey", "oldValue"))
                .header("addKey", "oldValue")
                .header("replaceKey", "oldValue")
                .header("removeKey", "value")
                .header("setKey", "oldValue")
                .queryParam("addKey", "oldValue")
                .queryParam("replaceKey", "oldValue")
                .queryParam("removeKey", "value")
                .queryParam("setKey", "oldValue")
                .build());
        this.requestPlugin = new RequestPlugin();
        this.ruleData = new RuleData();
        this.ruleData.setSelectorId("test-selectorId");
        this.ruleData.setName("test-request-plugin");

        RequestHandle requestHandle = new RequestHandle();
        ShenyuRequestHeader requestHeader = requestHandle.new ShenyuRequestHeader(
                ImmutableMap.of("addKey", "addValue"), ImmutableMap.of("replaceKey", "newKey"),
                ImmutableMap.of("setKey", "newValue"), Sets.newSet("removeKey")
        );

        ShenyuRequestParameter requestParameter = requestHandle.new ShenyuRequestParameter(
                ImmutableMap.of("addKey", "addValue"), ImmutableMap.of("replaceKey", "newKey"),
                ImmutableMap.of("setKey", "newValue"), Sets.newSet("removeKey")
        );
        ShenyuCookie cookie = requestHandle.new ShenyuCookie(
                ImmutableMap.of("addKey", "addValue"), ImmutableMap.of("replaceKey", "newKey"),
                ImmutableMap.of("setKey", "newValue"), Sets.newSet("removeKey")
        );
        requestHandle.setHeader(requestHeader);
        requestHandle.setParameter(requestParameter);
        requestHandle.setCookie(cookie);

        RequestPluginHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(this.ruleData), requestHandle);
    }

    @Test
    public void testParameterOnlyRule() {
        ruleData.setHandle("{\"parameter\":{\"addParameters\":{\"partial\":\"value\"}}}");
        new RequestPluginHandler().handlerRule(ruleData);
        when(chain.execute(any())).thenReturn(Mono.empty());

        StepVerifier.create(requestPlugin.doExecute(exchange, chain, new SelectorData(), ruleData)).verifyComplete();

        ArgumentCaptor<ServerWebExchange> captor = ArgumentCaptor.forClass(ServerWebExchange.class);
        Mockito.verify(chain).execute(captor.capture());
        assertEquals("value", captor.getValue().getRequest().getQueryParams().getFirst("partial"));
        assertEquals("oldValue", captor.getValue().getRequest().getHeaders().getFirst("addKey"));
    }

    @ParameterizedTest
    @EmptySource
    @ValueSource(strings = {" ", "\t\r\n"})
    public void testClearedRuleStopsRequestTransformations(final String handle) {
        ruleData.setHandle(handle);
        new RequestPluginHandler().handlerRule(ruleData);
        when(chain.execute(any())).thenReturn(Mono.empty());

        StepVerifier.create(requestPlugin.doExecute(exchange, chain, new SelectorData(), ruleData)).verifyComplete();

        ArgumentCaptor<ServerWebExchange> captor = ArgumentCaptor.forClass(ServerWebExchange.class);
        Mockito.verify(chain).execute(captor.capture());
        ServerHttpRequest request = captor.getValue().getRequest();
        assertEquals(exchange.getRequest().getHeaders(), request.getHeaders());
        assertEquals(exchange.getRequest().getQueryParams(), request.getQueryParams());
        assertEquals(exchange.getRequest().getCookies(), request.getCookies());
    }

    @Test
    public void testCookieOnlyRule() {
        ruleData.setHandle("{\"cookie\":{\"addCookies\":{\"partial\":\"value\"}}}");
        new RequestPluginHandler().handlerRule(ruleData);
        when(chain.execute(any())).thenReturn(Mono.empty());

        StepVerifier.create(requestPlugin.doExecute(exchange, chain, new SelectorData(), ruleData)).verifyComplete();

        ArgumentCaptor<ServerWebExchange> captor = ArgumentCaptor.forClass(ServerWebExchange.class);
        Mockito.verify(chain).execute(captor.capture());
        assertTrue(captor.getValue().getRequest().getHeaders().getFirst(HttpHeaders.COOKIE).contains("partial=value"));
        assertEquals("oldValue", captor.getValue().getRequest().getQueryParams().getFirst("addKey"));
    }

    @Test
    public void testResponseDedupDoesNotRequireRequestStrategy() {
        RequestHandle handle = RequestPluginHandler.CACHED_HANDLE.get().obtainHandle(CacheKeyUtils.INST.getKey(ruleData));
        handle.setRequestHeaderUniqueStrategy(null);
        handle.setRespHeaderUniqueStrategy(HeaderUniqueStrategyEnum.RETAIN_FIRST);
        handle.setRespUniqueHeaders("X-Response");
        when(chain.execute(any())).thenReturn(Mono.empty());

        StepVerifier.create(requestPlugin.doExecute(exchange, chain, new SelectorData(), ruleData)).verifyComplete();

        assertEquals(HeaderUniqueStrategyEnum.RETAIN_FIRST, exchange.getAttribute(UniqueHeaderEnum.RESP_UNIQUE_HEADER.getStrategy()));
        assertEquals("X-Response", exchange.getAttribute(UniqueHeaderEnum.RESP_UNIQUE_HEADER.getName()));
    }

    @Test
    public void testNullResponseDedupStrategyIsIgnored() {
        RequestHandle handle = RequestPluginHandler.CACHED_HANDLE.get().obtainHandle(CacheKeyUtils.INST.getKey(ruleData));
        handle.setRespHeaderUniqueStrategy(null);
        handle.setRespUniqueHeaders("X-Response");
        when(chain.execute(any())).thenReturn(Mono.empty());

        StepVerifier.create(requestPlugin.doExecute(exchange, chain, new SelectorData(), ruleData)).verifyComplete();

        assertFalse(exchange.getAttributes().containsKey(UniqueHeaderEnum.RESP_UNIQUE_HEADER.getStrategy()));
        assertFalse(exchange.getAttributes().containsKey(UniqueHeaderEnum.RESP_UNIQUE_HEADER.getName()));
    }

    @Test
    public void testDoExecute() {
        SelectorData selectorData = mock(SelectorData.class);
        when(this.chain.execute(any())).thenReturn(Mono.empty());

        StepVerifier.create(requestPlugin.doExecute(this.exchange, this.chain, selectorData, this.ruleData)).expectSubscription().verifyComplete();

        ArgumentCaptor<ServerWebExchange> newExchange = ArgumentCaptor.forClass(ServerWebExchange.class);
        Mockito.verify(this.chain, times(1)).execute(newExchange.capture());

        ServerHttpRequest request = newExchange.getValue().getRequest();
        assertNotNull(request);
        HttpHeaders httpHeaders = request.getHeaders();
        assertNotNull(httpHeaders);
        assertEquals(Arrays.asList("oldValue", "addValue"), httpHeaders.get("addKey"));
        assertTrue(checkMapSizeAndEqualVal(httpHeaders.asMultiValueMap(), "newKey", "oldValue"));
        assertTrue(checkMapSizeAndEqualVal(httpHeaders.asMultiValueMap(), "setKey", "newValue"));
        assertFalse(httpHeaders.containsHeader("removeKey"));
        assertTrue(httpHeaders.containsHeader(HttpHeaders.COOKIE));

        LinkedMultiValueMap<String, String> cookies = getCookieMapFromHeader(httpHeaders);
        assertEquals(Arrays.asList("oldValue", "addValue"), cookies.get("addKey"));
        assertTrue(checkMapSizeAndEqualVal(cookies, "newKey", "oldValue"));
        assertTrue(checkMapSizeAndEqualVal(cookies, "setKey", "newValue"));
        assertFalse(cookies.containsKey("removeKey"));

        MultiValueMap<String, String> queryParams = request.getQueryParams();
        assertNotNull(queryParams);
        assertEquals(Arrays.asList("oldValue", "addValue"), queryParams.get("addKey"));
        assertTrue(checkMapSizeAndEqualVal(queryParams, "newKey", "oldValue"));
        assertTrue(checkMapSizeAndEqualVal(queryParams, "setKey", "newValue"));
        assertFalse(queryParams.containsKey("removeKey"));
    }

    @Test
    public void testDeferredHeaderModificationKeepsExchangeHeadersForRouteSelection() {
        ruleData.setHandle("{\"deferHeaderModification\":true,\"header\":{\"setHeaders\":{\"X-Mode\":\"rewritten\"},"
                + "\"addHeaders\":{\"X-Added\":\"added\"},\"removeHeaderKeys\":[\"X-Remove\"]}}");
        new RequestPluginHandler().handlerRule(ruleData);
        when(this.chain.execute(any())).thenReturn(Mono.empty());
        ServerWebExchange deferredExchange = MockServerWebExchange.from(MockServerHttpRequest.get("/test")
                .header("X-Mode", "original").header("X-Remove", "value").build());

        StepVerifier.create(requestPlugin.doExecute(deferredExchange, chain, new SelectorData(), ruleData)).verifyComplete();

        ArgumentCaptor<ServerWebExchange> captor = ArgumentCaptor.forClass(ServerWebExchange.class);
        Mockito.verify(chain).execute(captor.capture());
        ServerWebExchange routed = captor.getValue();
        assertEquals("original", routed.getRequest().getHeaders().getFirst("X-Mode"));
        assertEquals("value", routed.getRequest().getHeaders().getFirst("X-Remove"));
        assertEquals(1, routed.getRequest().getHeaders().get("X-Mode").size());

        HttpHeaders upstream = new HttpHeaders();
        upstream.addAll(routed.getRequest().getHeaders());
        DeferredRequestHeader.applyDeferred(routed, upstream);
        assertEquals("rewritten", upstream.getFirst("X-Mode"));
        assertEquals("added", upstream.getFirst("X-Added"));
        assertFalse(upstream.containsHeader("X-Remove"));
    }

    /**
     * test MultiValueMap whether contain the key and the value.
     */
    private boolean checkMapSizeAndEqualVal(final MultiValueMap<String, String> headersOrParams, final String key, final String value) {
        if (!headersOrParams.containsKey(key)) {
            return false;
        }
        if (headersOrParams.get(key).size() != 1) {
            return false;
        }
        return value.equals(headersOrParams.get(key).get(0));
    }

    private LinkedMultiValueMap<String, String> getCookieMapFromHeader(final HttpHeaders httpHeaders) {
        List<String> cookies = httpHeaders.get(HttpHeaders.COOKIE);
        return new LinkedMultiValueMap<>(ListUtils.emptyIfNull(cookies).stream().map(cookiePair -> cookiePair.split(";"))
                .flatMap(s ->
                        Arrays.stream(s).filter(cookie -> cookie.split("=").length == 2)
                                .map(cookie -> Pair.of(cookie.split("=")[0].trim(), Lists.newArrayList(cookie.split("=")[1].trim()))))
                .collect(Collectors.toMap(Pair::getKey, Pair::getValue, (current, added) -> {
                    current.addAll(added);
                    return current;
                })));
    }

    @Test
    public void testHeaderOnlyRulePreservesEncodedPath() {
        ruleData.setHandle("{\"header\":{\"setHeaders\":{\"X-Demo\":\"1\"}}}");
        new RequestPluginHandler().handlerRule(ruleData);
        ServerWebExchange encodedExchange = MockServerWebExchange.from(MockServerHttpRequest
                .method(HttpMethod.GET, URI.create("http://localhost/files/a%2Fb?x=hello%20world"))
                .build());
        when(chain.execute(any())).thenReturn(Mono.empty());

        StepVerifier.create(requestPlugin.doExecute(encodedExchange, chain, new SelectorData(), ruleData)).verifyComplete();

        ArgumentCaptor<ServerWebExchange> captor = ArgumentCaptor.forClass(ServerWebExchange.class);
        Mockito.verify(chain).execute(captor.capture());
        assertEquals("/files/a%2Fb", captor.getValue().getRequest().getURI().getRawPath());
        assertEquals("x=hello%20world", captor.getValue().getRequest().getURI().getRawQuery());
        assertEquals("1", captor.getValue().getRequest().getHeaders().getFirst("X-Demo"));
    }

    @Test
    public void testParameterRulePreservesEncodedPath() {
        ruleData.setHandle("{\"parameter\":{\"addParameters\":{\"added\":\"a b\"}}}");
        new RequestPluginHandler().handlerRule(ruleData);
        ServerWebExchange encodedExchange = MockServerWebExchange.from(MockServerHttpRequest
                .method(HttpMethod.GET, URI.create("http://localhost/files/a%2Fb?x=hello%20world"))
                .build());
        when(chain.execute(any())).thenReturn(Mono.empty());

        StepVerifier.create(requestPlugin.doExecute(encodedExchange, chain, new SelectorData(), ruleData)).verifyComplete();

        ArgumentCaptor<ServerWebExchange> captor = ArgumentCaptor.forClass(ServerWebExchange.class);
        Mockito.verify(chain).execute(captor.capture());
        URI requestUri = captor.getValue().getRequest().getURI();
        assertEquals("/files/a%2Fb", requestUri.getRawPath());
        assertEquals("x=hello%20world&added=a%20b", requestUri.getRawQuery());
    }

    @Test
    public void testParameterRulePreservesLiteralPlus() {
        ruleData.setHandle("{\"parameter\":{\"addParameters\":{\"added\":\"c+d\"}}}");
        new RequestPluginHandler().handlerRule(ruleData);
        ServerWebExchange encodedExchange = MockServerWebExchange.from(MockServerHttpRequest
                .method(HttpMethod.GET, URI.create("http://localhost/files?q=a%2Bb&s=a+b"))
                .build());
        when(chain.execute(any())).thenReturn(Mono.empty());

        StepVerifier.create(requestPlugin.doExecute(encodedExchange, chain, new SelectorData(), ruleData)).verifyComplete();

        ArgumentCaptor<ServerWebExchange> captor = ArgumentCaptor.forClass(ServerWebExchange.class);
        Mockito.verify(chain).execute(captor.capture());
        ServerHttpRequest result = captor.getValue().getRequest();
        assertEquals("q=a%2Bb&s=a%20b&added=c%2Bd", result.getURI().getRawQuery());
        assertEquals("a+b", result.getQueryParams().getFirst("q"));
        assertEquals("a b", result.getQueryParams().getFirst("s"));
        assertEquals("c+d", result.getQueryParams().getFirst("added"));
    }

    @Test
    public void testRemoveParameterRulePreservesEncodedPath() {
        ruleData.setHandle("{\"parameter\":{\"removeParameterKeys\":[\"x\"]}}");
        new RequestPluginHandler().handlerRule(ruleData);
        ServerWebExchange encodedExchange = MockServerWebExchange.from(MockServerHttpRequest
                .method(HttpMethod.GET, URI.create("http://localhost/files/a%2Fb?x=hello%20world&keep=1"))
                .build());
        when(chain.execute(any())).thenReturn(Mono.empty());

        StepVerifier.create(requestPlugin.doExecute(encodedExchange, chain, new SelectorData(), ruleData)).verifyComplete();

        ArgumentCaptor<ServerWebExchange> captor = ArgumentCaptor.forClass(ServerWebExchange.class);
        Mockito.verify(chain).execute(captor.capture());
        URI requestUri = captor.getValue().getRequest().getURI();
        assertEquals("/files/a%2Fb", requestUri.getRawPath());
        assertEquals("keep=1", requestUri.getRawQuery());
    }

    @Test
    public void testReplaceParameterRulePreservesEncodedPath() {
        ruleData.setHandle("{\"parameter\":{\"replaceParameterKeys\":{\"old\":\"new\"}}}");
        new RequestPluginHandler().handlerRule(ruleData);
        ServerWebExchange encodedExchange = MockServerWebExchange.from(MockServerHttpRequest
                .method(HttpMethod.GET, URI.create("http://localhost/files/a%2Fb?old=1"))
                .build());
        when(chain.execute(any())).thenReturn(Mono.empty());

        StepVerifier.create(requestPlugin.doExecute(encodedExchange, chain, new SelectorData(), ruleData)).verifyComplete();

        ArgumentCaptor<ServerWebExchange> captor = ArgumentCaptor.forClass(ServerWebExchange.class);
        Mockito.verify(chain).execute(captor.capture());
        URI requestUri = captor.getValue().getRequest().getURI();
        assertEquals("/files/a%2Fb", requestUri.getRawPath());
        assertEquals("new=1", requestUri.getRawQuery());
    }

    @ParameterizedTest
    @CsvSource({"X-Id,X-Id", "X-Id,x-id", "x-id,X-ID"})
    public void testHeaderRenamePreservesValuesForSameName(final String source, final String target) {
        ruleData.setHandle("{\"header\":{\"replaceHeaderKeys\":{\"" + source + "\":\"" + target + "\"}}}");
        new RequestPluginHandler().handlerRule(ruleData);
        ServerWebExchange requestExchange = MockServerWebExchange.from(MockServerHttpRequest.get("/test")
                .header("X-Id", "first", "second").build());
        when(chain.execute(any())).thenReturn(Mono.empty());

        StepVerifier.create(requestPlugin.doExecute(requestExchange, chain, new SelectorData(), ruleData)).verifyComplete();

        ArgumentCaptor<ServerWebExchange> captor = ArgumentCaptor.forClass(ServerWebExchange.class);
        Mockito.verify(chain).execute(captor.capture());
        assertEquals(Arrays.asList("first", "second"), captor.getValue().getRequest().getHeaders().get(target));
        assertEquals(Arrays.asList("first", "second"), requestExchange.getRequest().getHeaders().get("X-Id"));
    }

    @ParameterizedTest
    @CsvSource({"token=first&token=second", "token&token=&token=second"})
    public void testParameterIdentityRenamePreservesValuesAndOrder(final String query) {
        ruleData.setHandle("{\"parameter\":{\"replaceParameterKeys\":{\"token\":\"token\"}}}");
        new RequestPluginHandler().handlerRule(ruleData);
        ServerWebExchange requestExchange = MockServerWebExchange.from(MockServerHttpRequest
                .method(HttpMethod.GET, URI.create("http://localhost/files/a%2Fb?" + query + "&keep=1")).build());
        when(chain.execute(any())).thenReturn(Mono.empty());

        StepVerifier.create(requestPlugin.doExecute(requestExchange, chain, new SelectorData(), ruleData)).verifyComplete();

        ArgumentCaptor<ServerWebExchange> captor = ArgumentCaptor.forClass(ServerWebExchange.class);
        Mockito.verify(chain).execute(captor.capture());
        URI result = captor.getValue().getRequest().getURI();
        assertEquals(query + "&keep=1", result.getRawQuery());
        assertEquals("/files/a%2Fb", result.getRawPath());
    }

    @ParameterizedTest
    @CsvSource({"header,Old,New", "parameter,old,new", "parameter,Token,token"})
    public void testRenameStillMergesIntoExistingTarget(final String type, final String source, final String target) {
        String property = "header".equals(type) ? "replaceHeaderKeys" : "replaceParameterKeys";
        ruleData.setHandle("{\"" + type + "\":{\"" + property + "\":{\"" + source + "\":\"" + target + "\"}}}");
        new RequestPluginHandler().handlerRule(ruleData);
        ServerWebExchange requestExchange = MockServerWebExchange.from(MockServerHttpRequest
                .method(HttpMethod.GET, URI.create("http://localhost/test?" + source + "=first&" + source + "=second&" + target + "=existing"))
                .header(source, "first", "second").header(target, "existing").build());
        when(chain.execute(any())).thenReturn(Mono.empty());

        StepVerifier.create(requestPlugin.doExecute(requestExchange, chain, new SelectorData(), ruleData)).verifyComplete();

        ArgumentCaptor<ServerWebExchange> captor = ArgumentCaptor.forClass(ServerWebExchange.class);
        Mockito.verify(chain).execute(captor.capture());
        ServerHttpRequest result = captor.getValue().getRequest();
        MultiValueMap<String, String> values = "header".equals(type) ? result.getHeaders().asMultiValueMap() : result.getQueryParams();
        assertEquals(Arrays.asList("existing", "first", "second"), values.get(target));
        assertFalse(values.containsKey(source));
    }

    @ParameterizedTest
    @ValueSource(strings = {"header", "parameter"})
    public void testMissingRenameSourcePreservesTarget(final String type) {
        String property = "header".equals(type) ? "replaceHeaderKeys" : "replaceParameterKeys";
        ruleData.setHandle("{\"" + type + "\":{\"" + property + "\":{\"missing\":\"target\"}}}");
        new RequestPluginHandler().handlerRule(ruleData);
        ServerWebExchange requestExchange = MockServerWebExchange.from(MockServerHttpRequest
                .method(HttpMethod.GET, URI.create("http://localhost/test?target=kept"))
                .header("target", "kept").build());
        when(chain.execute(any())).thenReturn(Mono.empty());

        StepVerifier.create(requestPlugin.doExecute(requestExchange, chain, new SelectorData(), ruleData)).verifyComplete();

        ArgumentCaptor<ServerWebExchange> captor = ArgumentCaptor.forClass(ServerWebExchange.class);
        Mockito.verify(chain).execute(captor.capture());
        ServerHttpRequest result = captor.getValue().getRequest();
        assertEquals("kept", result.getHeaders().getFirst("target"));
        assertEquals("kept", result.getQueryParams().getFirst("target"));
    }

    @Test
    public void testGetOrder() {
        assertEquals(this.requestPlugin.getOrder(), PluginEnum.REQUEST.getCode());
    }

    @Test
    public void tesNamed() {
        assertEquals(this.requestPlugin.named(), PluginEnum.REQUEST.getName());
    }
}
