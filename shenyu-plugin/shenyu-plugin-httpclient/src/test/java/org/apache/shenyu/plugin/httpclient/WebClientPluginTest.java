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

package org.apache.shenyu.plugin.httpclient;

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.convert.rule.RequestHandle;
import org.apache.shenyu.common.enums.HeaderUniqueStrategyEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.common.enums.UniqueHeaderEnum;
import org.apache.shenyu.common.enums.RetryEnum;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.httpclient.exception.ShenyuUpstreamStatusException;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.utils.HttpRouteDeadline;
import org.apache.shenyu.plugin.api.utils.HttpRouteResponseHeaders;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.utils.DeferredRequestHeader;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.ArgumentCaptor;
import org.mockito.Captor;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferLimitException;
import org.springframework.core.io.buffer.DefaultDataBufferFactory;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpMethod;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.mock.http.client.reactive.MockClientHttpRequest;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.reactive.function.BodyInserter;
import org.springframework.web.reactive.function.client.ClientRequest;
import org.springframework.web.reactive.function.client.ClientResponse;
import org.springframework.web.reactive.function.client.ExchangeFunction;
import org.springframework.web.reactive.function.client.WebClient;
import org.springframework.web.server.ResponseStatusException;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Flux;
import reactor.test.StepVerifier;

import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.BDDMockito.given;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * The test case for WebClientPlugin.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class WebClientPluginTest {

    @Mock
    private ExchangeFunction exchangeFunction;

    @Captor
    private ArgumentCaptor<ClientRequest> captor;

    private WebClientPlugin webClientPlugin;

    @BeforeEach
    public void setup() {
        ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        SpringBeanUtils.getInstance().setApplicationContext(context);
        when(context.getBean(ShenyuResult.class)).thenReturn(mock(ShenyuResult.class));

        WebClient webClient = mockWebClientOK();
        webClientPlugin = new WebClientPlugin(webClient, Constants.BYTES_PER_MB);
    }

    /**
     * test case for WebClientPlugin {@link WebClientPlugin#execute(ServerWebExchange, ShenyuPluginChain)}.
     */
    @Test
    public void testExecuted() {
        final ShenyuPluginChain chainNoPathTest = mock(ShenyuPluginChain.class);
        final WebClient webClientNoPathTest = mockWebClientOK();
        ServerWebExchange exchangeNoPathTest = MockServerWebExchange
                .from(MockServerHttpRequest.get("/test").build());
        exchangeNoPathTest.getAttributes().put(Constants.CONTEXT, mock(ShenyuContext.class));
        WebClientPlugin webClientPluginNoPathTest = new WebClientPlugin(webClientNoPathTest, Constants.BYTES_PER_MB);
        Mono<Void> monoNoPathTest = webClientPluginNoPathTest.execute(exchangeNoPathTest, chainNoPathTest);
        StepVerifier.create(monoNoPathTest).expectSubscription().verifyComplete();

        final ShenyuPluginChain chainPostTest = mock(ShenyuPluginChain.class);
        final WebClient webClientPostTest = mockWebClientOK();
        ServerWebExchange exchangePostTest = MockServerWebExchange
                .from(MockServerHttpRequest.post("/test123?param=1").build());
        exchangePostTest.getAttributes().put(Constants.CONTEXT, mock(ShenyuContext.class));
        exchangePostTest.getAttributes().put(Constants.HTTP_URI, URI.create("/test123?param=1"));
        WebClientPlugin webClientPluginPostTest = new WebClientPlugin(webClientPostTest, Constants.BYTES_PER_MB);
        Mono<Void> monoPostTest = webClientPluginPostTest.execute(exchangePostTest, chainPostTest);
        StepVerifier.create(monoPostTest).expectSubscription().verifyError();

        final ShenyuPluginChain chainOkTest = mock(ShenyuPluginChain.class);
        final WebClient webClientOkTest = mockWebClientOK();
        WebClientPlugin webClientPluginOkTest = new WebClientPlugin(webClientOkTest, Constants.BYTES_PER_MB);
        Mono<Void> monoOkTest = webClientPluginOkTest.execute(generateServerWebExchange(), chainOkTest);
        StepVerifier.create(monoOkTest).expectSubscription().verifyError();

        final ShenyuPluginChain chainErrorTest = mock(ShenyuPluginChain.class);
        final WebClient webClientErrorTest = mockWebClientError();
        WebClientPlugin webClientPluginErrorTest = new WebClientPlugin(webClientErrorTest, Constants.BYTES_PER_MB);
        Mono<Void> monoErrorTest = webClientPluginErrorTest.execute(generateServerWebExchange(), chainErrorTest);
        StepVerifier.create(monoErrorTest).expectSubscription().verifyError();
    }

    /**
     * test case for WebClientPlugin {@link WebClientPlugin#skip(ServerWebExchange)}.
     */
    @Test
    public void testSkip() {
        ServerWebExchange exchangeNormal = generateServerWebExchange();
        assertTrue(webClientPlugin.skip(exchangeNormal));

        ServerWebExchange exchangeHttp = generateServerWebExchange();
        when(((ShenyuContext) exchangeHttp.getAttributes().get(Constants.CONTEXT)).getRpcType())
                .thenReturn(RpcTypeEnum.HTTP.getName());
        assertFalse(webClientPlugin.skip(exchangeHttp));
    }

    /**
     * test case for WebClientPlugin {@link WebClientPlugin#getOrder()}.
     */
    @Test
    public void testGetOrder() {
        assertEquals(PluginEnum.WEB_CLIENT.getCode(), webClientPlugin.getOrder());
    }

    /**
     * test case for WebClientPlugin {@link WebClientPlugin#named()}.
     */
    @Test
    public void testNamed() {
        assertEquals(PluginEnum.WEB_CLIENT.getName(), webClientPlugin.named());
    }

    /**
     * Test that a non-binary request body cannot exceed the configured in-memory limit.
     */
    @Test
    public void testRequestBodyExceedsMaxInMemorySize() {
        final int maxInMemorySize = 4;
        final WebClientPlugin plugin = new WebClientPlugin(mockWebClientOK(), maxInMemorySize);
        final DataBuffer body = DefaultDataBufferFactory.sharedInstance
                .wrap("12345".getBytes(StandardCharsets.UTF_8));
        final ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test")
                .contentType(MediaType.APPLICATION_JSON)
                .build());

        plugin.doRequest(exchange, HttpMethod.POST.name(), URI.create("/test"), Flux.just(body)).subscribe();
        final ClientRequest request = captor.getValue();
        final MockClientHttpRequest outputMessage = new MockClientHttpRequest(HttpMethod.POST, URI.create("/test"));
        final BodyInserter.Context context = mock(BodyInserter.Context.class);
        when(context.messageWriters()).thenReturn(Collections.emptyList());

        StepVerifier.create(request.body().insert(outputMessage, context))
                .expectError(DataBufferLimitException.class)
                .verify();
    }

    /**
     * Test that a byte-like request body streams past maxInMemorySize without aggregation.
     */
    @Test
    public void testByteRequestBodyStreamsBeyondMaxInMemorySize() {
        final int maxInMemorySize = 4;
        final WebClientPlugin plugin = new WebClientPlugin(mockWebClientOK(), maxInMemorySize);
        final DataBuffer body = DefaultDataBufferFactory.sharedInstance
                .wrap("12345".getBytes(StandardCharsets.UTF_8));
        final ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test")
                .contentType(MediaType.APPLICATION_OCTET_STREAM)
                .build());

        plugin.doRequest(exchange, HttpMethod.POST.name(), URI.create("/test"), Flux.just(body)).subscribe();
        final ClientRequest request = captor.getValue();
        final MockClientHttpRequest outputMessage = new MockClientHttpRequest(HttpMethod.POST, URI.create("/test"));
        final BodyInserter.Context context = mock(BodyInserter.Context.class);
        when(context.messageWriters()).thenReturn(Collections.emptyList());

        StepVerifier.create(request.body().insert(outputMessage, context))
                .verifyComplete();
        assertEquals("12345", outputMessage.getBodyAsString().block());
    }

    /**
     * Test that request headers use the configured deduplication strategy.
     */
    @Test
    public void testRequestHeadersAreDeduplicated() {
        final String headerName = "X-Test-Header";
        final ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/test")
                .header(headerName, "first", "last")
                .build());
        exchange.getAttributes().put(UniqueHeaderEnum.REQ_UNIQUE_HEADER.getName(), headerName);
        exchange.getAttributes().put(UniqueHeaderEnum.REQ_UNIQUE_HEADER.getStrategy(), HeaderUniqueStrategyEnum.RETAIN_LAST);

        StepVerifier.create(webClientPlugin.doRequest(exchange, HttpMethod.GET.name(), URI.create("/test"), Flux.empty()))
                .expectNextCount(1)
                .verifyComplete();

        assertEquals(Collections.singletonList("last"), captor.getValue().headers().get(headerName));
    }

    @Test
    public void testServerErrorTriggersFailover() {
        WebClientPlugin plugin = new WebClientPlugin(mockWebClientError(), Constants.BYTES_PER_MB);
        ServerWebExchange exchange = generateServerWebExchange();
        exchange.getAttributes().put(Constants.RETRY_STRATEGY, RetryEnum.FAILOVER.getName());

        StepVerifier.create(plugin.doRequest(exchange, HttpMethod.GET.name(), URI.create("/test"), Flux.empty()))
                .expectError(ShenyuUpstreamStatusException.class)
                .verify();
    }

    @Test
    public void testServerErrorAfterUpstreamRemoval() {
        final String selectorId = "webclient-removed-upstream";
        final UpstreamCacheManager cacheManager = UpstreamCacheManager.getInstance();
        final Upstream upstream = Upstream.builder().url("localhost:8080").healthCheckEnabled(false).build();
        cacheManager.submit(selectorId, Collections.singletonList(upstream));
        final ServerWebExchange exchange = generateServerWebExchange();
        exchange.getAttributes().put(Constants.HTTP_URI, URI.create("http://localhost:8080/test"));
        exchange.getAttributes().put(Constants.RETRY_STRATEGY, RetryEnum.FAILOVER.getName());
        exchange.getAttributes().put(Constants.HTTP_RETRY, 1);
        exchange.getAttributes().put(Constants.DIVIDE_SELECTOR_ID, selectorId);
        final ShenyuPluginChain chain = mock(ShenyuPluginChain.class);
        when(exchangeFunction.exchange(any())).thenAnswer(invocation -> Mono.defer(() -> {
            cacheManager.removeByKey(selectorId);
            return Mono.just(ClientResponse.create(HttpStatus.INTERNAL_SERVER_ERROR).build());
        }));
        final WebClientPlugin plugin = new WebClientPlugin(WebClient.builder().exchangeFunction(exchangeFunction).build(), Constants.BYTES_PER_MB);

        try {
            StepVerifier.create(plugin.execute(exchange, chain))
                    .expectErrorSatisfies(error -> {
                        assertTrue(error instanceof ResponseStatusException);
                        ResponseStatusException exception = (ResponseStatusException) error;
                        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, exception.getStatusCode());
                        assertEquals("CANNOT_FIND_HEALTHY_UPSTREAM_URL_AFTER_FAILOVER", exception.getReason());
                    })
                    .verify();
            verify(exchangeFunction, times(1)).exchange(any());
            verifyNoInteractions(chain);
        } finally {
            cacheManager.removeByKey(selectorId);
        }
    }

    @ParameterizedTest
    @EnumSource(HeaderUniqueStrategyEnum.class)
    public void testOutboundHeaderDeduplication(final HeaderUniqueStrategyEnum strategy) {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/test")
                .header("X-Duplicate", "first", "last", "last")
                .header(HttpHeaders.HOST, "original.example")
                .build());
        exchange.getAttributes().put(UniqueHeaderEnum.REQ_UNIQUE_HEADER.getName(), "X-Duplicate");
        exchange.getAttributes().put(UniqueHeaderEnum.REQ_UNIQUE_HEADER.getStrategy(), strategy);
        exchange.getAttributes().put(UniqueHeaderEnum.RESP_UNIQUE_HEADER.getName(), "X-Duplicate");
        exchange.getAttributes().put(UniqueHeaderEnum.RESP_UNIQUE_HEADER.getStrategy(), strategy);
        exchange.getResponse().getHeaders().set("X-Gateway", "preserved");
        ClientResponse response = ClientResponse.create(HttpStatus.OK).header("X-Duplicate", "first", "last", "last").build();
        when(exchangeFunction.exchange(captor.capture())).thenReturn(Mono.just(response));
        WebClientPlugin plugin = new WebClientPlugin(WebClient.builder().exchangeFunction(exchangeFunction).build(), Constants.BYTES_PER_MB);
        StepVerifier.create(plugin.doRequest(exchange, "GET", URI.create("http://upstream.example/test"), Flux.empty()))
                .expectNextCount(1).verifyComplete();
        List<String> expected = strategy == HeaderUniqueStrategyEnum.RETAIN_UNIQUE
                ? List.of("first", "last") : List.of(strategy == HeaderUniqueStrategyEnum.RETAIN_FIRST ? "first" : "last");
        assertEquals(expected, captor.getValue().headers().get("X-Duplicate"));
        assertEquals(expected, exchange.getResponse().getHeaders().get("X-Duplicate"));
        assertEquals(List.of("first", "last", "last"), exchange.getRequest().getHeaders().get("X-Duplicate"));
        assertFalse(captor.getValue().headers().containsKey(HttpHeaders.HOST));
        assertEquals("preserved", exchange.getResponse().getHeaders().getFirst("X-Gateway"));
    }

    @Test
    public void testUpstreamSetCookiePreservesGatewayCookie() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/test").build());
        exchange.getResponse().getHeaders().add(HttpHeaders.SET_COOKIE, "gateway=1");
        exchange.getResponse().getHeaders().set("X-Gateway", "keep");
        ClientResponse response = ClientResponse.create(HttpStatus.OK)
                .header(HttpHeaders.SET_COOKIE, "upstream=1", "upstream=2")
                .header("X-Multi", "upstream")
                .build();
        when(exchangeFunction.exchange(captor.capture())).thenReturn(Mono.just(response));
        WebClientPlugin plugin = new WebClientPlugin(WebClient.builder().exchangeFunction(exchangeFunction).build(), Constants.BYTES_PER_MB);
        StepVerifier.create(plugin.doRequest(exchange, "GET", URI.create("http://upstream.example/test"), Flux.empty()))
                .expectNextCount(1).verifyComplete();
        assertEquals(List.of("gateway=1", "upstream=1", "upstream=2"),
                exchange.getResponse().getHeaders().get(HttpHeaders.SET_COOKIE));
        assertEquals("keep", exchange.getResponse().getHeaders().getFirst("X-Gateway"));
        assertEquals(List.of("upstream"), exchange.getResponse().getHeaders().get("X-Multi"));
    }

    @Test
    public void testAnyOriginOfTheUpstreamKeepsTheOriginOfTheGateway() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/test").build());
        exchange.getResponse().getHeaders().setAccessControlAllowOrigin("https://frontend.example");
        exchange.getResponse().getHeaders().setAccessControlAllowCredentials(true);
        exchange.getResponse().getHeaders().set(HttpHeaders.ACCESS_CONTROL_ALLOW_METHODS, "GET,POST");
        ClientResponse response = ClientResponse.create(HttpStatus.OK)
                .header(HttpHeaders.ACCESS_CONTROL_ALLOW_ORIGIN, "*")
                .header(HttpHeaders.ACCESS_CONTROL_ALLOW_METHODS, "*")
                .build();
        when(exchangeFunction.exchange(captor.capture())).thenReturn(Mono.just(response));
        WebClientPlugin plugin = new WebClientPlugin(WebClient.builder().exchangeFunction(exchangeFunction).build(), Constants.BYTES_PER_MB);
        StepVerifier.create(plugin.doRequest(exchange, "GET", URI.create("http://upstream.example/test"), Flux.empty()))
                .expectNextCount(1).verifyComplete();
        assertEquals(List.of("https://frontend.example"), exchange.getResponse().getHeaders().get(HttpHeaders.ACCESS_CONTROL_ALLOW_ORIGIN));
        assertEquals(List.of("true"), exchange.getResponse().getHeaders().get(HttpHeaders.ACCESS_CONTROL_ALLOW_CREDENTIALS));
        assertEquals(List.of("GET,POST"), exchange.getResponse().getHeaders().get(HttpHeaders.ACCESS_CONTROL_ALLOW_METHODS));
    }

    @Test
    public void testResponseHeaderPolicyRunsOnUpstreamCookiesBeforeGatewayCookieMerge() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/test").build());
        exchange.getAttributes().put(UniqueHeaderEnum.RESP_UNIQUE_HEADER.getName(), "Set-Cookie");
        exchange.getAttributes().put(UniqueHeaderEnum.RESP_UNIQUE_HEADER.getStrategy(), HeaderUniqueStrategyEnum.RETAIN_LAST);
        exchange.getResponse().getHeaders().add(HttpHeaders.SET_COOKIE, "gateway=1");
        ClientResponse response = ClientResponse.create(HttpStatus.OK)
                .header(HttpHeaders.SET_COOKIE, "upstream=1", "upstream=2")
                .build();
        when(exchangeFunction.exchange(captor.capture())).thenReturn(Mono.just(response));
        WebClientPlugin plugin = new WebClientPlugin(WebClient.builder().exchangeFunction(exchangeFunction).build(), Constants.BYTES_PER_MB);
        StepVerifier.create(plugin.doRequest(exchange, "GET", URI.create("http://upstream.example/test"), Flux.empty()))
                .expectNextCount(1).verifyComplete();
        assertEquals(List.of("gateway=1", "upstream=2"), exchange.getResponse().getHeaders().get(HttpHeaders.SET_COOKIE));
    }

    @Test
    public void testRepeatedDoRequestIsIdempotentForGatewayAndUpstreamCookies() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/test").build());
        exchange.getResponse().getHeaders().add(HttpHeaders.SET_COOKIE, "gateway=1");
        ClientResponse first = ClientResponse.create(HttpStatus.OK)
                .header(HttpHeaders.SET_COOKIE, "attempt=1")
                .build();
        ClientResponse second = ClientResponse.create(HttpStatus.OK)
                .header(HttpHeaders.SET_COOKIE, "attempt=2")
                .build();
        when(exchangeFunction.exchange(captor.capture())).thenReturn(Mono.just(first), Mono.just(second));
        WebClientPlugin plugin = new WebClientPlugin(WebClient.builder().exchangeFunction(exchangeFunction).build(), Constants.BYTES_PER_MB);

        StepVerifier.create(plugin.doRequest(exchange, "GET", URI.create("http://upstream.example/test"), Flux.empty()))
                .expectNextCount(1).verifyComplete();
        assertEquals(List.of("gateway=1", "attempt=1"),
                exchange.getResponse().getHeaders().get(HttpHeaders.SET_COOKIE));

        StepVerifier.create(plugin.doRequest(exchange, "GET", URI.create("http://upstream.example/test"), Flux.empty()))
                .expectNextCount(1).verifyComplete();
        assertEquals(List.of("gateway=1", "attempt=2"),
                exchange.getResponse().getHeaders().get(HttpHeaders.SET_COOKIE));
    }

    @Test
    public void testDeferredRequestHeaderModificationAppliedToUpstream() {
        final MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/test")
                .header("X-Mode", "original").header("X-Remove", "value").build());
        RequestHandle.ShenyuRequestHeader header = new RequestHandle().new ShenyuRequestHeader();
        header.setSetHeaders(Map.of("X-Mode", "rewritten"));
        header.setAddHeaders(Map.of("X-Added", "added"));
        header.setRemoveHeaderKeys(Set.of("X-Remove"));
        DeferredRequestHeader.defer(exchange, header);
        when(exchangeFunction.exchange(captor.capture())).thenReturn(Mono.just(ClientResponse.create(HttpStatus.OK).build()));
        WebClientPlugin plugin = new WebClientPlugin(WebClient.builder().exchangeFunction(exchangeFunction).build(), Constants.BYTES_PER_MB);
        StepVerifier.create(plugin.doRequest(exchange, "GET", URI.create("http://upstream.example/test"), Flux.empty()))
                .expectNextCount(1).verifyComplete();
        assertEquals(List.of("rewritten"), captor.getValue().headers().get("X-Mode"));
        assertEquals(List.of("added"), captor.getValue().headers().get("X-Added"));
        assertFalse(captor.getValue().headers().containsKey("X-Remove"));
        assertEquals(List.of("original"), exchange.getRequest().getHeaders().get("X-Mode"));
    }

    @Test
    public void testDeduplicationPreservesConfiguredHost() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/test").header(HttpHeaders.HOST, "original.example").build());
        exchange.getAttributes().put(Constants.PRESERVE_HOST, true);
        when(exchangeFunction.exchange(captor.capture())).thenReturn(Mono.just(ClientResponse.create(HttpStatus.OK).build()));
        WebClientPlugin plugin = new WebClientPlugin(WebClient.builder().exchangeFunction(exchangeFunction).build(), Constants.BYTES_PER_MB);
        StepVerifier.create(plugin.doRequest(exchange, "GET", URI.create("http://upstream.example/test"), Flux.empty()))
                .expectNextCount(1).verifyComplete();
        assertEquals("original.example", captor.getValue().headers().getFirst(HttpHeaders.HOST));
    }

    @Test
    public void testTimedOutAdmissionGuardBlocksResponseMetadataAndCancelsBody() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/test").build());
        HttpRouteResponseHeaders guard = HttpRouteResponseHeaders.forAdmission();
        exchange.getAttributes().put(HttpRouteResponseHeaders.ATTRIBUTE, guard);
        exchange.getResponse().setStatusCode(HttpStatus.GATEWAY_TIMEOUT);
        exchange.getResponse().getHeaders().set(HttpHeaders.CONNECTION, "close");

        AtomicBoolean bodyCancelled = new AtomicBoolean();
        Flux<DataBuffer> body = Flux.<DataBuffer>never().doOnCancel(() -> bodyCancelled.set(true));
        ClientResponse response = ClientResponse.create(HttpStatus.OK)
                .header(HttpHeaders.CONTENT_TYPE, MediaType.TEXT_PLAIN_VALUE)
                .header("X-Upstream", "late")
                .body(body)
                .build();
        when(exchangeFunction.exchange(captor.capture())).thenAnswer(invocation -> {
            guard.restore(exchange);
            exchange.getAttributes().remove(HttpRouteResponseHeaders.ATTRIBUTE, guard);
            return Mono.just(response);
        });

        WebClientPlugin plugin = new WebClientPlugin(WebClient.builder().exchangeFunction(exchangeFunction).build(), Constants.BYTES_PER_MB);
        StepVerifier.create(plugin.doRequest(exchange, "GET", URI.create("http://upstream.example/test"), Flux.empty()))
                .verifyComplete();

        assertTrue(bodyCancelled.get());
        assertNull(exchange.getAttribute(Constants.CLIENT_RESPONSE_ATTR));
        assertNull(exchange.getAttribute(Constants.CLIENT_RESPONSE_RESULT_TYPE));
        assertEquals(HttpStatus.GATEWAY_TIMEOUT, exchange.getResponse().getStatusCode());
        assertEquals("close", exchange.getResponse().getHeaders().getFirst(HttpHeaders.CONNECTION));
        assertFalse(exchange.getResponse().getHeaders().containsKey("X-Upstream"));
    }

    @Test
    public void testFailoverReleaseBodyMarksAttemptReceivedToPreserveKeepAlive() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/test").build());
        HttpRouteDeadline attempt = new HttpRouteDeadline(0L);
        AtomicBoolean abandoned = new AtomicBoolean();
        attempt.onAbandon(() -> abandoned.set(true));
        exchange.getAttributes().put(HttpRouteDeadline.ATTEMPT, attempt);
        exchange.getAttributes().put(Constants.RETRY_STRATEGY, RetryEnum.FAILOVER.getName());
        WebClientPlugin plugin = new WebClientPlugin(mockWebClientError(), Constants.BYTES_PER_MB);

        StepVerifier.create(plugin.doRequest(exchange, HttpMethod.GET.name(), URI.create("/test"), Flux.empty()))
                .expectError(ShenyuUpstreamStatusException.class)
                .verify();

        attempt.abandon();
        assertFalse(abandoned.get());
    }

    private ServerWebExchange generateServerWebExchange() {
        ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/test").build());
        exchange.getAttributes().put(Constants.CONTEXT, mock(ShenyuContext.class));
        exchange.getAttributes().put(Constants.HTTP_URI, URI.create("/test"));
        return exchange;
    }

    private WebClient mockWebClientOK() {
        final ClientResponse.Headers headers = mock(ClientResponse.Headers.class);
        when(headers.asHttpHeaders()).thenReturn(new HttpHeaders());
        
        final ClientResponse mockResponse = mock(ClientResponse.class);
        when(mockResponse.statusCode()).thenReturn(HttpStatus.OK);
        when(mockResponse.headers()).thenReturn(headers);
        when(mockResponse.bodyToFlux(DataBuffer.class)).thenReturn(Flux.empty());
        when(mockResponse.bodyToMono(byte[].class)).thenReturn(Mono.just("{\"test\":\"ok\"}".getBytes()));
        when(mockResponse.releaseBody()).thenReturn(Mono.empty());
        given(this.exchangeFunction.exchange(this.captor.capture())).willReturn(Mono.just(mockResponse));
        return WebClient.builder().baseUrl("/test")
                .exchangeFunction(this.exchangeFunction)
                .apply(consumer -> consumer.defaultHeader("Accept", "application/json")
                        .defaultCookie("id", "test"))
                .build();
    }

    private WebClient mockWebClientError() {
        final ClientResponse response = ClientResponse.create(HttpStatus.INTERNAL_SERVER_ERROR).build();
        given(this.exchangeFunction.exchange(this.captor.capture())).willReturn(Mono.just(response));
        return WebClient.builder().baseUrl("/test")
                .exchangeFunction(this.exchangeFunction)
                .apply(consumer -> consumer.defaultHeader("Accept", "application/json")
                        .defaultCookie("id", "test"))
                .build();
    }
}
