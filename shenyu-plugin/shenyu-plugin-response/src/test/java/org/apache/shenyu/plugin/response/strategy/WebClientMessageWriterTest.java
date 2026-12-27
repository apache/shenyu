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

package org.apache.shenyu.plugin.response.strategy;

import io.netty.buffer.PooledByteBufAllocator;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.enums.HeaderUniqueStrategyEnum;
import org.apache.shenyu.common.enums.UniqueHeaderEnum;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.utils.GatewayResponseCookies;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.core.io.buffer.NettyDataBuffer;
import org.springframework.core.io.buffer.NettyDataBufferFactory;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;
import org.springframework.http.codec.ServerCodecConfigurer;
import org.springframework.http.codec.support.DefaultServerCodecConfigurer;
import org.springframework.http.server.reactive.ServerHttpResponse;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.scheduler.Schedulers;
import reactor.test.StepVerifier;

import org.reactivestreams.Publisher;

import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.reset;
import static org.mockito.Mockito.when;

/**
 * The test case for {@link WebClientMessageWriter}.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public class WebClientMessageWriterTest {

    private ShenyuPluginChain chain;

    private WebClientMessageWriter webClientMessageWriter;

    @BeforeEach
    public void setup() {
        ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        SpringBeanUtils.getInstance().setApplicationContext(context);
        when(context.getBean(ShenyuResult.class)).thenReturn(mock(ShenyuResult.class));
        when(context.getBean(ServerCodecConfigurer.class)).thenReturn(new DefaultServerCodecConfigurer());
        chain = mock(ShenyuPluginChain.class);
        webClientMessageWriter = new WebClientMessageWriter();
    }

    @Test
    public void testWriteWith() {
        ServerWebExchange exchangeNormal = generateServerWebExchange(true);
        exchangeNormal.getResponse().setStatusCode(HttpStatus.OK);
        reset(chain);
        when(chain.execute(exchangeNormal)).thenReturn(Mono.empty());
        Mono<Void> monoSuccess = webClientMessageWriter.writeWith(exchangeNormal, chain);
        StepVerifier.create(monoSuccess).expectSubscription().verifyComplete();

        ServerWebExchange exchangeNullResponse = generateServerWebExchange(false);
        reset(chain);
        when(chain.execute(exchangeNullResponse)).thenReturn(Mono.empty());
        Mono<Void> monoNullResponse = webClientMessageWriter.writeWith(exchangeNullResponse, chain);
        StepVerifier.create(monoNullResponse).expectSubscription().verifyComplete();

        ServerWebExchange exchangeInternalServerError = generateServerWebExchange(true);
        exchangeInternalServerError.getResponse().setStatusCode(HttpStatus.INTERNAL_SERVER_ERROR);
        reset(chain);
        when(chain.execute(exchangeInternalServerError)).thenReturn(Mono.empty());
        Mono<Void> monoInternalServerError = webClientMessageWriter.writeWith(exchangeInternalServerError, chain);
        StepVerifier.create(monoInternalServerError).expectSubscription().verifyComplete();

        ServerWebExchange exchangeBadGateway = generateServerWebExchange(true);
        exchangeBadGateway.getResponse().setStatusCode(HttpStatus.BAD_GATEWAY);
        reset(chain);
        when(chain.execute(exchangeBadGateway)).thenReturn(Mono.empty());
        Mono<Void> monoBadGateway = webClientMessageWriter.writeWith(exchangeBadGateway, chain);
        StepVerifier.create(monoBadGateway).expectSubscription().verifyComplete();

        ServerWebExchange exchangeGatewayTimeout = generateServerWebExchange(true);
        exchangeGatewayTimeout.getResponse().setStatusCode(HttpStatus.GATEWAY_TIMEOUT);
        reset(chain);
        when(chain.execute(exchangeGatewayTimeout)).thenReturn(Mono.empty());
        Mono<Void> monoGatewayTimeout = webClientMessageWriter.writeWith(exchangeGatewayTimeout, chain);
        StepVerifier.create(monoGatewayTimeout).expectSubscription().verifyComplete();
    }

    @ParameterizedTest
    @EnumSource(HeaderUniqueStrategyEnum.class)
    public void testFinalResponseRetainsDeduplication(final HeaderUniqueStrategyEnum strategy) {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/headers").build());
        exchange.getResponse().getHeaders().set("X-Duplicate", "already-deduplicated");
        exchange.getResponse().getHeaders().setAccessControlAllowOrigin("https://allowed.example");
        HttpHeaders upstream = new HttpHeaders();
        upstream.put("X-Duplicate", List.of("first", "last", "last"));
        upstream.put("X-Unconfigured", List.of("one", "two"));
        upstream.setAccessControlAllowOrigin("*");
        ResponseEntity<Flux<DataBuffer>> response = new ResponseEntity<>(Flux.empty(), upstream, HttpStatus.OK);
        exchange.getAttributes().put(Constants.CLIENT_RESPONSE_ATTR, response);
        exchange.getAttributes().put(UniqueHeaderEnum.RESP_UNIQUE_HEADER.getName(), "X-Duplicate;X-Missing");
        exchange.getAttributes().put(UniqueHeaderEnum.RESP_UNIQUE_HEADER.getStrategy(), strategy);
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        StepVerifier.create(webClientMessageWriter.writeWith(exchange, chain)).verifyComplete();
        List<String> expected = strategy == HeaderUniqueStrategyEnum.RETAIN_UNIQUE
                ? List.of("first", "last") : List.of(strategy == HeaderUniqueStrategyEnum.RETAIN_FIRST ? "first" : "last");
        assertEquals(expected, exchange.getResponse().getHeaders().get("X-Duplicate"));
        assertEquals(List.of("one", "two"), exchange.getResponse().getHeaders().get("X-Unconfigured"));
        assertEquals("https://allowed.example", exchange.getResponse().getHeaders().getAccessControlAllowOrigin());
        assertEquals(List.of("first", "last", "last"), response.getHeaders().get("X-Duplicate"));
    }

    @Test
    public void testRedrawDoesNotCombineUpstreamCredentialsWithTheOriginOfTheGateway() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/cors").build());
        exchange.getResponse().getHeaders().setAccessControlAllowOrigin("https://frontend.example");
        exchange.getResponse().getHeaders().set(HttpHeaders.ACCESS_CONTROL_ALLOW_CREDENTIALS, "false");
        HttpHeaders upstream = new HttpHeaders();
        upstream.setAccessControlAllowOrigin("*");
        upstream.setAccessControlAllowCredentials(true);
        exchange.getAttributes().put(Constants.CLIENT_RESPONSE_ATTR, new ResponseEntity<>(Flux.empty(), upstream, HttpStatus.OK));
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        StepVerifier.create(webClientMessageWriter.writeWith(exchange, chain)).verifyComplete();
        assertEquals("https://frontend.example", exchange.getResponse().getHeaders().getAccessControlAllowOrigin());
        assertEquals(List.of("false"), exchange.getResponse().getHeaders().get(HttpHeaders.ACCESS_CONTROL_ALLOW_CREDENTIALS));
    }

    @Test
    public void testRedrawKeepsTheCorsHeadersOfTheGatewayForAnyOrigin() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/cors").build());
        HttpHeaders gateway = exchange.getResponse().getHeaders();
        gateway.setAccessControlAllowOrigin("https://frontend.example");
        gateway.set(HttpHeaders.ACCESS_CONTROL_ALLOW_METHODS, "GET,POST");
        gateway.set(HttpHeaders.ACCESS_CONTROL_MAX_AGE, "18000");
        HttpHeaders upstream = new HttpHeaders();
        upstream.setAccessControlAllowOrigin("*");
        upstream.set(HttpHeaders.ACCESS_CONTROL_ALLOW_METHODS, "*");
        upstream.set(HttpHeaders.ACCESS_CONTROL_EXPOSE_HEADERS, "X-Upstream");
        exchange.getAttributes().put(Constants.CLIENT_RESPONSE_ATTR, new ResponseEntity<>(Flux.empty(), upstream, HttpStatus.OK));
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        StepVerifier.create(webClientMessageWriter.writeWith(exchange, chain)).verifyComplete();
        assertEquals("https://frontend.example", gateway.getAccessControlAllowOrigin());
        assertEquals(List.of("GET,POST"), gateway.get(HttpHeaders.ACCESS_CONTROL_ALLOW_METHODS));
        assertEquals(List.of("18000"), gateway.get(HttpHeaders.ACCESS_CONTROL_MAX_AGE));
        assertEquals(List.of("X-Upstream"), gateway.get(HttpHeaders.ACCESS_CONTROL_EXPOSE_HEADERS));
    }

    @Test
    public void testRedrawKeepsGatewayCookieWhenUpstreamSetsCookies() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/sticky").build());
        exchange.getResponse().getHeaders().add(HttpHeaders.SET_COOKIE, "gateway=1");
        exchange.getResponse().getHeaders().set("X-Gateway", "keep");
        HttpHeaders upstream = new HttpHeaders();
        upstream.add(HttpHeaders.SET_COOKIE, "upstream=1");
        upstream.add(HttpHeaders.SET_COOKIE, "upstream=2");
        upstream.add("X-Multi", "upstream");
        ResponseEntity<Flux<DataBuffer>> response = new ResponseEntity<>(Flux.empty(), upstream, HttpStatus.OK);
        exchange.getAttributes().put(Constants.CLIENT_RESPONSE_ATTR, response);
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        StepVerifier.create(webClientMessageWriter.writeWith(exchange, chain)).verifyComplete();
        assertEquals(List.of("gateway=1", "upstream=1", "upstream=2"),
                exchange.getResponse().getHeaders().get(HttpHeaders.SET_COOKIE));
        assertEquals("keep", exchange.getResponse().getHeaders().getFirst("X-Gateway"));
        assertEquals(List.of("upstream"), exchange.getResponse().getHeaders().get("X-Multi"));
    }

    @Test
    public void testRedrawDoesNotDuplicateCookiesAfterPluginRetry() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/sticky").build());
        exchange.getResponse().getHeaders().add(HttpHeaders.SET_COOKIE, "gateway=1");
        HttpHeaders firstAttempt = new HttpHeaders();
        firstAttempt.add(HttpHeaders.SET_COOKIE, "attempt1=stale");
        HttpHeaders finalUpstream = new HttpHeaders();
        finalUpstream.add(HttpHeaders.SET_COOKIE, "upstream=1");
        finalUpstream.add(HttpHeaders.SET_COOKIE, "upstream=2");
        // Simulates WebClientPlugin copying response headers across a retry before the writer runs.
        GatewayResponseCookies.copyResponseHeaders(exchange, exchange.getResponse(), firstAttempt);
        GatewayResponseCookies.copyResponseHeaders(exchange, exchange.getResponse(), finalUpstream);
        ResponseEntity<Flux<DataBuffer>> response = new ResponseEntity<>(Flux.empty(), finalUpstream, HttpStatus.OK);
        exchange.getAttributes().put(Constants.CLIENT_RESPONSE_ATTR, response);
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        StepVerifier.create(webClientMessageWriter.writeWith(exchange, chain)).verifyComplete();
        assertEquals(List.of("gateway=1", "upstream=1", "upstream=2"),
                exchange.getResponse().getHeaders().get(HttpHeaders.SET_COOKIE));
    }

    @Test
    public void testRedrawDeduplicatesUpstreamCookiesBeforeMergingGatewayCookie() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/sticky").build());
        exchange.getAttributes().put(UniqueHeaderEnum.RESP_UNIQUE_HEADER.getName(), "Set-Cookie");
        exchange.getAttributes().put(UniqueHeaderEnum.RESP_UNIQUE_HEADER.getStrategy(), HeaderUniqueStrategyEnum.RETAIN_LAST);
        exchange.getResponse().getHeaders().add(HttpHeaders.SET_COOKIE, "gateway=1");
        HttpHeaders upstream = new HttpHeaders();
        upstream.add(HttpHeaders.SET_COOKIE, "upstream=1");
        upstream.add(HttpHeaders.SET_COOKIE, "upstream=2");
        HttpHeaders deduplicatedUpstream = new HttpHeaders();
        deduplicatedUpstream.add(HttpHeaders.SET_COOKIE, "upstream=2");
        GatewayResponseCookies.copyResponseHeaders(exchange, exchange.getResponse(), deduplicatedUpstream);
        ResponseEntity<Flux<DataBuffer>> response = new ResponseEntity<>(Flux.empty(), upstream, HttpStatus.OK);
        exchange.getAttributes().put(Constants.CLIENT_RESPONSE_ATTR, response);
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        StepVerifier.create(webClientMessageWriter.writeWith(exchange, chain)).verifyComplete();
        assertEquals(List.of("gateway=1", "upstream=2"),
                exchange.getResponse().getHeaders().get(HttpHeaders.SET_COOKIE));
    }

    @Test
    public void testRedrawDeduplicatesGatewayNonCookieUniqueHeader() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/sticky").build());
        exchange.getAttributes().put(UniqueHeaderEnum.RESP_UNIQUE_HEADER.getName(), "X-Gateway-Dup;Set-Cookie");
        exchange.getAttributes().put(UniqueHeaderEnum.RESP_UNIQUE_HEADER.getStrategy(), HeaderUniqueStrategyEnum.RETAIN_LAST);
        exchange.getResponse().getHeaders().add("X-Gateway-Dup", "first");
        exchange.getResponse().getHeaders().add("X-Gateway-Dup", "second");
        exchange.getResponse().getHeaders().add(HttpHeaders.SET_COOKIE, "gateway=1");
        HttpHeaders upstream = new HttpHeaders();
        upstream.add(HttpHeaders.SET_COOKIE, "upstream=1");
        upstream.add(HttpHeaders.SET_COOKIE, "upstream=2");
        ResponseEntity<Flux<DataBuffer>> response = new ResponseEntity<>(Flux.empty(), upstream, HttpStatus.OK);
        exchange.getAttributes().put(Constants.CLIENT_RESPONSE_ATTR, response);
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        StepVerifier.create(webClientMessageWriter.writeWith(exchange, chain)).verifyComplete();
        assertEquals(List.of("second"), exchange.getResponse().getHeaders().get("X-Gateway-Dup"));
        assertEquals(List.of("gateway=1", "upstream=2"),
                exchange.getResponse().getHeaders().get(HttpHeaders.SET_COOKIE));
    }

    @Test
    public void testWriteErrorDoesNotResubscribeResponseBody() {
        RuntimeException expected = new RuntimeException("write failed");
        AtomicInteger subscriptions = new AtomicInteger();
        NettyDataBufferFactory factory = new NettyDataBufferFactory(PooledByteBufAllocator.DEFAULT);
        NettyDataBuffer consumed = factory.allocateBuffer(1);
        NettyDataBuffer discarded = factory.allocateBuffer(1);
        Flux<DataBuffer> body = Flux.defer(() -> {
            subscriptions.incrementAndGet();
            return Flux.<DataBuffer>just(consumed, discarded).publishOn(Schedulers.immediate(), 2);
        });
        ResponseEntity<Flux<DataBuffer>> clientResponse = ResponseEntity.ok(body);
        ServerWebExchange exchange = mock(ServerWebExchange.class);
        ServerHttpResponse response = mock(ServerHttpResponse.class);
        when(exchange.getResponse()).thenReturn(response);
        when(response.getHeaders()).thenReturn(new HttpHeaders());
        when(exchange.getAttribute(Constants.CLIENT_RESPONSE_ATTR)).thenReturn(clientResponse);
        when(response.writeWith(any())).thenAnswer(invocation -> Flux.from((Publisher<DataBuffer>) invocation.getArgument(0))
                .take(1)
                .doOnNext(DataBufferUtils::release)
                .then(Mono.error(expected)));
        when(chain.execute(exchange)).thenReturn(Mono.empty());

        StepVerifier.create(webClientMessageWriter.writeWith(exchange, chain))
                .expectErrorMatches(error -> error == expected)
                .verify();

        assertEquals(1, subscriptions.get());
        assertEquals(0, consumed.getNativeBuffer().refCnt());
        assertEquals(0, discarded.getNativeBuffer().refCnt());
    }

    private ServerWebExchange generateServerWebExchange(final boolean haveResponse) {
        ResponseEntity mockResponse = mock(ResponseEntity.class);
        when(mockResponse.getHeaders()).thenReturn(mock(HttpHeaders.class));
        when(mockResponse.getBody()).thenReturn(Flux.empty());

        ServerWebExchange exchange = MockServerWebExchange
                .from(MockServerHttpRequest.get("/test").build());

        exchange.getAttributes().put(Constants.CONTEXT, mock(ShenyuContext.class));
        exchange.getAttributes().put(Constants.HTTP_URI, "/test");
        if (haveResponse) {
            exchange.getAttributes().put(Constants.CLIENT_RESPONSE_ATTR, mockResponse);
        }
        return exchange;
    }
}
