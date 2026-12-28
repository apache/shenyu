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

package org.apache.shenyu.web.handler;

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.exception.StreamIdleTimeoutException;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.utils.HttpRouteDeadline;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.alert.AlarmService;
import org.apache.shenyu.plugin.base.circuitbreaker.LocalPoolRejectionException;
import org.apache.shenyu.web.drain.GatewayDrainTimeoutException;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.MockedStatic;
import org.mockito.junit.jupiter.MockitoExtension;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.http.HttpStatus;
import org.springframework.http.HttpStatusCode;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ResponseStatusException;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.lenient;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.mockingDetails;
import static org.mockito.Mockito.spy;

/**
 * test for GlobalErrorHandler.
 */
@ExtendWith(MockitoExtension.class)
public final class GlobalErrorHandlerTest {

    private static Logger loggerSpy;

    private static MockedStatic<LoggerFactory> loggerFactoryMockedStatic;

    private GlobalErrorHandler globalErrorHandler;

    @BeforeAll
    public static void beforeClass() {
        loggerSpy = spy(LoggerFactory.getLogger(GlobalErrorHandler.class));
        loggerFactoryMockedStatic = mockStatic(LoggerFactory.class);
        loggerFactoryMockedStatic.when(() -> LoggerFactory.getLogger(GlobalErrorHandler.class)).thenReturn(loggerSpy);
        loggerFactoryMockedStatic.when(() -> LoggerFactory.getLogger(anyString())).thenReturn(loggerSpy);
    }

    @AfterAll
    public static void afterClass() {
        loggerFactoryMockedStatic.close();
    }

    @BeforeEach
    public void setUp() {
        ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        SpringBeanUtils.getInstance().setApplicationContext(context);
        lenient().when(context.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult() {
        });
        lenient().when(context.getBean(AlarmService.class)).thenReturn(content -> {
        });
        lenient().when(context.getBean(ShenyuConfig.class)).thenReturn(new ShenyuConfig() {
        });

        globalErrorHandler = new GlobalErrorHandler();
    }

    @Test
    public void testCommittedRouteTimeoutPropagatesToTransport() {
        ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/"));
        exchange.getAttributes().put(HttpRouteDeadline.REQUEST, new HttpRouteDeadline(100));
        exchange.getResponse().getHeaders().add("Content-Encoding", "gzip");
        ResponseStatusException failure = HttpRouteDeadline.gatewayTimeout(null);
        globalErrorHandler.handle(exchange, failure).block();
        assertEquals(HttpStatus.GATEWAY_TIMEOUT, exchange.getResponse().getStatusCode());
        assertTrue(exchange.getResponse().getHeaders().getOrEmpty("Content-Encoding").isEmpty());
        assertTrue(exchange.getResponse().isCommitted());
        StepVerifier.create(globalErrorHandler.handle(exchange, failure)).expectErrorMatches(error -> error == failure).verify();
    }

    @Test
    public void testDoesNotLogLocalPoolRejectionAgain() {
        LocalPoolRejectionException rejection = new LocalPoolRejectionException(new IllegalStateException("pool full"));
        assertPoolRejectionIsNotLogged(rejection, HttpStatus.SERVICE_UNAVAILABLE);
        assertPoolRejectionIsNotLogged(new ResponseStatusException(HttpStatus.SERVICE_UNAVAILABLE, "overloaded", rejection),
                HttpStatus.SERVICE_UNAVAILABLE);
    }

    @Test
    public void testLocalPoolRejectionReturns503WithStandardBody() {
        LocalPoolRejectionException rejection = new LocalPoolRejectionException(new IllegalStateException("pool full"));
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/"));
        globalErrorHandler.handle(exchange, rejection).block();
        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, exchange.getResponse().getStatusCode());
        String body = exchange.getResponse().getBodyAsString().block();
        assertNotNull(body);
        assertTrue(body.contains("\"code\":503"));
        assertTrue(body.contains("Service Unavailable"));
        assertTrue(!body.contains("pool full"));
    }

    @Test
    public void testWrappedLocalPoolRejectionReturns503() {
        LocalPoolRejectionException rejection = new LocalPoolRejectionException(new IllegalStateException("pool full"));
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/"));
        globalErrorHandler.handle(exchange, new IllegalStateException("gateway failure", rejection)).block();
        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, exchange.getResponse().getStatusCode());
        assertTrue(exchange.getResponse().getBodyAsString().block().contains("\"code\":503"));
    }

    @Test
    public void testExplicitStatusMappingBeatsLocalPoolRejection() {
        LocalPoolRejectionException rejection = new LocalPoolRejectionException(new IllegalStateException("pool full"));
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/"));
        globalErrorHandler.handle(exchange, new ResponseStatusException(HttpStatus.BAD_GATEWAY, "bad gateway", rejection)).block();
        assertEquals(HttpStatus.BAD_GATEWAY, exchange.getResponse().getStatusCode());
        assertTrue(exchange.getResponse().getBodyAsString().block().contains("bad gateway"));
    }

    @Test
    public void testUnrelatedFailureStillReturns500() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/"));
        globalErrorHandler.handle(exchange, new IllegalStateException("boom")).block();
        assertEquals(HttpStatus.INTERNAL_SERVER_ERROR, exchange.getResponse().getStatusCode());
        assertTrue(exchange.getResponse().getBodyAsString().block().contains("\"code\":500"));
    }

    @Test
    public void testCommittedLocalPoolRejectionPropagatesToTransport() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/"));
        exchange.getResponse().setStatusCode(HttpStatus.OK);
        exchange.getResponse().setComplete().block();
        LocalPoolRejectionException rejection = new LocalPoolRejectionException(new IllegalStateException("pool full"));
        StepVerifier.create(globalErrorHandler.handle(exchange, rejection)).expectErrorMatches(error -> error == rejection).verify();
        assertEquals(HttpStatus.OK, exchange.getResponse().getStatusCode());
    }

    private void assertPoolRejectionIsNotLogged(final Throwable error, final HttpStatus expectedStatus) {
        ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/"));
        clearInvocations(loggerSpy);
        globalErrorHandler.handle(exchange, error).block();
        assertEquals(expectedStatus, exchange.getResponse().getStatusCode());
        assertTrue(mockingDetails(loggerSpy).getInvocations().stream()
                .noneMatch(invocation -> "error".equals(invocation.getMethod().getName())));
    }

    @Test
    public void testCommittedGatewayDrainTimeoutPropagatesWithoutLogging() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/sse"));
        exchange.getResponse().setStatusCode(HttpStatus.OK);
        exchange.getResponse().setComplete().block();
        GatewayDrainTimeoutException failure = new GatewayDrainTimeoutException("Gateway drain deadline exceeded after 200 ms");
        clearInvocations(loggerSpy);
        StepVerifier.create(globalErrorHandler.handle(exchange, failure))
                .expectErrorMatches(error -> error == failure)
                .verify();
        assertEquals(HttpStatus.OK, exchange.getResponse().getStatusCode());
        assertTrue(mockingDetails(loggerSpy).getInvocations().stream()
                .noneMatch(invocation -> "error".equals(invocation.getMethod().getName())));
    }

    @Test
    public void testRuleBodyIdleTimeoutPreservesCommittedResponse() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/"));
        exchange.getResponse().setStatusCode(HttpStatus.OK);
        exchange.getResponse().setComplete().block();
        StreamIdleTimeoutException failure = new StreamIdleTimeoutException(100);
        StepVerifier.create(globalErrorHandler.handle(exchange, failure)).expectErrorMatches(error -> error == failure).verify();
        assertEquals(HttpStatus.OK, exchange.getResponse().getStatusCode());
    }

    @Test
    public void testUncommittedRuleBodyIdleTimeoutWrites504() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/"));
        exchange.getResponse().getHeaders().set("Content-Encoding", "gzip");
        StreamIdleTimeoutException failure = new StreamIdleTimeoutException(100);
        globalErrorHandler.handle(exchange, new ResponseStatusException(HttpStatus.GATEWAY_TIMEOUT, failure.getMessage(), failure)).block();
        assertEquals(HttpStatus.GATEWAY_TIMEOUT, exchange.getResponse().getStatusCode());
        assertTrue(exchange.getResponse().getHeaders().getOrEmpty("Content-Encoding").isEmpty());
        assertTrue(exchange.getResponse().getBodyAsString().block().contains("idle timeout"));
    }

    @Test
    public void getErrorAttributes() {
        doNothing().when(loggerSpy).error(anyString());
        ServerWebExchange webExchange = MockServerWebExchange.from(MockServerHttpRequest.get("http://localhost:8080/favicon.ico"));
        NullPointerException nullPointerException = new NullPointerException("nullPointerException");
        Mono<Void> response = globalErrorHandler.handle(webExchange, nullPointerException);
        assertNotNull(response);
        assertNotNull(globalErrorHandler.handle(webExchange, new ResponseStatusException(HttpStatus.BAD_REQUEST)));
    }

    @Test
    public void testHandleResponseStatusExceptionWithNonStandardStatusCode() {
        MockServerWebExchange webExchange = MockServerWebExchange.from(MockServerHttpRequest.get("http://localhost:8080/test"));
        ResponseStatusException exception = new ResponseStatusException(HttpStatusCode.valueOf(460), "Custom status");

        Mono<Void> response = assertDoesNotThrow(() -> globalErrorHandler.handle(webExchange, exception));
        response.block();

        assertNotNull(webExchange.getResponse().getStatusCode());
        assertEquals(460, webExchange.getResponse().getStatusCode().value());
        assertTrue(webExchange.getResponse().getBodyAsString().block().contains("Custom status"));
    }

    @Test
    public void testHandleResponseStatusExceptionWithNonStandardStatusCodeWithoutReason() {
        MockServerWebExchange webExchange = MockServerWebExchange.from(MockServerHttpRequest.get("http://localhost:8080/test"));
        ResponseStatusException exception = new ResponseStatusException(HttpStatusCode.valueOf(460), null);

        Mono<Void> response = assertDoesNotThrow(() -> globalErrorHandler.handle(webExchange, exception));
        response.block();

        assertNotNull(webExchange.getResponse().getStatusCode());
        assertEquals(460, webExchange.getResponse().getStatusCode().value());
        assertTrue(webExchange.getResponse().getBodyAsString().block().contains("460"));
    }
}
