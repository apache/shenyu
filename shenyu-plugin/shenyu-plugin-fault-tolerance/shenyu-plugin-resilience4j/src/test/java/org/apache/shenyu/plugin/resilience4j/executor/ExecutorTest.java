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

package org.apache.shenyu.plugin.resilience4j.executor;

import io.github.resilience4j.circuitbreaker.CallNotPermittedException;
import io.github.resilience4j.circuitbreaker.CircuitBreaker;
import io.github.resilience4j.ratelimiter.RateLimiter;
import io.github.resilience4j.ratelimiter.RequestNotPermitted;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.UriUtils;
import org.apache.shenyu.plugin.api.result.DefaultShenyuEntity;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResultEnum;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.resilience4j.Resilience4JPlugin;
import org.apache.shenyu.plugin.resilience4j.conf.Resilience4JConf;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationContext;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.http.HttpStatus;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.util.concurrent.TimeoutException;
import java.util.function.Function;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * The Test Case For {@link Executor}.
 */
public final class ExecutorTest {

    private Executor executor;

    private MockServerWebExchange exchange;

    private ApplicationContext previousApplicationContext;

    @BeforeEach
    public void setUp() {
        previousApplicationContext = SpringBeanUtils.getInstance().getApplicationContext();
        ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        when(context.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(context);
        executor = new Executor() {
            @Override
            public <T> Mono<T> run(final Mono<T> toRun, final Function<Throwable, Mono<T>> fallback, final Resilience4JConf conf) {
                return toRun;
            }
        };
        exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/resilience4j/test").build());
    }

    @AfterEach
    public void tearDown() {
        SpringBeanUtils.getInstance().setApplicationContext(previousApplicationContext);
    }

    @Test
    public void withoutFallbackTimeoutExceptionTest() {
        StepVerifier.create(executor.withoutFallback(exchange, new TimeoutException("timed out")))
                .verifyComplete();

        assertEquals(HttpStatus.GATEWAY_TIMEOUT, exchange.getResponse().getStatusCode());
        DefaultShenyuEntity entity = readBody();
        assertEquals(ShenyuResultEnum.SERVICE_TIMEOUT.getCode(), entity.getCode());
        assertEquals(ShenyuResultEnum.SERVICE_TIMEOUT.getMsg(), entity.getMessage());
    }

    @Test
    public void withoutFallbackCircuitBreakerStatusCodeExceptionTest() {
        Resilience4JPlugin.CircuitBreakerStatusCodeException exception =
                new Resilience4JPlugin.CircuitBreakerStatusCodeException(HttpStatus.BAD_GATEWAY);

        StepVerifier.create(executor.withoutFallback(exchange, exception))
                .expectErrorSatisfies(throwable -> assertSame(exception, throwable))
                .verify();

        assertNull(exchange.getResponse().getStatusCode());
    }

    @Test
    public void fallbackWithCircuitBreakerStatusCodeExceptionBypassesRedirectTest() {
        Resilience4JPlugin.CircuitBreakerStatusCodeException exception =
                new Resilience4JPlugin.CircuitBreakerStatusCodeException(HttpStatus.SERVICE_UNAVAILABLE);

        StepVerifier.create(executor.fallback(exchange, UriUtils.createUri("https://example.com/fallback"), exception))
                .expectErrorSatisfies(throwable -> assertSame(exception, throwable))
                .verify();

        assertNull(exchange.getResponse().getStatusCode());
        assertNull(exchange.getResponse().getHeaders().getLocation());
    }

    @Test
    public void withoutFallbackCallNotPermittedExceptionTest() {
        CallNotPermittedException exception =
                CallNotPermittedException.createCallNotPermittedException(CircuitBreaker.ofDefaults("executor-cb-test"));

        StepVerifier.create(executor.withoutFallback(exchange, exception))
                .verifyComplete();

        assertEquals(HttpStatus.INTERNAL_SERVER_ERROR, exchange.getResponse().getStatusCode());
        DefaultShenyuEntity entity = readBody();
        assertEquals(ShenyuResultEnum.SERVICE_RESULT_ERROR.getCode(), entity.getCode());
        assertEquals(ShenyuResultEnum.SERVICE_RESULT_ERROR.getMsg(), entity.getMessage());
    }

    @Test
    public void withoutFallbackRequestNotPermittedExceptionTest() {
        RequestNotPermitted exception =
                RequestNotPermitted.createRequestNotPermitted(RateLimiter.ofDefaults("executor-rl-test"));

        StepVerifier.create(executor.withoutFallback(exchange, exception))
                .verifyComplete();

        assertEquals(HttpStatus.TOO_MANY_REQUESTS, exchange.getResponse().getStatusCode());
        DefaultShenyuEntity entity = readBody();
        assertEquals(ShenyuResultEnum.TOO_MANY_REQUESTS.getCode(), entity.getCode());
        assertEquals(ShenyuResultEnum.TOO_MANY_REQUESTS.getMsg(), entity.getMessage());
    }

    @Test
    public void withoutFallbackGenericExceptionTest() {
        StepVerifier.create(executor.withoutFallback(exchange, new IllegalStateException("downstream failed")))
                .verifyComplete();

        assertEquals(HttpStatus.INTERNAL_SERVER_ERROR, exchange.getResponse().getStatusCode());
        DefaultShenyuEntity entity = readBody();
        assertEquals(ShenyuResultEnum.SERVICE_RESULT_ERROR.getCode(), entity.getCode());
        assertEquals(ShenyuResultEnum.SERVICE_RESULT_ERROR.getMsg(), entity.getMessage());
    }

    @Test
    public void errorDefaultResponseTest() {
        StepVerifier.create(executor.error(exchange))
                .verifyComplete();

        assertEquals(HttpStatus.INTERNAL_SERVER_ERROR, exchange.getResponse().getStatusCode());
        DefaultShenyuEntity entity = readBody();
        assertEquals(ShenyuResultEnum.SERVICE_RESULT_ERROR.getCode(), entity.getCode());
        assertEquals(ShenyuResultEnum.SERVICE_RESULT_ERROR.getMsg(), entity.getMessage());
    }

    private DefaultShenyuEntity readBody() {
        String body = exchange.getResponse().getBodyAsString().block();
        return GsonUtils.getInstance().fromJson(body, DefaultShenyuEntity.class);
    }
}
