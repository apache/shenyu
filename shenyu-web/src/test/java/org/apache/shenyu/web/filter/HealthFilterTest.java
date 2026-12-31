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

package org.apache.shenyu.web.filter;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.reactive.DispatcherHandler;
import org.springframework.web.server.ServerWebExchange;
import org.springframework.web.server.WebFilterChain;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * test case for HealthFilter.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class HealthFilterTest {

    private HealthFilter healthFilter;

    private WebFilterChain webFilterChain;

    @BeforeEach
    public void setUp() {
        List<String> paths = new ArrayList<>();
        paths.add("/health_check");
        paths.add("/actuator");
        DispatcherHandler dispatcherHandler = mock(DispatcherHandler.class);
        when(dispatcherHandler.handle(any())).thenReturn(Mono.empty());
        healthFilter = new HealthFilter(dispatcherHandler, paths);
        webFilterChain = mock(WebFilterChain.class);
        when(webFilterChain.filter(any())).thenReturn(Mono.empty());
    }

    @Test
    public void testDoMatcher() {
        Mono<Boolean> health = healthFilter.doMatcher(MockServerWebExchange
                .from(MockServerHttpRequest.post("http://localhost:8080/actuator/health")), webFilterChain);
        StepVerifier.create(health).expectNext(Boolean.TRUE).verifyComplete();
    
        Mono<Boolean> healthCheck = healthFilter.doMatcher(MockServerWebExchange
                .from(MockServerHttpRequest.post("http://localhost:8080/health_check")), webFilterChain);
        StepVerifier.create(healthCheck).expectNext(Boolean.TRUE).verifyComplete();

        Mono<Boolean> exact = healthFilter.doMatcher(MockServerWebExchange
                .from(MockServerHttpRequest.post("http://localhost:8080/actuator")), webFilterChain);
        StepVerifier.create(exact).expectNext(Boolean.TRUE).verifyComplete();

        Mono<Boolean> trailingSlash = healthFilter.doMatcher(MockServerWebExchange
                .from(MockServerHttpRequest.post("http://localhost:8080/health_check/")), webFilterChain);
        StepVerifier.create(trailingSlash).expectNext(Boolean.TRUE).verifyComplete();
    
        Mono<Boolean> readiness = healthFilter.doMatcher(MockServerWebExchange
                .from(MockServerHttpRequest.post("http://localhost:8080/actuator/health/readiness")), webFilterChain);
        StepVerifier.create(readiness).expectNext(Boolean.TRUE).verifyComplete();
        
    }

    @Test
    public void testDoNotMatcher() {
        ServerWebExchange webExchange =
                MockServerWebExchange.from(MockServerHttpRequest
                        .post("http://localhost:8080/"));
        Mono<Boolean> filter = healthFilter.doMatcher(webExchange, webFilterChain);
        StepVerifier.create(filter).expectNext(Boolean.FALSE).verifyComplete();

        for (String path : List.of("/actuator-orders", "/health_check_details", "/actuator2", "/health_checkx",
                "/actuator;jsessionid=abc", "/health_check;v=1")) {
            Mono<Boolean> similar = healthFilter.doMatcher(MockServerWebExchange
                    .from(MockServerHttpRequest.post("http://localhost:8080" + path)), webFilterChain);
            StepVerifier.create(similar).expectNext(Boolean.FALSE).verifyComplete();
        }
    }

    @Test
    public void testTrailingSlashAndRootConfiguration() {
        DispatcherHandler dispatcherHandler = mock(DispatcherHandler.class);
        when(dispatcherHandler.handle(any())).thenReturn(Mono.empty());
        HealthFilter trailingSlashFilter = new HealthFilter(dispatcherHandler, List.of("/custom/"));
        StepVerifier.create(trailingSlashFilter.doMatcher(MockServerWebExchange
                .from(MockServerHttpRequest.post("http://localhost:8080/custom")), webFilterChain))
                .expectNext(Boolean.TRUE).verifyComplete();
        StepVerifier.create(trailingSlashFilter.doMatcher(MockServerWebExchange
                .from(MockServerHttpRequest.post("http://localhost:8080/custom/health")), webFilterChain))
                .expectNext(Boolean.TRUE).verifyComplete();
        StepVerifier.create(trailingSlashFilter.doMatcher(MockServerWebExchange
                .from(MockServerHttpRequest.post("http://localhost:8080/customized")), webFilterChain))
                .expectNext(Boolean.FALSE).verifyComplete();
        HealthFilter repeatedSlashFilter = new HealthFilter(dispatcherHandler, List.of("/custom//"));
        StepVerifier.create(repeatedSlashFilter.doMatcher(MockServerWebExchange
                .from(MockServerHttpRequest.post("http://localhost:8080/custom/")), webFilterChain))
                .expectNext(Boolean.TRUE).verifyComplete();
        StepVerifier.create(repeatedSlashFilter.doMatcher(MockServerWebExchange
                .from(MockServerHttpRequest.post("http://localhost:8080/custom")), webFilterChain))
                .expectNext(Boolean.TRUE).verifyComplete();
        HealthFilter rootFilter = new HealthFilter(dispatcherHandler, List.of("/"));
        StepVerifier.create(rootFilter.doMatcher(MockServerWebExchange
                .from(MockServerHttpRequest.post("http://localhost:8080/anything")), webFilterChain))
                .expectNext(Boolean.TRUE).verifyComplete();
    }

    @Test
    public void testBlankAndNullEntriesMatchNothing() {
        DispatcherHandler dispatcherHandler = mock(DispatcherHandler.class);
        when(dispatcherHandler.handle(any())).thenReturn(Mono.empty());
        HealthFilter blankFilter = new HealthFilter(dispatcherHandler, Arrays.asList("", "  ", null));
        StepVerifier.create(blankFilter.doMatcher(MockServerWebExchange
                .from(MockServerHttpRequest.post("http://localhost:8080/anything")), webFilterChain))
                .expectNext(Boolean.FALSE).verifyComplete();
    }

}
