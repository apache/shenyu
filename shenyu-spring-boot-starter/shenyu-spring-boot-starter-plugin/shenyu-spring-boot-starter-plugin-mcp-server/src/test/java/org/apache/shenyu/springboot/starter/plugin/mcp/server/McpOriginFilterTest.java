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

package org.apache.shenyu.springboot.starter.plugin.mcp.server;

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.plugin.mcp.server.manager.ShenyuMcpServerManager;
import org.apache.shenyu.web.filter.CrossFilter;
import org.junit.jupiter.api.Test;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.context.annotation.Bean;
import org.springframework.core.annotation.Order;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.codec.ServerCodecConfigurer;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.WebFilter;
import org.springframework.web.server.handler.DefaultWebFilterChain;
import reactor.core.publisher.Mono;

import java.time.Duration;
import java.util.List;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;

class McpOriginFilterTest {

    private static final String INSPECTOR = "http://localhost:6274";

    private static final String STREAM = "/mcp/streamablehttp";

    private final ShenyuConfig config = new ShenyuConfig();

    private final ApplicationContextRunner runner = new ApplicationContextRunner()
            .withUserConfiguration(McpServerPluginConfiguration.class, GlobalCors.class)
            .withBean(ShenyuConfig.class, () -> config)
            .withBean(ServerCodecConfigurer.class, ServerCodecConfigurer::create);

    @Test
    void validatesBeforePermissiveGlobalCorsCompletesPreflight() {
        config.getCross().setAllowedAnyOrigin(true);
        config.getCross().setAllowCredentials(true);
        config.getCross().getAllowedOrigin().setOrigins(Set.of(INSPECTOR, "*", "null", "localhost:6274", "https://example.org/",
                "https://name@example.org", "https://example.org:65536", "https://example.org?q"));
        runner.run(context -> {
            context.getBean(ShenyuMcpServerManager.class).getOrCreateStreamableHttpTransport(STREAM);
            DefaultWebFilterChain chain = new DefaultWebFilterChain(exchange -> Mono.error(new AssertionError("Unexpected dispatch")),
                    context.getBeanProvider(WebFilter.class).orderedStream().toList());
            for (String origin : List.of("null", "*", "", " ", "https://example.org/", "https://name@example.org",
                    "https://example.org:65536", "https://example.org?q", "localhost:6274", INSPECTOR + ", " + INSPECTOR,
                    "https://localhost:6274", "http://localhost:6275", "https://untrusted.example")) {
                MockServerWebExchange exchange = preflight(chain, STREAM, origin);
                assertEquals(HttpStatus.FORBIDDEN, exchange.getResponse().getStatusCode(), origin);
                assertNull(exchange.getResponse().getHeaders().getAccessControlAllowOrigin());
            }
            assertEquals(HttpStatus.FORBIDDEN, preflight(chain, STREAM, INSPECTOR, INSPECTOR).getResponse().getStatusCode());
            assertEquals(HttpStatus.OK, preflight(chain, STREAM, INSPECTOR).getResponse().getStatusCode());
            assertEquals(HttpStatus.OK, preflight(chain, "/ordinary", "https://untrusted.example").getResponse().getStatusCode());
        });
    }

    @Test
    void missingOriginContinuesWhileUnconfiguredBrowserOriginsAreForbidden() {
        runner.run(context -> {
            context.getBean(ShenyuMcpServerManager.class).getOrCreateMcpServerTransport("/mcp", "/rpc");
            DefaultWebFilterChain chain = new DefaultWebFilterChain(exchange -> {
                exchange.getResponse().setStatusCode(HttpStatus.NO_CONTENT);
                return exchange.getResponse().setComplete();
            }, context.getBeanProvider(WebFilter.class).orderedStream().toList());
            for (String path : List.of("/mcp", "/mcp/rpc", STREAM)) {
                MockServerWebExchange request = MockServerWebExchange.from(MockServerHttpRequest.post(path).build());
                chain.filter(request).block(Duration.ofSeconds(5));
                assertEquals(HttpStatus.NO_CONTENT, request.getResponse().getStatusCode());
                assertEquals(HttpStatus.FORBIDDEN, preflight(chain, path, INSPECTOR).getResponse().getStatusCode());
            }
        });
    }

    private MockServerWebExchange preflight(final DefaultWebFilterChain chain, final String path, final String... origins) {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.options("https://gateway.example" + path)
                .header(HttpHeaders.ORIGIN, origins).header(HttpHeaders.ACCESS_CONTROL_REQUEST_METHOD, "POST").build());
        chain.filter(exchange).block(Duration.ofSeconds(5));
        return exchange;
    }

    static class GlobalCors {

        @Bean
        @Order(-100)
        WebFilter crossFilter(final ShenyuConfig shenyuConfig) {
            return new CrossFilter(shenyuConfig.getCross());
        }
    }
}
