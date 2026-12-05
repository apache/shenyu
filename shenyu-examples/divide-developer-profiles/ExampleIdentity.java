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

package org.apache.shenyu.examples.divide;

import org.apache.shenyu.plugin.base.match.SelectorRuleMatchObservation.CacheResolution;
import org.apache.shenyu.plugin.base.match.SelectorRuleMatchObserverHolder;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.core.env.Environment;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.server.reactive.ServerHttpRequest;
import org.springframework.web.server.WebFilter;
import reactor.core.publisher.Mono;

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.util.List;

/** Loopback-only identity provider for the developer profile example. */
@Configuration(proxyBeanMethods = false)
public class ExampleIdentity {

    private static final Logger LOG = LoggerFactory.getLogger(ExampleIdentity.class);

    @Bean(destroyMethod = "close")
    AutoCloseable observeWarmMatches() {
        return SelectorRuleMatchObserverHolder.register(match -> {
            if ("divide".equals(match.getPluginName()) && match.getSelectorCache() == CacheResolution.POSITIVE_HIT
                    && match.getRuleCache() == CacheResolution.POSITIVE_HIT) {
                LOG.info("Example matched cached selector and rule for {}", match.getSelectorId());
            }
        });
    }

    @Bean
    WebFilter developerIdentity(final Environment environment) {
        if (!"127.0.0.1".equals(environment.getProperty("server.address"))) {
            throw new IllegalStateException("The example requires a loopback bind");
        }
        List<String> accounts = List.of("alice", "bob", "guest");
        var credentials = accounts.stream().map(account -> ("Bearer " + environment.getRequiredProperty(
                "example.token." + account)).getBytes(StandardCharsets.UTF_8)).toList();
        return (exchange, chain) -> {
            String supplied = exchange.getRequest().getHeaders().getFirst(HttpHeaders.AUTHORIZATION);
            if (supplied == null) {
                return chain.filter(exchange);
            }
            byte[] bytes = supplied.getBytes(StandardCharsets.UTF_8);
            for (int i = 0; i < accounts.size(); i++) {
                if (MessageDigest.isEqual(credentials.get(i), bytes)) {
                    String subject = accounts.get(i) + "@example.test";
                    ServerHttpRequest request = exchange.getRequest().mutate()
                            .headers(headers -> headers.remove(HttpHeaders.AUTHORIZATION)).build();
                    return chain.filter(exchange.mutate().request(request).principal(Mono.just(() -> subject)).build());
                }
            }
            exchange.getResponse().setStatusCode(HttpStatus.UNAUTHORIZED);
            return exchange.getResponse().setComplete();
        };
    }
}
