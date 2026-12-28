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

package org.apache.shenyu.springboot.starter.agent.audit;

import org.apache.shenyu.common.audit.AgentInvocationAuditEvent;
import org.apache.shenyu.common.audit.AgentInvocationAuditObserver;
import org.apache.shenyu.common.metrics.LoggingQueueMetrics;
import org.junit.jupiter.api.Test;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.WebFilter;
import reactor.core.publisher.Mono;

import java.util.concurrent.BlockingQueue;
import java.util.concurrent.LinkedBlockingQueue;
import java.util.concurrent.TimeUnit;

import static org.assertj.core.api.Assertions.assertThat;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;

class AgentInvocationAuditConfigurationTest {

    private static final String ENABLED = "shenyu.plugins.agent.audit.enabled=true";

    private final ApplicationContextRunner runner = new ApplicationContextRunner()
            .withConfiguration(AutoConfigurations.of(AgentInvocationAuditConfiguration.class));

    @Test
    void requiresExplicitOptIn() {
        runner.run(context -> assertThat(context).doesNotHaveBean(AgentInvocationAuditObserver.class).doesNotHaveBean(WebFilter.class));
    }

    @Test
    void startsConfiguredCollectorAndUnregistersQueueOnClose() {
        BlockingQueue<AgentInvocationAuditEvent> delivered = new LinkedBlockingQueue<>();
        runner.withPropertyValues(ENABLED, "shenyu.plugins.agent.audit.queue-capacity=7")
                .withBean(AgentInvocationAuditConsumer.class, () -> delivered::addAll).run(context -> {
                    assertThat(context).hasSingleBean(AgentInvocationAuditObserver.class).hasSingleBean(WebFilter.class);
                    AgentInvocationAuditCollector collector = context.getBean(AgentInvocationAuditCollector.class);
                    AgentInvocationAuditEvent event = AgentInvocationAuditEvent.logical().requestId("request").outcome("SUCCESS").build();
                    collector.record(event);
                    assertSame(event, delivered.poll(5, TimeUnit.SECONDS));
                    assertThat(LoggingQueueMetrics.registered()).anyMatch(metric -> isAuditQueue(metric) && metric.getCapacity() == 7);
                });
        assertThat(LoggingQueueMetrics.registered()).noneMatch(this::isAuditQueue);
    }

    @Test
    void exposesApplicationObserverBeforeDelegatingAndPropagatesChainError() {
        AgentInvocationAuditObserver observer = event -> { };
        runner.withPropertyValues(ENABLED).withBean(AgentInvocationAuditObserver.class, () -> observer).run(context -> {
            assertThat(context).doesNotHaveBean(AgentInvocationAuditCollector.class);
            MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/"));
            IllegalStateException failure = new IllegalStateException("downstream");
            Mono<Void> result = context.getBean(WebFilter.class).filter(exchange, current -> {
                assertSame(exchange, current);
                assertSame(observer, current.getAttribute(AgentInvocationAuditObserver.EXCHANGE_ATTRIBUTE));
                return Mono.error(failure);
            });
            assertSame(failure, assertThrows(IllegalStateException.class, result::block));
        });
    }

    @Test
    void rejectsInvalidQueueCapacityAtStartup() {
        runner.withPropertyValues(ENABLED, "shenyu.plugins.agent.audit.queue-capacity=0").run(context ->
                assertThat(context.getStartupFailure()).hasRootCauseInstanceOf(IllegalArgumentException.class));
    }

    private boolean isAuditQueue(final LoggingQueueMetrics metric) {
        return metric.getCollector().equals(AgentInvocationAuditCollector.class.getName()) && metric.getMode() == LoggingQueueMetrics.Mode.SINGLE;
    }
}
