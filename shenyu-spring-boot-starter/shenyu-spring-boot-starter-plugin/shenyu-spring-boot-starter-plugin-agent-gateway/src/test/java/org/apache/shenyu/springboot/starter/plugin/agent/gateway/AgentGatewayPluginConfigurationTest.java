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

package org.apache.shenyu.springboot.starter.plugin.agent.gateway;

import org.apache.shenyu.plugin.agent.gateway.AgentGatewayPlugin;
import org.apache.shenyu.plugin.agent.gateway.prompt.AgentPromptDefinition;
import org.apache.shenyu.plugin.agent.gateway.prompt.AgentPromptProvider;
import org.apache.shenyu.plugin.agent.gateway.prompt.AgentPromptRegistry;
import org.apache.shenyu.plugin.agent.gateway.governance.AgentMcpQuotaConfig;
import org.apache.shenyu.plugin.agent.gateway.governance.AgentMcpQuotaGovernor;
import org.apache.shenyu.plugin.agent.gateway.AgentTrafficContext;
import org.apache.shenyu.plugin.agent.gateway.delegation.AgentHttpIdentityDelegator;
import org.apache.shenyu.plugin.agent.gateway.delegation.JwtHttpIdentityDelegator;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpHttpHandler;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpCallTracer;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpDispatcher;
import io.opentelemetry.api.OpenTelemetry;
import org.apache.shenyu.common.audit.AgentInvocationAuditEvent;
import org.apache.shenyu.common.audit.AgentInvocationAuditObserver;
import org.springframework.boot.test.context.FilteredClassLoader;
import org.springframework.beans.factory.config.BeanPostProcessor;
import org.apache.shenyu.plugin.agent.gateway.security.AgentMcpIdentity;
import org.apache.shenyu.plugin.agent.gateway.security.AgentMcpSecurityResolver;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentToolProvider;
import org.apache.shenyu.plugin.agent.gateway.resource.AgentResourceProvider;
import org.apache.shenyu.plugin.agent.gateway.resource.AgentResourceDefinition;
import org.apache.shenyu.plugin.agent.gateway.resource.AgentResourceInvocation;
import org.apache.shenyu.plugin.agent.gateway.resource.AgentResourceContent;
import org.apache.shenyu.common.dto.AgentGatewayMcpConfig;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpResourceAdmission;
import org.apache.shenyu.plugin.agent.gateway.remote.ManagedRemoteMcpCatalog;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.data.redis.core.ReactiveRedisTemplate;
import org.springframework.test.util.ReflectionTestUtils;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.test.StepVerifier;

import java.nio.file.Path;
import java.time.Duration;
import java.util.Set;
import java.util.List;
import java.util.ArrayList;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.ArgumentMatchers.any;

class AgentGatewayPluginConfigurationTest {

    private final ApplicationContextRunner contextRunner = new ApplicationContextRunner()
            .withUserConfiguration(AgentGatewayPluginConfiguration.class);

    @Test
    void promptPermissionsCoexistWithTheUnifiedAuditSink() {
        var mapper = new com.fasterxml.jackson.databind.ObjectMapper();
        AgentPromptProvider provider = mock(AgentPromptProvider.class);
        when(provider.definition()).thenReturn(new AgentPromptDefinition(mapper.createObjectNode().put("name", "summary")));
        var result = mapper.createObjectNode();
        result.putArray("messages").addObject().put("role", "user").putObject("content").put("type", "text").put("text", "fixture");
        when(provider.get(any())).thenReturn(Mono.just(result));
        List<AgentInvocationAuditEvent> events = new java.util.concurrent.CopyOnWriteArrayList<>();
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true")
                .withBean(AgentPromptProvider.class, () -> provider)
                .withBean(AgentInvocationAuditObserver.class, () -> events::add)
                .withBean(AgentMcpSecurityResolver.class, () -> ignored -> Mono.just(
                        new AgentMcpIdentity("tenant", "owner", Set.of(), Set.of()).withPromptPermissions(Set.of("summary"), Set.of())))
                .run(context -> {
                    assertNull(context.getStartupFailure());
                    AgentMcpHttpHandler handler = (AgentMcpHttpHandler) ReflectionTestUtils.getField(context.getBean(AgentGatewayPlugin.class), "mcpHandler");
                    String body = "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"prompts/get\",\"params\":{\"name\":\"summary\",\"_meta\":{"
                            + "\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\",\"io.modelcontextprotocol/clientCapabilities\":{}}}}";
                    MockServerWebExchange request = MockServerWebExchange.from(MockServerHttpRequest.post("/agent")
                            .header("Content-Type", "application/json").header("Accept", "application/json, text/event-stream")
                            .header("MCP-Protocol-Version", "2026-07-28").header("Mcp-Method", "prompts/get").header("Mcp-Name", "summary").body(body));
                    AgentGatewayMcpConfig config = AgentGatewayMcpConfig.parse(JsonParser.parseString("{\"allowedPrompts\":[\"summary\"]}"), true);
                    StepVerifier.create(handler.handle(request, config, new AgentTrafficContext("prompt-audit", "mcp", "selector", "rule"), 1)).verifyComplete();
                    assertEquals(200, request.getResponse().getStatusCode().value());
                    assertEquals(1, events.size());
                    assertEquals(AgentInvocationAuditEvent.RecordType.LOGICAL, events.get(0).getRecordType());
                    assertEquals("owner", events.get(0).getSubject().orElseThrow());
                    assertEquals("SUCCESS", events.get(0).getOutcome());
                });
    }

    @Test
    void shouldAssembleExplicitPromptsWithoutInferringToolPermission() {
        AgentPromptProvider provider = mock(AgentPromptProvider.class);
        when(provider.definition()).thenReturn(new AgentPromptDefinition(new com.fasterxml.jackson.databind.ObjectMapper().createObjectNode().put("name", "summary")));
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true").withBean(AgentPromptProvider.class, () -> provider)
                .run(context -> {
                    assertNull(context.getStartupFailure());
                    AgentMcpHttpHandler handler = (AgentMcpHttpHandler) ReflectionTestUtils.getField(context.getBean(AgentGatewayPlugin.class), "mcpHandler");
                    AgentMcpDispatcher dispatcher = (AgentMcpDispatcher) ReflectionTestUtils.getField(handler, "dispatcher");
                    AgentPromptRegistry prompts = (AgentPromptRegistry) ReflectionTestUtils.getField(dispatcher, "promptRegistry");
                    assertEquals(Set.of("summary"), prompts.definitions().keySet());
                });
    }

    @Test
    void llmIdentityIsOptInAndRequiresOneAuthority() {
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true", "shenyu.plugins.agent.gateway.security.llm.enabled=true")
                .run(context -> assertNotNull(context.getStartupFailure()));
        AgentMcpSecurityResolver resolver = ignored -> Mono.empty();
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true", "shenyu.plugins.agent.gateway.security.llm.enabled=true")
                .withBean(AgentMcpSecurityResolver.class, () -> resolver)
                .run(context -> assertEquals(resolver, ReflectionTestUtils.getField(context.getBean(AgentGatewayPlugin.class), "llmSecurityResolver")));
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true")
                .withBean(AgentMcpSecurityResolver.class, () -> resolver)
                .run(context -> assertTrue(java.util.Objects.isNull(ReflectionTestUtils.getField(context.getBean(AgentGatewayPlugin.class), "llmSecurityResolver"))));
    }

    @Test
    void httpDelegationDefaultsToDisabled() {
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true").run(context -> {
            assertTrue(context.getBeansOfType(AgentHttpIdentityDelegator.class).isEmpty());
            assertNull(ReflectionTestUtils.getField(context.getBean(AgentGatewayPlugin.class), "identityDelegator"));
        });
    }

    @Test
    void httpDelegationWiresTheEnabledFileSigner(@TempDir final Path directory) {
        httpDelegationContext().withPropertyValues("shenyu.plugins.agent.gateway.delegation.http.credentials-directory=" + directory)
                .run(context -> {
                    var signer = context.getBean(AgentHttpIdentityDelegator.class);
                    assertTrue(signer instanceof JwtHttpIdentityDelegator);
                    assertSame(signer, ReflectionTestUtils.getField(context.getBean(AgentGatewayPlugin.class), "identityDelegator"));
                });
    }

    @Test
    void builtInHttpDelegationRequiresAnExistingKeyDirectory(@TempDir final Path directory) {
        httpDelegationContext().run(context -> assertNotNull(context.getStartupFailure()));
        httpDelegationContext().withPropertyValues("shenyu.plugins.agent.gateway.delegation.http.credentials-directory=")
                .run(context -> assertNotNull(context.getStartupFailure()));
        httpDelegationContext().withPropertyValues("shenyu.plugins.agent.gateway.delegation.http.credentials-directory=" + directory.resolve("missing"))
                .run(context -> assertNotNull(context.getStartupFailure()));
    }

    @Test
    void customHttpDelegatorReplacesTheFileSignerWithoutAKeyDirectory() {
        AgentHttpIdentityDelegator custom = mock(AgentHttpIdentityDelegator.class);
        httpDelegationContext().withBean(AgentHttpIdentityDelegator.class, () -> custom).run(context -> {
            assertEquals(1, context.getBeansOfType(AgentHttpIdentityDelegator.class).size());
            assertSame(custom, context.getBean(AgentHttpIdentityDelegator.class));
            assertSame(custom, ReflectionTestUtils.getField(context.getBean(AgentGatewayPlugin.class), "identityDelegator"));
        });
    }

    private ApplicationContextRunner httpDelegationContext() {
        return contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true", "shenyu.plugins.agent.gateway.delegation.http.enabled=true");
    }

    @Test
    void shouldKeepPluginUnassembledByDefault() {
        contextRunner.run(context -> {
            assertFalse(context.containsBean("agentGatewayPlugin"));
            assertFalse(context.containsBean("agentGatewayPluginDataHandler"));
        });
    }

    @Test
    void preservesPrimaryApplicationObserverWithoutLedger() {
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true")
                .withBean("primarySink", org.apache.shenyu.common.metrics.AiCallObserver.class, () -> event -> { }, bean -> bean.setPrimary(true))
                .withBean("otherSink", org.apache.shenyu.common.metrics.AiCallObserver.class, () -> event -> { })
                .run(context -> {
                    assertNull(context.getStartupFailure());
                    assertTrue(context.containsBean("agentGatewayPlugin"));
                });
    }

    @Test
    void managedAuditPreservesExistingTerminalObservers() {
        contextRunner.withUserConfiguration(org.apache.shenyu.springboot.starter.agent.audit.AgentInvocationAuditConfiguration.class)
                .withPropertyValues("shenyu.plugins.agent.gateway.enabled=true", "shenyu.plugins.agent.audit.enabled=true")
                .withBean(org.apache.shenyu.common.metrics.AiCallObserver.class, () -> event -> { })
                .withBean(org.apache.shenyu.common.metrics.AgentMcpTerminalObserver.class, () -> event -> { })
                .run(context -> {
                    assertNull(context.getStartupFailure());
                    assertEquals(1, context.getBeansOfType(org.apache.shenyu.common.audit.AgentInvocationAuditObserver.class).size());
                    assertTrue(context.containsBean("agentGatewayPlugin"));
                });
    }

    @Test
    void tracingIsOffByDefaultEvenWithApplicationTelemetry() {
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true")
                .withBean(OpenTelemetry.class, OpenTelemetry::noop)
                .run(context -> assertFalse(context.containsBean("agentGatewayCallTracer")));
    }

    @Test
    void enabledTracingUsesApplicationTelemetry() {
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true", "shenyu.plugins.agent.gateway.tracing.enabled=true")
                .withBean(OpenTelemetry.class, OpenTelemetry::noop)
                .run(context -> {
                    assertTrue(context.getBean(AgentMcpCallTracer.class) instanceof OpenTelemetryAgentMcpCallTracer);
                    AgentMcpHttpHandler handler = (AgentMcpHttpHandler) ReflectionTestUtils.getField(context.getBean(AgentGatewayPlugin.class), "mcpHandler");
                    assertEquals(context.getBean(AgentMcpCallTracer.class), ReflectionTestUtils.getField(handler, "tracer"));
                });
    }

    @Test
    void enabledTracingRequiresApplicationTelemetry() {
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true", "shenyu.plugins.agent.gateway.tracing.enabled=true")
                .run(context -> assertNotNull(context.getStartupFailure()));
    }

    @Test
    void tracingReusesOnlyTheExplicitlyNamedGatewayTracer() {
        io.opentelemetry.api.trace.Tracer shared = OpenTelemetry.noop().getTracer("gateway");
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true", "shenyu.plugins.agent.gateway.tracing.enabled=true")
                .withBean("tracingTracer", io.opentelemetry.api.trace.Tracer.class, () -> shared)
                .run(context -> {
                    assertEquals(shared, ReflectionTestUtils.getField(context.getBean(AgentMcpCallTracer.class), "tracer"));
                    assertTrue(context.getBeansOfType(OpenTelemetry.class).isEmpty());
                });
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true", "shenyu.plugins.agent.gateway.tracing.enabled=true")
                .withBean("unrelatedTracer", io.opentelemetry.api.trace.Tracer.class, () -> shared)
                .run(context -> assertNotNull(context.getStartupFailure()));
    }

    @Test
    void explicitApplicationTelemetryWinsOverGatewayTracer() {
        OpenTelemetry telemetry = mock(OpenTelemetry.class);
        io.opentelemetry.api.trace.Tracer application = mock(io.opentelemetry.api.trace.Tracer.class);
        when(telemetry.getTracer("org.apache.shenyu.agent.gateway")).thenReturn(application);
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true", "shenyu.plugins.agent.gateway.tracing.enabled=true")
                .withBean(OpenTelemetry.class, () -> telemetry)
                .withBean("tracingTracer", io.opentelemetry.api.trace.Tracer.class, () -> OpenTelemetry.noop().getTracer("gateway"))
                .run(context -> assertEquals(application, ReflectionTestUtils.getField(context.getBean(AgentMcpCallTracer.class), "tracer")));
    }

    @Test
    void optionalTelemetryApiIsNotRequiredWhenDisabled() {
        contextRunner.withClassLoader(new FilteredClassLoader("io.opentelemetry"))
                .withPropertyValues("shenyu.plugins.agent.gateway.enabled=true")
                .run(context -> {
                    assertNotNull(context.getBean(AgentGatewayPlugin.class));
                    assertFalse(context.containsBean("agentGatewayCallTracer"));
                });
    }

    @Test
    void explicitlyEnabledTracingCannotSilentlyDisappearWithoutApi() {
        contextRunner.withClassLoader(new FilteredClassLoader("io.opentelemetry"))
                .withPropertyValues("shenyu.plugins.agent.gateway.enabled=true", "shenyu.plugins.agent.gateway.tracing.enabled=true")
                .run(context -> assertNotNull(context.getStartupFailure()));
    }

    @Test
    void customTracingBridgeDoesNotRequireAnotherSdk() {
        AgentMcpCallTracer tracer = ignored -> mock(AgentMcpCallTracer.Trace.class);
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true", "shenyu.plugins.agent.gateway.tracing.enabled=true")
                .withBean(AgentMcpCallTracer.class, () -> tracer)
                .run(context -> assertEquals(tracer, context.getBean(AgentMcpCallTracer.class)));
    }

    @Test
    void shouldAssemblePluginWhenEnabled() {
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true")
                .run(context -> {
                    assertTrue(context.getBean("agentGatewayPlugin") instanceof AgentGatewayPlugin);
                    assertTrue(context.getBean(ShenyuPlugin.class) instanceof AgentGatewayPlugin);
                    assertTrue(context.getBean("agentGatewayPluginDataHandler") instanceof PluginDataHandler);
                });
    }

    @Test
    void mcpQuotaIsOptInAndRequiresApplicationRedis() {
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true")
                .run(context -> assertFalse(context.containsBean("agentMcpQuotaGovernor")));
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true",
                        "shenyu.plugins.agent.gateway.mcp-quota.enabled=true")
                .run(context -> assertNotNull(context.getStartupFailure()));
    }

    @Test
    void validMcpQuotaPolicyWiresGovernorIntoPlugin() {
        ReactiveRedisTemplate<String, String> redis = mock(ReactiveRedisTemplate.class);
        contextRunner.withPropertyValues(
                        "shenyu.plugins.agent.gateway.enabled=true",
                        "shenyu.plugins.agent.gateway.mcp-quota.enabled=true",
                        "shenyu.plugins.agent.gateway.mcp-quota.mode=enforce",
                        "shenyu.plugins.agent.gateway.mcp-quota.invocation-limit=10",
                        "shenyu.plugins.agent.gateway.mcp-quota.invocation-window=30s",
                        "shenyu.plugins.agent.gateway.mcp-quota.concurrency-limit=3",
                        "shenyu.plugins.agent.gateway.mcp-quota.lease-ttl=45s",
                        "shenyu.plugins.agent.gateway.mcp-quota.fail-open=true",
                        "shenyu.plugins.agent.gateway.mcp-quota.policy-version=v1")
                .withBean(ReactiveRedisTemplate.class, () -> redis)
                .run(context -> {
                    AgentMcpQuotaGovernor governor = context.getBean(AgentMcpQuotaGovernor.class);
                    AgentMcpHttpHandler handler = (AgentMcpHttpHandler) ReflectionTestUtils.getField(
                            context.getBean(AgentGatewayPlugin.class), "mcpHandler");
                    AgentMcpDispatcher dispatcher = (AgentMcpDispatcher) ReflectionTestUtils.getField(handler, "dispatcher");
                    assertEquals(governor, ReflectionTestUtils.getField(dispatcher, "quotaGovernor"));
                });
    }

    @Test
    void invalidMcpQuotaBoundsFailStartup() {
        ReactiveRedisTemplate<String, String> redis = mock(ReactiveRedisTemplate.class);
        contextRunner.withBean(ReactiveRedisTemplate.class, () -> redis)
                .withPropertyValues("shenyu.plugins.agent.gateway.enabled=true",
                        "shenyu.plugins.agent.gateway.mcp-quota.enabled=true",
                        "shenyu.plugins.agent.gateway.mcp-quota.invocation-limit=0")
                .run(context -> assertNotNull(context.getStartupFailure()));
        contextRunner.withBean(ReactiveRedisTemplate.class, () -> redis)
                .withPropertyValues("shenyu.plugins.agent.gateway.enabled=true",
                        "shenyu.plugins.agent.gateway.mcp-quota.enabled=true",
                        "shenyu.plugins.agent.gateway.mcp-quota.concurrency-limit=0")
                .run(context -> assertNotNull(context.getStartupFailure()));
        contextRunner.withBean(ReactiveRedisTemplate.class, () -> redis)
                .withPropertyValues("shenyu.plugins.agent.gateway.enabled=true",
                        "shenyu.plugins.agent.gateway.mcp-quota.enabled=true",
                        "shenyu.plugins.agent.gateway.mcp-quota.policy-version=" + "a".repeat(129))
                .run(context -> assertNotNull(context.getStartupFailure()));
    }

    @Test
    void mcpQuotaPropertiesValidateDefaultsAndModeBinding() {
        AgentMcpQuotaProperties properties = new AgentMcpQuotaProperties();
        AgentMcpQuotaConfig config = properties.toConfig();
        assertEquals(AgentMcpQuotaConfig.Mode.SHADOW, config.getMode());
        assertEquals(1000, config.getInvocationLimit());
        assertEquals(Duration.ofMinutes(1), config.getInvocationWindow());
        assertEquals(100, config.getConcurrencyLimit());
        assertEquals(Duration.ofMinutes(1), config.getLeaseTtl());
        assertFalse(config.isFailOpen());
        properties.setMode(AgentMcpQuotaConfig.Mode.ENFORCE);
        assertEquals(AgentMcpQuotaConfig.Mode.ENFORCE, properties.toConfig().getMode());
    }

    @Test
    void shouldAssembleExplicitResourcesWithSeparatePermissions() {
        AgentResourceProvider provider = new AgentResourceProvider() {
            @Override
            public AgentResourceDefinition getDefinition() {
                return new AgentResourceDefinition("status", "test://status", "Status", null, false);
            }

            @Override
            public Mono<List<AgentResourceContent>> read(final AgentResourceInvocation invocation) {
                return Mono.just(List.of(AgentResourceContent.text(invocation.getUri(), null, invocation.getContext().getSubject())));
            }
        };
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true").withBean(AgentResourceProvider.class, () -> provider)
                .withBean(AgentMcpSecurityResolver.class, () -> exchange -> Mono.just(new AgentMcpIdentity("owner", Set.of(), Set.of("status"))))
                .run(context -> {
                    AgentMcpHttpHandler handler = (AgentMcpHttpHandler) ReflectionTestUtils.getField(context.getBean(AgentGatewayPlugin.class), "mcpHandler");
                    String body = "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"resources/read\",\"params\":{\"uri\":\"test://status\",\"_meta\":{"
                            + "\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\",\"io.modelcontextprotocol/clientCapabilities\":{}}}}";
                    MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/agent")
                            .header("Content-Type", "application/json").header("Accept", "application/json, text/event-stream")
                            .header("MCP-Protocol-Version", "2026-07-28").header("Mcp-Method", "resources/read").header("Mcp-Name", "test://status").body(body));
                    AgentGatewayMcpConfig config = AgentGatewayMcpConfig.parse(JsonParser.parseString("{\"allowedResources\":[\"status\"]}"), true);
                    StepVerifier.create(handler.handle(exchange, config, new AgentTrafficContext("request", "mcp", "selector", "rule"), 1)).verifyComplete();
                    assertEquals(200, exchange.getResponse().getStatusCode().value());
                    assertTrue(exchange.getResponse().getBodyAsString().block().contains("\"text\":\"owner\""));
                    assertTrue(config.getAllowedTools().isEmpty());
                });
    }

    @Test
    void shouldDenyMcpWhenNoSecurityAdapterIsRegistered() {
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true").run(context -> {
            AgentMcpHttpHandler handler = (AgentMcpHttpHandler) ReflectionTestUtils.getField(context.getBean(AgentGatewayPlugin.class), "mcpHandler");
            MockServerWebExchange exchange = exchange();
            StepVerifier.withVirtualTime(() -> handler.handle(exchange, AgentGatewayMcpConfig.parse(new JsonObject(), true),
                    new AgentTrafficContext("server-id", "mcp", "selector", "rule"), 1)).verifyComplete();
            assertEquals(401, exchange.getResponse().getStatusCode().value());
        });
    }

    @Test
    void shouldWireExplicitToolAndTrustedSecurityAdapter() {
        AgentToolProvider tool = mock(AgentToolProvider.class);
        when(tool.getName()).thenReturn("read");
        when(tool.getDescription()).thenReturn("Read a resource");
        when(tool.getInputSchema()).thenReturn(JsonParser.parseString("{\"type\":\"object\"}").getAsJsonObject());
        when(tool.getRequiredClientCapabilities()).thenReturn(JsonParser.parseString("{}").getAsJsonObject());
        when(tool.invoke(any())).thenReturn(Mono.just(new JsonObject()));
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true")
                .withBean(AgentToolProvider.class, () -> tool)
                .withBean(AgentMcpSecurityResolver.class, () -> next -> Mono.just(new AgentMcpIdentity("verified", Set.of("read"))))
                .run(context -> {
                    AgentMcpHttpHandler handler = (AgentMcpHttpHandler) ReflectionTestUtils.getField(context.getBean(AgentGatewayPlugin.class), "mcpHandler");
                    MockServerWebExchange exchange = exchange();
                    AgentGatewayMcpConfig config = AgentGatewayMcpConfig.parse(JsonParser.parseString("{\"allowedTools\":[\"read\"]}"), true);
                    StepVerifier.withVirtualTime(() -> handler.handle(exchange, config,
                            new AgentTrafficContext("server-id", "mcp", "selector", "rule"), 1)).verifyComplete();
                    assertEquals(200, exchange.getResponse().getStatusCode().value());
                    assertTrue(exchange.getResponse().getBodyAsString().block().contains("\"isError\":false"));
                });
    }

    @Test
    void localOnlyGatewayUsesAndReloadsIndependentAdmission() throws Exception {
        Sinks.Empty<Void> activeTool = Sinks.empty();
        AtomicInteger calls = new AtomicInteger();
        final AgentToolProvider tool = new AgentToolProvider() {
            @Override
            public String getName() {
                return "read";
            }

            @Override
            public String getDescription() {
                return "Read a resource";
            }

            @Override
            public JsonObject getInputSchema() {
                return JsonParser.parseString("{\"type\":\"object\"}").getAsJsonObject();
            }

            @Override
            public void validate(final JsonObject arguments) {
            }

            @Override
            public Mono<JsonObject> invoke(final org.apache.shenyu.plugin.agent.gateway.tool.AgentToolInvocation invocation) {
                return Mono.defer(() -> {
                    calls.incrementAndGet();
                    return activeTool.asMono().map(ignored -> new JsonObject());
                });
            }
        };
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true")
                .withBean(AgentToolProvider.class, () -> tool)
                .withBean(AgentMcpSecurityResolver.class, () -> exchange -> Mono.just(new AgentMcpIdentity("tenant", Set.of("read"))))
                .run(context -> {
                    final AgentMcpResourceAdmission.ResourceAdmissionController admission =
                            context.getBean(AgentMcpResourceAdmission.ResourceAdmissionController.class);
                    assertEquals(32, admission.snapshot().stream()
                            .filter(snapshot -> snapshot.scope() == org.apache.shenyu.common.metrics.AgentAdmissionMetrics.Scope.LOCAL)
                            .findFirst().orElseThrow().inFlightLimit());
                    context.getBean(PluginDataHandler.class).handlerPlugin(pluginData("{\"admission\":{"
                            + "\"globalInFlight\":8,\"globalQueued\":4,\"localInFlight\":1,\"localQueued\":0,"
                            + "\"remoteInFlight\":2,\"remoteQueued\":2}}"));
                    assertEquals(1, admission.snapshot().stream()
                            .filter(snapshot -> snapshot.scope() == org.apache.shenyu.common.metrics.AgentAdmissionMetrics.Scope.LOCAL)
                            .findFirst().orElseThrow().inFlightLimit());
                    AgentMcpHttpHandler handler = (AgentMcpHttpHandler) ReflectionTestUtils.getField(context.getBean(AgentGatewayPlugin.class), "mcpHandler");
                    AgentMcpDispatcher dispatcher = (AgentMcpDispatcher) ReflectionTestUtils.getField(handler, "dispatcher");
                    assertEquals(admission, ReflectionTestUtils.getField(dispatcher, "admission"));
                    AgentGatewayMcpConfig config = AgentGatewayMcpConfig.parse(JsonParser.parseString("{\"allowedTools\":[\"read\"]}"), true);
                    ExecutorService executor = Executors.newFixedThreadPool(2);
                    try {
                        MockServerWebExchange firstExchange = exchange();
                        final Future<?> first = executor.submit(() -> StepVerifier.create(handler.handle(firstExchange, config,
                                new AgentTrafficContext("first", "mcp", "selector", "rule"), 1)).verifyComplete());
                        awaitLocalInFlight(admission, 1);
                        context.getBean(PluginDataHandler.class).handlerPlugin(pluginData("{\"admission\":{"
                                + "\"globalInFlight\":8,\"globalQueued\":4,\"localInFlight\":1,\"localQueued\":0,"
                                + "\"remoteInFlight\":2,\"remoteQueued\":2}}"));
                        MockServerWebExchange rejectedExchange = exchange();
                        StepVerifier.create(handler.handle(rejectedExchange, config,
                                        new AgentTrafficContext("second", "mcp", "selector", "rule"), 1))
                                .verifyComplete();
                        assertEquals(429, rejectedExchange.getResponse().getStatusCode().value());
                        assertTrue(rejectedExchange.getResponse().getBodyAsString().block().contains("-32026"));
                        assertEquals(1, calls.get());
                        activeTool.tryEmitEmpty();
                        first.get(5, TimeUnit.SECONDS);
                    } finally {
                        executor.shutdownNow();
                    }
                });
    }

    private static void awaitLocalInFlight(final AgentMcpResourceAdmission.ResourceAdmissionController admission, final int expected)
            throws InterruptedException {
        for (int i = 0; i < 200; i++) {
            if (admission.snapshot().stream()
                    .anyMatch(snapshot -> snapshot.scope() == org.apache.shenyu.common.metrics.AgentAdmissionMetrics.Scope.LOCAL
                            && snapshot.inFlight() == expected)) {
                return;
            }
            TimeUnit.MILLISECONDS.sleep(10);
        }
        throw new AssertionError("local admission execution was not acquired");
    }

    private PluginData pluginData(final String config) {
        PluginData plugin = new PluginData();
        plugin.setEnabled(true);
        plugin.setConfig(config);
        return plugin;
    }

    @Test
    void pluginRemovalAndBlankConfigStillReachCatalogAndAdmission() {
        ManagedRemoteMcpCatalog catalog = mock(ManagedRemoteMcpCatalog.class);
        List<PluginData> events = new ArrayList<>();
        doAnswer(invocation -> events.add(invocation.getArgument(0, PluginData.class)))
                .when(catalog).accept(any(PluginData.class));
        try (AgentMcpResourceAdmission.ResourceAdmissionController controller =
                     AgentMcpResourceAdmission.create(new org.apache.shenyu.common.dto.AgentGatewayAdmissionConfig(
                             8, 4, 4, 2, 2, 2))) {
            AgentGatewayAdmissionControllerService admission = new AgentGatewayAdmissionControllerService(controller);
            PluginDataHandler handler = new AgentGatewayPluginConfiguration()
                    .agentGatewayPluginDataHandler(provider(catalog), provider(admission));

            handler.removePlugin(new PluginData());
            handler.handlerPlugin(pluginData(" "));

            assertEquals(2, events.size());
            assertEquals(Boolean.FALSE, events.get(0).getEnabled());
            assertNull(events.get(0).getConfig());
            assertEquals(128, controller.config().globalInFlight());
            assertEquals(32, controller.config().localInFlight());

            PluginData invalid = pluginData("{\"admission\":{\"globalInFlight\":999,\"globalQueued\":4,"
                    + "\"localInFlight\":4,\"localQueued\":2,\"remoteInFlight\":2,\"remoteQueued\":2}}");
            assertThrows(IllegalArgumentException.class, () -> handler.handlerPlugin(invalid));
            assertEquals(3, events.size());
            assertSame(invalid, events.get(2));
        }
    }

    @SuppressWarnings("unchecked")
    private <T> ObjectProvider<T> provider(final T value) {
        ObjectProvider<T> provider = mock(ObjectProvider.class);
        when(provider.getIfAvailable()).thenReturn(value);
        return provider;
    }

    @Test
    void shouldFailAssemblyForAmbiguousSecurityAdapters() {
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true")
                .withBean("firstSecurity", AgentMcpSecurityResolver.class, () -> next -> Mono.empty())
                .withBean("secondSecurity", AgentMcpSecurityResolver.class, () -> next -> Mono.empty())
                .run(context -> assertNotNull(context.getStartupFailure()));
    }

    @Test
    void shouldRequireDeploymentAllowlistForAggregation() {
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true", "shenyu.plugins.agent.gateway.aggregation.enabled=true")
                .run(context -> assertNotNull(context.getStartupFailure()));
    }

    @Test
    void primaryMustNotHideConflictingIdentityAuthorities() {
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true")
                .withBean("firstSecurity", AgentMcpSecurityResolver.class, () -> next -> Mono.empty(), definition -> definition.setPrimary(true))
                .withBean("secondSecurity", AgentMcpSecurityResolver.class, () -> next -> Mono.empty())
                .run(context -> assertNotNull(context.getStartupFailure()));
    }

    @Test
    void shouldAssembleOptInCatalogAndWireTrustedPluginSync() {
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true", "shenyu.plugins.agent.gateway.aggregation.enabled=true",
                        "shenyu.plugins.agent.gateway.aggregation.allowed-routes=https://192.0.2.10:443/mcp=")
                .withBean(org.apache.shenyu.plugin.agent.gateway.remote.RemoteServiceCredentialResolver.class, () -> reference -> {
                    throw new SecurityException("Missing fixture credentials");
                }).run(context -> {
                    final var catalog = context.getBean(org.apache.shenyu.plugin.agent.gateway.remote.ManagedRemoteMcpCatalog.class);
                    var event = new org.apache.shenyu.common.dto.PluginData();
                    event.setEnabled(true);
                    event.setConfig("{}");
                    context.getBean(PluginDataHandler.class).handlerPlugin(event);
                    assertNotNull(catalog);
                    assertEquals(0, catalog.diagnostics().get("clients"));
                });
    }

    @Test
    void fixedEndpointPropertyRemainsCompatible() {
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true", "shenyu.plugins.agent.gateway.aggregation.enabled=true",
                        "shenyu.plugins.agent.gateway.aggregation.allowed-endpoints=https://192.0.2.10:443/mcp")
                .withBean(org.apache.shenyu.plugin.agent.gateway.remote.RemoteServiceCredentialResolver.class, () -> reference -> {
                    throw new SecurityException("Missing fixture credentials");
                }).run(context -> {
                    assertTrue(context.containsBean("agentGatewayRemoteCatalog"));
                    context.getBean(org.apache.shenyu.plugin.agent.gateway.remote.ManagedRemoteMcpCatalog.class).close();
                });
    }

    @Test
    void shouldRejectDomainAllowlistWithoutRelaxingTlsPolicy() {
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true", "shenyu.plugins.agent.gateway.aggregation.enabled=true",
                        "shenyu.plugins.agent.gateway.aggregation.allowed-routes=https://example.com:443/mcp")
                .withBean(org.apache.shenyu.plugin.agent.gateway.remote.RemoteServiceCredentialResolver.class, () -> reference -> {
                    throw new SecurityException("unused");
                }).run(context -> assertNotNull(context.getStartupFailure()));
    }

    @Test
    void jwtBridgeIsOptInAndRequiresItsExactAuthorityPolicy() {
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true").run(context ->
                assertFalse(context.containsBean("agentGatewayJwtSecurityResolver")));
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true", "shenyu.plugins.agent.gateway.security.jwt.enabled=true")
                .run(context -> assertNotNull(context.getStartupFailure()));
        jwtContext().run(context -> {
            assertTrue(context.getBean(AgentMcpSecurityResolver.class) instanceof JwtAgentMcpSecurityResolver);
            assertTrue(context.containsBean("agentGatewayJwtSecurityResolver"));
        });
    }

    @Test
    void jwtBridgeCannotCompeteWithACustomPrimaryAuthority() {
        jwtContext().withBean("custom", AgentMcpSecurityResolver.class, () -> next -> Mono.empty(), definition -> definition.setPrimary(true))
                .run(context -> assertNotNull(context.getStartupFailure()));
    }

    @Test
    void jwtBridgeRecognizesItsResolverWhenWrappedInJdkProxy() {
        jwtContext().withBean("jwtResolverProxy", BeanPostProcessor.class, () -> new BeanPostProcessor() {
            @Override
            public Object postProcessAfterInitialization(final Object bean, final String beanName) {
                if (!"agentGatewayJwtSecurityResolver".equals(beanName)) {
                    return bean;
                }
                return java.lang.reflect.Proxy.newProxyInstance(bean.getClass().getClassLoader(),
                        new Class<?>[] {AgentMcpSecurityResolver.class}, (proxy, method, arguments) -> method.invoke(bean, arguments));
            }
        }).run(context -> {
            assertNull(context.getStartupFailure());
            assertTrue(java.lang.reflect.Proxy.isProxyClass(context.getBean(AgentMcpSecurityResolver.class).getClass()));
        });
    }

    @Test
    void optionalJwtClassesAreNotRequiredWhenOffButCannotSilentlyDisappearWhenEnabled() {
        contextRunner.withClassLoader(new FilteredClassLoader("org.springframework.security.oauth2"))
                .withPropertyValues("shenyu.plugins.agent.gateway.enabled=true")
                .run(context -> assertNotNull(context.getBean(AgentGatewayPlugin.class)));
        jwtContext().withClassLoader(new FilteredClassLoader("org.springframework.security.oauth2"))
                .run(context -> assertNotNull(context.getStartupFailure()));
    }

    @Test
    void blankDefaultTenantIsAConfigurationFailure() {
        jwtContext().withPropertyValues("shenyu.plugins.agent.gateway.security.jwt.default-tenant=")
                .run(context -> assertNotNull(context.getStartupFailure()));
    }

    @Test
    void jwtBridgeRequiresExactlyOneExplicitTenantPolicyAtStartup() {
        contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true", "shenyu.plugins.agent.gateway.security.jwt.enabled=true",
                        "shenyu.plugins.agent.gateway.security.jwt.issuer=https://issuer.example", "shenyu.plugins.agent.gateway.security.jwt.audience=mcp")
                .run(context -> assertNotNull(context.getStartupFailure()));
        jwtContext().withPropertyValues("shenyu.plugins.agent.gateway.security.jwt.default-tenant=tenant-a",
                        "shenyu.plugins.agent.gateway.security.jwt.tenant-claim-required=true")
                .run(context -> assertNotNull(context.getStartupFailure()));
        jwtContext().withPropertyValues("shenyu.plugins.agent.gateway.security.jwt.default-tenant=tenant-a",
                        "shenyu.plugins.agent.gateway.security.jwt.tenant-claim-required=false")
                .run(context -> assertNull(context.getStartupFailure()));
    }

    private ApplicationContextRunner jwtContext() {
        return contextRunner.withPropertyValues("shenyu.plugins.agent.gateway.enabled=true", "shenyu.plugins.agent.gateway.security.jwt.enabled=true",
                "shenyu.plugins.agent.gateway.security.jwt.issuer=https://issuer.example", "shenyu.plugins.agent.gateway.security.jwt.audience=mcp",
                "shenyu.plugins.agent.gateway.security.jwt.tenant-claim-required=true");
    }

    private MockServerWebExchange exchange() {
        return MockServerWebExchange.from(MockServerHttpRequest.post("/agent/mcp")
                .header("Content-Type", "application/json").header("Accept", "application/json, text/event-stream")
                .header("MCP-Protocol-Version", "2026-07-28").header("Mcp-Method", "tools/call").header("Mcp-Name", "read")
                .body("{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",\"params\":{\"name\":\"read\",\"_meta\":{"
                        + "\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\",\"io.modelcontextprotocol/clientCapabilities\":{}}}}"));
    }
}
