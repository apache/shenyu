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

import com.fasterxml.jackson.databind.ObjectMapper;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.AiModelRoutingPolicy;
import org.apache.shenyu.common.enums.PluginHandlerEventEnum;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.agent.gateway.AgentGatewayPlugin;
import org.apache.shenyu.plugin.agent.gateway.handler.AgentGatewayPluginDataHandler;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpHttpHandler;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentToolRegistry;
import org.apache.shenyu.plugin.ai.proxy.enhanced.AiProxyPlugin;
import org.apache.shenyu.plugin.ai.proxy.enhanced.conversion.AiProtocolConverterFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiProxyPluginHandler;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiSelectorCredentials;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAi;
import org.apache.shenyu.plugin.ai.proxy.enhanced.routing.AiProtocolRouteResolver;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyEngine;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.config.AiProxyConfigService;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.WebClientAiProxyTransport;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.PluginHandlerEvent;
import org.apache.shenyu.plugin.base.credential.MountedOutboundCredentialProvider;
import org.apache.shenyu.web.handler.ShenyuWebHandler;
import org.apache.shenyu.web.loader.ShenyuLoaderService;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.http.MediaType;
import org.springframework.http.server.reactive.ReactorHttpHandlerAdapter;
import org.springframework.test.web.reactive.server.WebTestClient;
import org.springframework.web.reactive.function.client.WebClient;
import org.springframework.web.server.adapter.WebHttpHandlerBuilder;
import reactor.core.publisher.Mono;
import reactor.netty.DisposableServer;
import reactor.netty.http.server.HttpServer;

import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.CopyOnWriteArrayList;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

class VirtualModelTenantIdentityTest {

    private static final ObjectMapper JSON = new ObjectMapper();

    private static final String SCOPE = "models";

    private static final String SELECTOR = "virtual-aiProxy";

    private final List<String> observed = new CopyOnWriteArrayList<>();

    @TempDir
    private Path mount;

    private AiSelectorCredentials credentials;

    private DisposableServer upstream;

    private DisposableServer gateway;

    @Test
    void authenticatedTenantsUseTheirOwnGrantsForTheSameRequestedAlias() throws Exception {
        upstream = HttpServer.create().host("127.0.0.1").port(0).handle((request, response) ->
                request.receive().aggregate().asString().flatMap(body -> Mono.fromCallable(() -> {
                    observed.add(JSON.readTree(body).get("model").textValue() + "/" + request.requestHeaders().get("Authorization"));
                    return "{\"choices\":[{\"index\":0,\"message\":{\"role\":\"assistant\",\"content\":\"hello\"},\"finish_reason\":\"stop\"}]}";
                }).flatMap(value -> response.header("Content-Type", "application/json").sendString(Mono.just(value)).then()))).bindNow();
        ShenyuConfig config = new ShenyuConfig();
        config.getSelectorMatchCache().getCache().setEnabled(false);
        config.getRuleMatchCache().getCache().setEnabled(false);
        ConfigurableApplicationContext application = mock(ConfigurableApplicationContext.class);
        when(application.getBean(ShenyuConfig.class)).thenReturn(config);
        when(application.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(application);
        JwtAgentMcpSecurityResolver resolver = new JwtAgentMcpSecurityResolver(SignedJwtTestFixture.ISSUER, "mcp", null, true);
        AgentGatewayPlugin agent = new AgentGatewayPlugin(new AgentMcpHttpHandler(ResourceMcpTestFixture.dispatcher(new AgentToolRegistry(List.of())), resolver),
                resolver, event -> { });
        register(agent, "{\"trafficType\":\"LLM\"}");
        RuleData agentRule = BaseDataCache.getInstance().obtainRuleData("virtual-agentGateway").get(0);
        new AgentGatewayPluginDataHandler().handlerRule(agentRule);
        AiProxyProtocolFactory protocols = new AiProxyProtocolFactory(List.of(new OpenAiChat()));
        AiProxyProviderFactory providers = new AiProxyProviderFactory(List.of(new OpenAi()));
        credentials = new AiSelectorCredentials(new MountedOutboundCredentialProvider(mount));
        AiProxyPluginHandler proxyHandler = new AiProxyPluginHandler(providers, protocols, credentials);
        AiProxyEngine engine = AiProxyEngine.builder(protocols, providers, new AiProtocolRouteResolver(new AiProtocolConverterFactory(List.of())),
                new WebClientAiProxyTransport(WebClient.builder().build())).build();
        AiProxyPlugin proxy = new AiProxyPlugin(new AiProxyConfigService(proxyHandler), engine, proxyHandler);
        SelectorData selector = register(proxy, "{}");
        AiModelRoutingPolicy policy = new AiModelRoutingPolicy(1, Map.of("a", target("a"), "b", target("b")), Map.of(
                "alpha", Map.of("assistant", Map.of("a", 1)), "beta", Map.of("assistant", Map.of("b", 1))));
        selector.setHandle(JSON.writeValueAsString(Map.of("modelRouting", policy)));
        proxyHandler.handlerSelector(selector);
        await().atMost(Duration.ofSeconds(10)).ignoreExceptions().until(() -> proxyHandler.routing(selector, proxyHandler.scopedHandle(selector)).policy().revision() == 1);
        ShenyuWebHandler handler = new ShenyuWebHandler(List.of(proxy, agent), mock(ShenyuLoaderService.class), config);
        handler.onApplicationEvent(new PluginHandlerEvent(PluginHandlerEventEnum.SORTED, BaseDataCache.getInstance().obtainPluginData(agent.named())));
        gateway = HttpServer.create().host("127.0.0.1").port(0).handle(new ReactorHttpHandlerAdapter(
                WebHttpHandlerBuilder.webHandler(handler).filter(SignedJwtTestFixture.filter()).build())).bindNow();
        WebTestClient client = WebTestClient.bindToServer().baseUrl("http://127.0.0.1:" + gateway.port()).responseTimeout(Duration.ofSeconds(10)).build();

        request(client, "alpha").expectStatus().isOk().expectBody().returnResult();
        request(client, "beta").expectStatus().isOk().expectBody().returnResult();
        request(client, "unbound").expectStatus().isForbidden().expectBody().returnResult();
        assertEquals(List.of("model-a/Bearer secret-a", "model-b/Bearer secret-b"), observed);
    }

    private WebTestClient.ResponseSpec request(final WebTestClient client, final String tenant) {
        String jwt = SignedJwtTestFixture.token(Map.of("tenant_id", tenant), SignedJwtTestFixture.KEY, SignedJwtTestFixture.ISSUER);
        return client.post().uri("/chat").headers(headers -> headers.setBearerAuth(jwt)).header("X-Tenant-Id", "beta")
                .contentType(MediaType.APPLICATION_JSON)
                .bodyValue("{\"model\":\"assistant\",\"messages\":[{\"role\":\"user\",\"content\":\"hello\"}]}").exchange();
    }

    private AiModelRoutingPolicy.Target target(final String id) throws Exception {
        String endpoint = "http://127.0.0.1:" + upstream.port();
        Path file = Files.createDirectory(mount.resolve(id)).resolve("v1.json");
        Files.write(file, JSON.writeValueAsBytes(Map.of("name", SELECTOR, "namespaceId", SCOPE, "provider", "openai",
                "endpoint", endpoint, "credentialRef", id, "credentialVersion", "v1", "apiKey", "secret-" + id)));
        return new AiModelRoutingPolicy.Target("openai", endpoint, "model-" + id, id, "v1", true, 1000,
                Set.of("openai-chat"), Set.of("TEXT_INPUT", "TEXT_OUTPUT"));
    }

    private static SelectorData register(final ShenyuPlugin plugin, final String handle) {
        final BaseDataCache cache = BaseDataCache.getInstance();
        PluginData data = new PluginData();
        data.setName(plugin.named());
        data.setEnabled(true);
        data.setSort(plugin.getOrder());
        cache.cachePluginData(data);
        SelectorData selector = SelectorData.builder().id("virtual-" + plugin.named()).pluginName(plugin.named()).namespaceId(SCOPE)
                .enabled(true).continued(true).logged(false).sort(0).type(0).matchMode(0).build();
        cache.cacheSelectData(selector);
        RuleData rule = RuleData.builder().id(selector.getId() + "-rule").selectorId(selector.getId()).pluginName(plugin.named())
                .namespaceId(SCOPE).enabled(true).logged(false).sort(0).matchMode(0).handle(handle).build();
        cache.cacheRuleData(rule);
        return selector;
    }

    @AfterEach
    void release() {
        if (Objects.nonNull(gateway)) {
            gateway.disposeNow();
        }
        if (Objects.nonNull(credentials)) {
            credentials.close();
        }
        if (Objects.nonNull(upstream)) {
            upstream.disposeNow();
        }
        for (String plugin : List.of("agentGateway", "aiProxy")) {
            BaseDataCache.getInstance().removeRuleDataBySelectorId("virtual-" + plugin);
            BaseDataCache.getInstance().removeSelectDataByPluginName(plugin);
            BaseDataCache.getInstance().removePluginDataByPluginName(plugin);
        }
        AgentGatewayPluginDataHandler.CACHED_HANDLE.get().removeHandle("virtual-agentGateway_virtual-agentGateway-rule");
    }
}
