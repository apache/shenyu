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

package org.apache.shenyu.plugin.ai.prompt;

import java.util.Map;
import org.apache.commons.lang3.StringUtils;
import com.google.gson.JsonArray;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.plugin.AiPromptConfig;
import org.apache.shenyu.common.dto.convert.rule.AiPromptHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.Singleton;
import org.apache.shenyu.plugin.ai.common.view.AiRequestViewOperations;
import org.apache.shenyu.plugin.ai.prompt.handler.AiPromptPluginDataHandler;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.exception.ResponsiveException;
import org.apache.shenyu.plugin.api.utils.WebFluxResultUtils;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
import org.apache.shenyu.plugin.base.utils.AiPassthroughPolicy;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.base.utils.ServerWebExchangeUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.http.codec.HttpMessageReader;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.util.List;
import java.util.Objects;

/**
 * Ai Prompt Plugin.
 */
public class AiPromptPlugin extends AbstractShenyuPlugin {

    private static final Logger LOG = LoggerFactory.getLogger(AiPromptPlugin.class);
    
    private final List<HttpMessageReader<?>> messageReaders;

    private final PromptGatewayRegistry registry;
    
    public AiPromptPlugin(final List<HttpMessageReader<?>> messageReaders) {
        this(messageReaders, new PromptGatewayRegistry(Map.of()));
    }

    public AiPromptPlugin(final List<HttpMessageReader<?>> messageReaders, final PromptGatewayRegistry registry) {
        this.messageReaders = messageReaders;
        this.registry = registry;
    }
    
    @Override
    protected Mono<Void> doExecute(final ServerWebExchange exchange, final ShenyuPluginChain chain, final SelectorData selector, final RuleData rule) {
        AiPromptHandle binding = GsonUtils.getGson().fromJson(rule.getHandle(), AiPromptHandle.class);
        if (Objects.nonNull(binding) && StringUtils.isNotBlank(binding.getRegistryAlias())) {
            return registry.execute(exchange, chain, new PromptGatewayRegistry.Binding(rule.getNamespaceId(), binding.getRegistryAlias()), messageReaders);
        }
        AiPromptConfig aiPromptConfig = Singleton.INST.get(AiPromptConfig.class);
        if (Objects.isNull(aiPromptConfig)) {
            aiPromptConfig = new AiPromptConfig();
        }
        
        AiPromptHandle aiPromptHandle = AiPromptPluginDataHandler.CACHED_HANDLE.get().obtainHandle(CacheKeyUtils.INST.getKey(rule));
        
        // Create final config with selector handle taking precedence
        if (Objects.nonNull(aiPromptHandle)) {
            aiPromptConfig = new AiPromptConfig();
            aiPromptConfig.setPreRole(aiPromptHandle.getPreRole());
            aiPromptConfig.setPrepend(aiPromptHandle.getPrepend());
            aiPromptConfig.setPostRole(aiPromptHandle.getPostRole());
            aiPromptConfig.setAppend(aiPromptHandle.getAppend());
        }
        
        AiPassthroughPolicy.markIncompatible(exchange);
        final AiPromptConfig finalAiPromptConfig = aiPromptConfig;
        return ServerWebExchangeUtils.rewriteRequestBody(exchange,
                        messageReaders,
                        originalBody -> {
                            // the first holder of the wire body publishes its bounded view once
                            AiRequestViewOperations.ensurePublished(exchange, originalBody, null);
                            final String decoratedBody = decorateBody(originalBody, finalAiPromptConfig);
                            if (!Objects.equals(decoratedBody, originalBody)) {
                                // only a real mutation creates a new generation
                                AiRequestViewOperations.ensurePublished(exchange, decoratedBody, PluginEnum.AI_PROMPT.getName());
                            }
                            return Mono.just(decoratedBody);
                        }
                ).flatMap(chain::execute)
                .onErrorResume(error -> {
                    if (error instanceof ResponsiveException) {
                        return WebFluxResultUtils.failedResult((ResponsiveException) error);
                    }
                    return Mono.error(error);
                });
        
    }
    
    private String decorateBody(final String originalBody, final AiPromptConfig aiPromptConfig) {
        JsonObject requestBody = GsonUtils.getInstance().fromJson(originalBody, JsonObject.class);
        JsonElement messages = requestBody.get(Constants.MESSAGES);
        if (Objects.isNull(messages) || messages.isJsonNull() || messages.getAsJsonArray().size() == 0) {
            return originalBody;
        }
        boolean prepend = Objects.nonNull(aiPromptConfig.getPreRole()) && Objects.nonNull(aiPromptConfig.getPrepend());
        boolean append = Objects.nonNull(aiPromptConfig.getPostRole()) && Objects.nonNull(aiPromptConfig.getAppend());
        if (!prepend && !append) {
            return originalBody;
        }
        JsonArray decorated = new JsonArray();
        if (prepend) {
            decorated.add(promptMessage(aiPromptConfig.getPreRole(), aiPromptConfig.getPrepend()));
        }
        decorated.addAll(messages.getAsJsonArray());
        if (append) {
            decorated.add(promptMessage(aiPromptConfig.getPostRole(), aiPromptConfig.getAppend()));
        }
        requestBody.add(Constants.MESSAGES, decorated);
        return requestBody.toString();
    }

    private JsonObject promptMessage(final String role, final String content) {
        JsonObject message = new JsonObject();
        message.addProperty(Constants.ROLE, role);
        message.addProperty(Constants.CONTENT, content);
        return message;
    }

    @Override
    public String named() {
        return PluginEnum.AI_PROMPT.getName();
    }

    @Override
    public int getOrder() {
        return PluginEnum.AI_PROMPT.getCode();
    }
}
