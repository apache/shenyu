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

import com.fasterxml.jackson.databind.JsonNode;
import com.google.common.collect.Lists;
import com.google.common.collect.Maps;
import com.google.gson.JsonArray;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import com.google.gson.JsonPrimitive;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.StringUtils;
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
import org.apache.shenyu.plugin.ai.protocol.AiProtocolDetector;
import org.apache.shenyu.plugin.ai.protocol.AiProtocols;
import org.apache.shenyu.plugin.ai.protocol.AiRequestBody;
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
import java.util.Map;
import java.util.Objects;

/**
 * Ai Prompt Plugin.
 */
public class AiPromptPlugin extends AbstractShenyuPlugin {

    private static final Logger LOG = LoggerFactory.getLogger(AiPromptPlugin.class);

    /**
     * The input field of the OpenAI Responses protocol payloads.
     */
    private static final String INPUT = "input";

    private final List<HttpMessageReader<?>> messageReaders;
    
    public AiPromptPlugin(final List<HttpMessageReader<?>> messageReaders) {
        this.messageReaders = messageReaders;
    }
    
    @Override
    protected Mono<Void> doExecute(final ServerWebExchange exchange, final ShenyuPluginChain chain, final SelectorData selector, final RuleData rule) {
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
        return ServerWebExchangeUtils.rewriteRequestBody(exchange, messageReaders,
                        originalBody -> Mono.just(decorateRequest(exchange, originalBody, finalAiPromptConfig)))
                .flatMap(chain::execute)
                .onErrorResume(error -> {
                    if (error instanceof ResponsiveException) {
                        return WebFluxResultUtils.failedResult((ResponsiveException) error);
                    }
                    return Mono.error(error);
                });
        
    }
    
    private String decorateRequest(final ServerWebExchange exchange, final String originalBody, final AiPromptConfig config) {
        final JsonNode root = AiRequestBody.read(originalBody);
        final String protocol = AiProtocolDetector.resolve(exchange, root).orElse(AiProtocols.UNKNOWN);
        AiRequestViewOperations.ensurePublished(exchange, originalBody, root, null, protocol);
        if (Objects.isNull(root) || !root.isObject() || AiProtocols.UNKNOWN.equals(protocol)) {
            return originalBody;
        }
        if (!hasPrepend(config) && !hasAppend(config)) {
            return originalBody;
        }
        // Bind before decoration, even if the expected input field is missing.
        exchange.getAttributes().putIfAbsent(Constants.AI_REQUIRED_CLIENT_PROTOCOL, protocol);
        final String decoratedBody;
        if (AiProtocols.OPENAI_CHAT.equals(protocol) && root.path(Constants.MESSAGES).isArray()) {
            decoratedBody = decorateBody(originalBody, config);
        } else if (AiProtocols.OPENAI_RESPONSES.equals(protocol)) {
            decoratedBody = decorateResponsesBody(originalBody, config);
        } else {
            decoratedBody = originalBody;
        }
        if (!Objects.equals(decoratedBody, originalBody)) {
            AiRequestViewOperations.ensurePublished(exchange, decoratedBody, PluginEnum.AI_PROMPT.getName(), protocol);
        }
        return decoratedBody;
    }

    private static boolean hasPrepend(final AiPromptConfig config) {
        return StringUtils.isNoneBlank(config.getPrepend(), config.getPreRole());
    }

    private static boolean hasAppend(final AiPromptConfig config) {
        return StringUtils.isNoneBlank(config.getAppend(), config.getPostRole());
    }

    private String decorateBody(final String originalBody, final AiPromptConfig aiPromptConfig) {
        Map<String, Object> requestBodyMap = GsonUtils.getInstance().convertToMap(originalBody);
        Object rawMessages = requestBodyMap.get(Constants.MESSAGES);
        
        // If there is no message body, return directly
        if (Objects.isNull(rawMessages)) {
            return originalBody;
        }
        List messages = (List) rawMessages;
        if (CollectionUtils.isEmpty(messages)) {
            return originalBody;
        }
        
        List<Object> decoratedMessages = Lists.newArrayList();
        // If prepend in aiPromptConfig is not empty, add prepend to the front of message body
        if (hasPrepend(aiPromptConfig)) {
            // Assemble prepend content role
            Map<String, Object> prependMap = Maps.newHashMap();
            prependMap.put(Constants.CONTENT, aiPromptConfig.getPrepend());
            prependMap.put(Constants.ROLE, aiPromptConfig.getPreRole());
            decoratedMessages.add(prependMap);
        }
        decoratedMessages.addAll(messages);
        // If append in aiPromptConfig is not empty, add append to the end of message body
        if (hasAppend(aiPromptConfig)) {
            // Assemble append content role
            Map<String, Object> appendMap = Maps.newHashMap();
            appendMap.put(Constants.CONTENT, aiPromptConfig.getAppend());
            appendMap.put(Constants.ROLE, aiPromptConfig.getPostRole());
            decoratedMessages.add(appendMap);
        }
        requestBodyMap.put(Constants.MESSAGES, decoratedMessages);
        return GsonUtils.getInstance().toJson(requestBodyMap);
    }

    private String decorateResponsesBody(final String originalBody, final AiPromptConfig aiPromptConfig) {
        // Preserve the original decimal precision when serializing the validated request.
        JsonObject body = JsonParser.parseString(originalBody).getAsJsonObject();
        JsonArray inputItems = new JsonArray();
        if (hasPrepend(aiPromptConfig)) {
            inputItems.add(message(aiPromptConfig.getPreRole(), aiPromptConfig.getPrepend()));
        }
        JsonElement input = body.get(INPUT);
        if (input instanceof JsonPrimitive text && text.isString()) {
            inputItems.add(message("user", text.getAsString()));
        } else if (input instanceof JsonArray items) {
            inputItems.addAll(items);
        } else {
            return originalBody;
        }
        if (hasAppend(aiPromptConfig)) {
            inputItems.add(message(aiPromptConfig.getPostRole(), aiPromptConfig.getAppend()));
        }
        body.add(INPUT, inputItems);
        return body.toString();
    }

    private static JsonObject message(final String role, final String content) {
        JsonObject item = new JsonObject();
        item.addProperty(Constants.ROLE, role);
        item.addProperty(Constants.CONTENT, content);
        return item;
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
