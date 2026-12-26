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
 
package org.apache.shenyu.common.enums;

import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;

/**
 * PluginEnum.
 *
 * <p>Logging plugin entries are kept as core compatibility API for AbstractLoggingPlugin,
 * even when their concrete plugin modules are migrated out of the main tree.</p>
 */
public enum PluginEnum {

    /**
     * Global plugin enum.
     */
    GLOBAL(-1, 0, "global"),
    
    /**
     * Tcp plugin enum.
     */
    TCP(320, 0, "tcp"),
    
    /**
     * Mqtt plugin enum.
     */
    MQTT(125, 0, "mqtt"),

    /**
     * the mock plugin enum.
     */
    MOCK(1, 0, "mock"),
    
    /**
     * the cache plugin enum.
     */
    CACHE(10, 0, "cache"),
    
    /**
     * Monitor plugin enum.
     */
    METRICS(15, 0, "metrics"),

    /**
     * Tracing plugin enum.
     */
    TRACING(0, 0, "tracing"),
    
    /**
     * Sign plugin enum.
     */
    SIGN(20, 0, "sign"),
    
    /**
     * Jwt plugin enum.
     */
    JWT(30, 0, "jwt"),
    
    /**
     * OAuth2 plugin enum.
     */
    OAUTH2(40, 0, "oauth2"),

    /**
     * Casdoor plugin enum.
     */
    CASDOOR(40, 0, "casdoor"),

    /**
     * Waf plugin enum.
     */
    WAF(50, 0, "waf"),
    
    /**
     * Rate limiter plugin enum.
     */
    RATE_LIMITER(60, 0, "rateLimiter"),

    /**
     * AI Request Transformer plugin enum.
     */
    AI_REQUEST_TRANSFORMER(65, 0, "aiRequestTransformer"),

    /**
     * AI Response Transformer plugin enum.
     */
    AI_RESPONSE_TRANSFORMER(66, 0, "aiResponseTransformer"),

    /**
     * Param mapping plugin enum.
     */
    PARAM_MAPPING(70, 0, "paramMapping"),
    
    /**
     * Context path plugin enum.
     */
    CONTEXT_PATH(80, 0, "contextPath"),
    
    /**
     * Rewrite plugin enum.
     */
    REWRITE(90, 0, "rewrite"),

    /**
     * Post rewrite WAF plugin enum.
     * Re-checks the rewritten URI against the WAF rules after {@link #REWRITE}, and reuses the WAF
     * plugin's data, selectors and rules.
     * It is not configured or persisted separately and only executes when a rewritten raw path is
     * available.
     * The code is only the default order; at runtime it follows the current sort of
     * {@link #REWRITE} through {@code ShenyuPlugin#sortAfter()}, and runs before
     * {@link #REQUEST} through {@code ShenyuPlugin#sortBefore()}.
     */
    POST_REWRITE_WAF(REWRITE.code + 1, 0, "postRewriteWaf"),

    /**
     * Jwe payload plugin enum.
     */
    JWE_PAYLOAD(99, 0, "jwePayload"),
    
    /**
     * Cryptor request plugin enum.
     */
    CRYPTOR_REQUEST(100, 0, "cryptorRequest"),
    
    /**
     * Redirect plugin enum.
     */
    REDIRECT(110, 0, "redirect"),

    /**
     * Post redirect WAF plugin enum.
     * Re-checks the root-path redirect target against the WAF rules after {@link #REDIRECT}, and
     * reuses the WAF plugin's data, selectors and rules.
     * It is not configured or persisted separately and only executes when the redirect plugin
     * stashed a root-path redirect handle.
     * The code is only the default order; at runtime it follows the current sort of
     * {@link #REDIRECT} through {@code ShenyuPlugin#sortAfter()}, and runs before
     * {@link #REDIRECT_DISPATCHER} through {@code ShenyuPlugin#sortBefore()}.
     */
    POST_REDIRECT_WAF(REDIRECT.code + 1, 0, "postRedirectWaf"),

    /**
     * Redirect dispatcher plugin enum.
     * Handles redirect URIs starting with {@code /} after {@link #REDIRECT}, consuming the
     * matched redirect handle that redirect stored temporarily in the exchange.
     * It is not configured or persisted separately and only runs after redirect through
     * {@code ShenyuPlugin#sortAfter()}; the code is only its default order.
     */
    REDIRECT_DISPATCHER(POST_REDIRECT_WAF.code + 1, 0, "redirectDispatcher"),
    
    /**
     * Request plugin enum.
     */
    REQUEST(120, 0, "request"),
    
    /**
     * GeneralContext plugin enum.
     */
    GENERAL_CONTEXT(125, 0, "generalContext"),
    
    /**
     * Hystrix plugin enum.
     */
    HYSTRIX(130, 0, "hystrix"),
    
    /**
     * Sentinel plugin enum.
     */
    SENTINEL(140, 0, "sentinel"),
    
    /**
     * Resilience4J plugin enum.
     */
    RESILIENCE4J(310, 0, "resilience4j"),
    
    /**
     * Logging console plugin enum.
     */
    LOGGING_CONSOLE(160, 0, "loggingConsole"),

    /**
     * AI Prompt plugin enum.
     */
    AI_PROMPT(170, 0, "aiPrompt"),
    
    /**
     * Logging RocketMQ plugin enum.
     */
    LOGGING_ROCKETMQ(170, 0, "loggingRocketMQ"),

    /**
     * Logging Rabbitmq plugin enum.
     */
    LOGGING_RABBITMQ(171, 0, "loggingRabbitMQ"),

    /**
     * Logging Aliyun sls compatibility enum.
     * The implementation moved to the plugin store, but the name and sort are stable API.
     */
    LOGGING_ALIYUN_SLS(175, 0, "loggingAliyunSls"),

    /**
     * Logging Tencent cls compatibility enum.
     * The implementation moved to the plugin store, but the name and sort are stable API.
     */
    LOGGING_TENCENT_CLS(176, 0, "loggingTencentCls"),

    /**
     * Logging Huawei lts compatibility enum.
     * The implementation moved to the plugin store, but the name and sort are stable API.
     */
    LOGGING_HUAWEI_LTS(177, 0, "loggingHuaweiLts"),

    /**
     * Logging Kafka plugin enum.
     */
    LOGGING_KAFKA(180, 0, "loggingKafka"),

    /**
     * Logging Pulsar plugin enum.
     */
    LOGGING_PULSAR(185, 0, "loggingPulsar"),

    /**
     * Logging ElasticSearch plugin enum.
     */
    LOGGING_ELASTIC_SEARCH(190, 0, "loggingElasticSearch"),

    /**
     * Logging ClickHouse plugin enum.
     */
    LOGGING_CLICK_HOUSE(195, 0, "loggingClickHouse"),
    
    /**
     * Divide plugin enum.
     */
    DIVIDE(200, 0, "divide"),
    
    /**
     * springCloud plugin enum.
     */
    SPRING_CLOUD(200, 0, "springCloud"),
    
    /**
     * webSocket plugin enum.
     */
    WEB_SOCKET(200, 0, "websocket"),
    
    /**
     * Uri plugin enum.
     */
    URI(205, 0, "uri"),

    /**
     * Shadow traffic plugin enum.
     */
    SHADOW(207, 0, "shadow"),

    /**
     * Web client plugin enum.
     */
    WEB_CLIENT(210, 0, "webClient"),
    
    /**
     * Netty http client plugin enum.
     */
    NETTY_HTTP_CLIENT(210, 0, "nettyHttpClient"),
    
    /**
     * ModifyResponse plugin enum.
     */
    MODIFY_RESPONSE(220, 0, "modifyResponse"),
    
    /**
     * Param transform plugin enum.
     */
    RPC_PARAM_TRANSFORM(300, 0, "paramTransform"),
    
    /**
     * Dubbo plugin enum.
     */
    DUBBO(310, 0, "dubbo"),
    
    /**
     * Sofa plugin enum.
     */
    SOFA(310, 0, "sofa"),
    
    /**
     * Tars plugin enum.
     */
    TARS(310, 0, "tars"),
    
    /**
     * GPRC plugin enum.
     */
    GRPC(310, 0, "grpc"),
    
    /**
     * Cryptor response plugin enum.
     */
    CRYPTOR_RESPONSE(410, 0, "cryptorResponse"),
    
    /**
     * Response plugin enum.
     */
    RESPONSE(420, 0, "response"),

    /**
     * Key-auth plugin enum.
     */
    KEY_AUTH(150, 0, "keyAuth"),

    /**
     * Ai-proxy plugin enum.
     */
    AI_PROXY(199, 0, "aiProxy"),

    /**
     * Ai-request-id plugin enum.
     */
    AI_REQUEST_ID(168, 0, "aiRequestId"),

    /**
     * Agent gateway plugin enum.
     */
    AGENT_GATEWAY(169, 0, "agentGateway"),

    /**
     * Ai-token-limiter plugin enum.
     */
    AI_TOKEN_LIMITER(171, 0, "aiTokenLimiter"),

    /**
     * Pii-detection plugin enum.
     */
    PII_DETECTION(196, 0, "piiDetection"),

    /**
     * Sensitive-word plugin enum.
     */
    SENSITIVE_WORD(197, 0, "sensitiveWord"),

    /**
     * Mcp-server plugin enum.
     */
    MCP_SERVER(180, 0, "mcpServer"),
    
    /**
     * Basic-auth plugin enum.
     */
    BASIC_AUTH(150, 0, "basicAuth");
    
    /**
     * When the application starts, the plugin is cached and we can obtained by name.
     * When there are duplicate plugin names, it can be detected and resolved at compile time.
     */
    private static final Map<String, PluginEnum> PLUGIN_ENUM_MAP = Arrays.stream(PluginEnum.values()).collect(Collectors.toMap(plugin -> plugin.name, plugin -> plugin));
    
    private final int code;
    
    private final int role;
    
    private final String name;
    
    /**
     * all args constructor.
     *
     * @param code code
     * @param role role
     * @param name name
     */
    PluginEnum(final int code, final int role, final String name) {
        this.code = code;
        this.role = role;
        this.name = name;
    }
    
    /**
     * get code.
     *
     * @return code code
     */
    public int getCode() {
        return code;
    }
    
    /**
     * get role.
     *
     * @return role role
     */
    public int getRole() {
        return role;
    }
    
    /**
     * get name.
     *
     * @return name name
     */
    public String getName() {
        return name;
    }
    
    /**
     * get plugin enum by name.
     *
     * @param name plugin name.
     * @return plugin enum.
     */
    public static PluginEnum getPluginEnumByName(final String name) {
        return PLUGIN_ENUM_MAP.getOrDefault(name, PluginEnum.GLOBAL);
    }
    
    /**
     * get upstream plugin names.
     *
     * @return List string
     */
    public static List<String> getUpstreamNames() {
        return Arrays.asList(DIVIDE.name, GRPC.name, TARS.name, SPRING_CLOUD.name, DUBBO.name);
    }
}
