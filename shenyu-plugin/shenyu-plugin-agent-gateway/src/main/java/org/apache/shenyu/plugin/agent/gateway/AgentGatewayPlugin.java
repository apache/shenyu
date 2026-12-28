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

package org.apache.shenyu.plugin.agent.gateway;

import org.apache.shenyu.common.audit.AgentInvocationAuditEvent;
import org.apache.shenyu.common.audit.AgentInvocationAuditObserver;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AgentRuntimeMetrics;
import org.apache.shenyu.common.metrics.AiCallOutcome;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.plugin.agent.gateway.delegation.AgentHttpIdentityDelegator;
import org.apache.shenyu.plugin.agent.gateway.handle.AgentGatewayRuleHandle;
import org.apache.shenyu.plugin.agent.gateway.handle.AgentGatewayRuleHandleParser;
import org.apache.shenyu.plugin.agent.gateway.handler.AgentGatewayPluginDataHandler;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpDispatcher;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpHttpHandler;
import org.apache.shenyu.plugin.agent.gateway.security.AgentMcpSecurityResolver;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentToolRegistry;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentHttpToolInvoker;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentHttpToolExecutor;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.result.ShenyuResultWrap;
import org.apache.shenyu.plugin.api.utils.WebFluxResultUtils;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.web.server.ServerWebExchange;
import org.springframework.web.server.ResponseStatusException;
import reactor.core.publisher.Mono;
import reactor.core.publisher.SignalType;
import reactor.util.context.ContextView;

import java.util.Objects;
import java.util.List;
import java.util.UUID;
import java.util.concurrent.TimeUnit;

/**
 * Establishes an isolated request context, dispatching matched MCP rules locally
 * and continuing LLM traffic to the existing AI proxy chain.
 */
public class AgentGatewayPlugin extends AbstractShenyuPlugin {

    private static final Logger LOG = LoggerFactory.getLogger(AgentGatewayPlugin.class);

    private final AgentGatewayRuleHandleParser parser = new AgentGatewayRuleHandleParser();

    private final AgentMcpHttpHandler mcpHandler;

    private final AgentMcpSecurityResolver llmSecurityResolver;

    private final AiCallObserver aiObserver;

    private final AgentHttpIdentityDelegator identityDelegator;

    public AgentGatewayPlugin() {
        this(new AgentMcpHttpHandler(new AgentMcpDispatcher(new AgentToolRegistry(List.of()), "shenyu-agent-gateway", AgentGatewayConstants.MCP_SERVER_VERSION),
                exchange -> Mono.empty()));
    }

    public AgentGatewayPlugin(final AgentMcpHttpHandler mcpHandler) {
        this(mcpHandler, null, null);
    }

    public AgentGatewayPlugin(final AgentMcpHttpHandler mcpHandler, final AgentMcpSecurityResolver llmSecurityResolver, final AiCallObserver aiObserver) {
        this(mcpHandler, llmSecurityResolver, aiObserver, null);
    }

    public AgentGatewayPlugin(final AgentMcpHttpHandler mcpHandler, final AgentMcpSecurityResolver llmSecurityResolver,
                              final AiCallObserver aiObserver, final AgentHttpIdentityDelegator identityDelegator) {
        this.identityDelegator = identityDelegator;
        this.mcpHandler = Objects.requireNonNull(mcpHandler, "mcpHandler");
        this.llmSecurityResolver = llmSecurityResolver;
        this.aiObserver = aiObserver;
    }

    @Override
    protected Mono<Void> doExecute(final ServerWebExchange exchange, final ShenyuPluginChain chain,
                                   final SelectorData selector, final RuleData rule) {
        if (Boolean.FALSE.equals(selector.getContinued())) {
            return chain.execute(exchange);
        }
        return Mono.deferContextual(view -> {
            final AgentGatewayRuleHandle handle = resolveHandle(rule);
            if (!handle.isValid()) {
                return reject(exchange, handle.getErrorMessage(), selector, rule);
            }
            // LLM traffic reuses the id established by the AI request id plugin; MCP keeps its own entry.
            final AgentTrafficContext context = new AgentTrafficContext(
                    requestId(exchange, view, handle.getTrafficType()), handle.getTrafficType(), selector.getId(), rule.getId());
            final AgentRequestContext requestContext = context.toRequestContext(handle.getGeneration());
            final Object previousContext = exchange.getAttributes()
                    .put(AgentGatewayConstants.REQUEST_CONTEXT_ATTRIBUTE, context);
            // Access logging reads this attribute at response time. Install the resolved id even
            // when aiRequestId is absent or replaced a non-reusable value, then restore ownership.
            final Object previousRequestContext = exchange.getAttributes()
                    .put(AgentRequestContext.EXCHANGE_ATTRIBUTE, requestContext);
            if (handle.isResponseRequestId()) {
                registerResponseRequestId(exchange, context.getRequestId());
            }
            return Mono.defer(() -> "mcp".equals(handle.getTrafficType())
                    ? mcpHandler.handle(exchange, handle.getMcp(), context, handle.getGeneration(),
                            httpTools(exchange, chain, selector, rule, handle))
                    : handleLlm(exchange, chain, requestContext))
                    .contextWrite(reactorContext -> reactorContext.put(AgentGatewayConstants.REACTOR_CONTEXT_KEY, context)
                            .put(AgentRequestContext.REACTOR_KEY, requestContext))
                    .doFinally(signal -> {
                        restoreRequestContext(exchange, previousRequestContext, requestContext);
                        restorePreviousContext(exchange, previousContext, context);
                    });
        });
    }

    private AgentHttpToolInvoker httpTools(final ServerWebExchange exchange, final ShenyuPluginChain chain, final SelectorData selector,
                                          final RuleData rule, final AgentGatewayRuleHandle handle) {
        AgentHttpToolExecutor executor = new AgentHttpToolExecutor(exchange, chain, handle.getMcp().getMaxRequestBytes(), handle.getMcp().getMaxResponseBytes(), identityDelegator);
        String key = CacheKeyUtils.INST.getKey(rule);
        return (tool, invocation) -> executor.invoke(tool, invocation, () -> currentDelegationPolicy(key, handle, selector, rule));
    }

    private boolean currentDelegationPolicy(final String key, final AgentGatewayRuleHandle handle, final SelectorData selector, final RuleData rule) {
        if (AgentGatewayPluginDataHandler.CACHED_HANDLE.get().obtainHandle(key) != handle) {
            return false;
        }
        BaseDataCache cache = BaseDataCache.getInstance();
        PluginData plugin = cache.obtainPluginData(named());
        if (Objects.isNull(plugin) || !Boolean.TRUE.equals(plugin.getEnabled())) {
            return false;
        }
        List<SelectorData> selectors = cache.obtainSelectorData(named());
        List<RuleData> rules = cache.obtainRuleData(selector.getId());
        return Boolean.TRUE.equals(selector.getEnabled()) && Objects.nonNull(selectors) && selectors.contains(selector)
                && containsEnabledRule(rules, rule);
    }

    private boolean containsEnabledRule(final List<RuleData> rules, final RuleData rule) {
        return Boolean.TRUE.equals(rule.getEnabled()) && Objects.nonNull(rules) && rules.contains(rule);
    }

    private Mono<Void> handleLlm(final ServerWebExchange exchange, final ShenyuPluginChain chain, final AgentRequestContext initial) {
        return Mono.defer(() -> {
            Object callback = exchange.getAttribute(AgentRuntimeMetrics.KEY);
            AiRequestObservation observation = new AiRequestObservation(aiObserver, initial,
                    callback instanceof AgentRuntimeMetrics metrics ? metrics : AgentRuntimeMetrics.NOOP);
            Mono<AgentRequestContext> identity = Objects.isNull(llmSecurityResolver) ? Mono.just(initial)
                    : Mono.defer(() -> llmSecurityResolver.resolve(exchange))
                            .switchIfEmpty(Mono.error(new ResponseStatusException(HttpStatus.UNAUTHORIZED)))
                            .map(trusted -> initial.withIdentity(trusted.getTenant().orElse(null), trusted.getSubject()));
            // Only identity resolution errors are recovered here. A downstream write failure
            // must retain its existing error path and must never trigger another proxy request.
            Mono<Void> execution = Objects.isNull(llmSecurityResolver) ? Mono.defer(() -> chain.execute(exchange)) : identity.onErrorResume(error -> {
                observation.failure(error instanceof ResponseStatusException ? AiCallOutcome.REJECTED : AiCallOutcome.ERROR);
                exchange.getResponse().setStatusCode(error instanceof ResponseStatusException status
                        ? status.getStatusCode() : HttpStatus.INTERNAL_SERVER_ERROR);
                return exchange.getResponse().setComplete().then(Mono.empty());
            }).flatMap(context -> {
                observation.updateContext(context);
                return Mono.defer(() -> chain.execute(exchange))
                        .contextWrite(reactorContext -> reactorContext.put(AgentRequestContext.REACTOR_KEY, context));
            });
            return execution.contextWrite(context -> context.put(AiRequestObservation.REACTOR_KEY, observation))
                    .doOnError(observation::error)
                    .doFinally(signal -> observation.finish(signal, Objects.isNull(exchange.getResponse().getStatusCode())
                            ? null : exchange.getResponse().getStatusCode().value()));
        });
    }

    private void restoreRequestContext(final ServerWebExchange exchange, final Object previousContext,
                                       final AgentRequestContext currentContext) {
        // Same ownership discipline as the traffic context: never clear a value installed by
        // another execution on this exchange.
        if (Objects.isNull(previousContext)) {
            exchange.getAttributes().remove(AgentRequestContext.EXCHANGE_ATTRIBUTE, currentContext);
        } else {
            exchange.getAttributes().replace(AgentRequestContext.EXCHANGE_ATTRIBUTE, currentContext,
                    previousContext);
        }
    }

    private void restorePreviousContext(final ServerWebExchange exchange, final Object previousContext,
                                        final AgentTrafficContext currentContext) {
        // DefaultServerWebExchange uses a ConcurrentHashMap for attributes. The conditional
        // Map.remove/replace operations rely on a mutable map that supports these methods;
        // they avoid clearing a context installed by another execution on this exchange.
        if (Objects.isNull(previousContext)) {
            exchange.getAttributes().remove(AgentGatewayConstants.REQUEST_CONTEXT_ATTRIBUTE, currentContext);
        } else {
            exchange.getAttributes().replace(AgentGatewayConstants.REQUEST_CONTEXT_ATTRIBUTE, currentContext,
                    previousContext);
        }
    }

    private AgentGatewayRuleHandle resolveHandle(final RuleData rule) {
        final String key = CacheKeyUtils.INST.getKey(rule);
        final AgentGatewayRuleHandle cached = AgentGatewayPluginDataHandler.CACHED_HANDLE.get().obtainHandle(key);
        if (Objects.nonNull(cached) && Objects.equals(cached.getRawHandle(), rule.getHandle())) {
            return cached;
        }
        final AgentGatewayRuleHandle parsed = parser.parse(rule.getHandle());
        // Only data sync may publish or restore an identity-bearing generation. An admitted request
        // can still hold old RuleData after a replacement or deletion.
        boolean delegates = Objects.nonNull(parsed.getMcp()) && parsed.getMcp().getHttpTools().getTools().values().stream()
                .anyMatch(tool -> tool.getIdentityDelegation().isPresent());
        if (!delegates && Objects.isNull(cached)) {
            AgentGatewayPluginDataHandler.CACHED_HANDLE.get().getAllCache().putIfAbsent(key, parsed);
        }
        return parsed;
    }

    private void registerResponseRequestId(final ServerWebExchange exchange, final String requestId) {
        exchange.getResponse().beforeCommit(() -> {
            final HttpHeaders headers = exchange.getResponse().getHeaders();
            headers.set(AgentGatewayConstants.REQUEST_ID_HEADER, requestId);
            return Mono.empty();
        });
    }

    private String requestId(final ServerWebExchange exchange, final ContextView view, final String trafficType) {
        if ("mcp".equals(trafficType)) {
            return UUID.randomUUID().toString();
        }
        final String attributed = contextRequestId(exchange.getAttribute(AgentRequestContext.EXCHANGE_ATTRIBUTE));
        if (AgentRequestContext.isReusableRequestId(attributed)) {
            return attributed;
        }
        final String subscribed = contextRequestId(view.getOrDefault(AgentRequestContext.REACTOR_KEY, null));
        if (AgentRequestContext.isReusableRequestId(subscribed)) {
            return subscribed;
        }
        if (Objects.nonNull(attributed) || Objects.nonNull(subscribed)) {
            // Never log the rejected value; it may contain characters unsafe for log output.
            LOG.warn("Replacing an invalid existing AI request id on the Agent Gateway path");
        }
        return UUID.randomUUID().toString();
    }

    private String contextRequestId(final Object value) {
        return value instanceof AgentRequestContext context ? context.getRequestId() : null;
    }

    private String rejectRequestId(final ServerWebExchange exchange) {
        final String existing = contextRequestId(exchange.getAttribute(AgentRequestContext.EXCHANGE_ATTRIBUTE));
        return AgentRequestContext.isReusableRequestId(existing) ? existing : UUID.randomUUID().toString();
    }

    private Mono<Void> reject(final ServerWebExchange exchange, final String reason, final SelectorData selector, final RuleData rule) {
        exchange.getResponse().setStatusCode(HttpStatus.INTERNAL_SERVER_ERROR);
        final Object error = ShenyuResultWrap.error(exchange, HttpStatus.INTERNAL_SERVER_ERROR.value(),
                AgentGatewayConstants.CONFIG_INVALID_CODE + ": " + reason, null);
        long started = System.nanoTime();
        String requestId = rejectRequestId(exchange);
        return WebFluxResultUtils.result(exchange, error).doFinally(signal -> {
            Object callback = exchange.getAttribute(AgentInvocationAuditObserver.EXCHANGE_ATTRIBUTE);
            if (callback instanceof AgentInvocationAuditObserver audit) {
                try {
                    audit.record(AgentInvocationAuditEvent.logical().requestId(requestId)
                            .selectorId(selector.getId()).ruleId(rule.getId()).configurationVersion("unknown").policyVersion("agent-rule-admission-v1")
                            .decision(AgentInvocationAuditEvent.Decision.REJECTED)
                            .outcome(signal == SignalType.CANCEL ? "CANCELLED" : "SERVER_ERROR").reason("INVALID_CONFIGURATION")
                            .httpStatus(HttpStatus.INTERNAL_SERVER_ERROR.value()).elapsedMillis(TimeUnit.NANOSECONDS.toMillis(Math.max(0, System.nanoTime() - started))).build());
                } catch (RuntimeException ignored) {
                    // Do not expose the rejected configuration or alter its response.
                }
            }
        });
    }

    @Override
    public boolean skip(final ServerWebExchange exchange) {
        return Boolean.TRUE.equals(exchange.getAttribute(AgentGatewayConstants.HTTP_TOOL_CALL_ATTRIBUTE));
    }

    @Override
    public String named() {
        return PluginEnum.AGENT_GATEWAY.getName();
    }

    @Override
    public int getOrder() {
        return PluginEnum.AGENT_GATEWAY.getCode();
    }
}
