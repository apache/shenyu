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

package org.apache.shenyu.plugin.ai.proxy.enhanced;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.node.ArrayNode;
import com.fasterxml.jackson.databind.node.JsonNodeFactory;
import com.fasterxml.jackson.databind.node.ObjectNode;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.ai.AiPromptRequestFacts;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.dto.ProxyApiKeyData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.AiProxyHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AgentRuntimeMetrics;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.common.view.AiRequestViewOperations;
import org.apache.shenyu.plugin.ai.protocol.AiProtocolDetector;
import org.apache.shenyu.plugin.ai.protocol.AiProtocols;
import org.apache.shenyu.plugin.ai.protocol.AiRequestBody;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiProxyApiKeyCache;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiResponseCacheScope;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiResponseCacheScopeResolver;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiModelTargetCredentials;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiProxyPluginHandler;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiSelectorCredentials;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiStreamRetirement;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.routing.AiModelRequirements;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.config.AiProxyConfigService;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiObservationSupport;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning.AiExchangePlanner;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyEngine;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyKeyIdentityResolver;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.credential.PreparedOutboundCredential;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
import org.apache.shenyu.plugin.base.utils.AiPassthroughPolicy;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.HttpStatusCode;
import org.springframework.http.MediaType;
import org.springframework.http.server.reactive.ServerHttpResponse;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.function.BiFunction;
import java.util.function.Function;
import java.util.function.Supplier;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import static org.springframework.http.HttpMethod.GET;

/**
 * Terminal AI proxy gateway boundary backed exclusively by AiProxyEngine.
 */
public class AiProxyPlugin extends AbstractShenyuPlugin {

    private static final Logger LOG = LoggerFactory.getLogger(AiProxyPlugin.class);

    private static final int MAX_REQUEST_BODY_SIZE_BYTES = 5 * 1024 * 1024;

    private static final String MODEL_DISCOVERY_PATH = "/v1/models";

    private static final AiProxyFailureMapper FAILURE_MAPPER = new AiProxyFailureMapper();

    private static final Pattern BEARER_TOKEN = Pattern.compile("Bearer +([A-Za-z0-9._~+/-]+=*)", Pattern.CASE_INSENSITIVE);

    private final AiProxyConfigService aiProxyConfigService;

    private final AiProxyEngine aiProxyEngine;

    private final AiProxyPluginHandler aiProxyPluginHandler;

    private final AiCallObserver observer;

    private final AiResponseCacheScopeResolver cacheScopeResolver;

    public AiProxyPlugin(final AiProxyConfigService aiProxyConfigService, final AiProxyEngine aiProxyEngine, final AiProxyPluginHandler aiProxyPluginHandler) {
        this(aiProxyConfigService, aiProxyEngine, aiProxyPluginHandler, null);
    }

    public AiProxyPlugin(final AiProxyConfigService aiProxyConfigService, final AiProxyEngine aiProxyEngine,
                         final AiProxyPluginHandler aiProxyPluginHandler, final AiCallObserver observer) {
        this(aiProxyConfigService, aiProxyEngine, aiProxyPluginHandler, observer, null);
    }

    /**
     * Create a proxy with an explicit, application-owned cache authorization adapter.
     *
     * @param aiProxyConfigService configuration resolver
     * @param aiProxyEngine exchange engine
     * @param aiProxyPluginHandler synchronized configuration
     * @param observer optional logical call observer
     * @param cacheScopeResolver optional cache authorization adapter
     */
    public AiProxyPlugin(final AiProxyConfigService aiProxyConfigService, final AiProxyEngine aiProxyEngine,
                         final AiProxyPluginHandler aiProxyPluginHandler, final AiCallObserver observer,
                         final AiResponseCacheScopeResolver cacheScopeResolver) {
        this.aiProxyConfigService = aiProxyConfigService;
        this.aiProxyEngine = aiProxyEngine;
        this.aiProxyPluginHandler = aiProxyPluginHandler;
        this.observer = observer;
        this.cacheScopeResolver = cacheScopeResolver;
    }

    @Override
    protected Mono<Void> doExecute(final ServerWebExchange exchange, final ShenyuPluginChain chain, final SelectorData selector, final RuleData rule) {
        return Mono.deferContextual(view -> {
            AiRequestObservation inherited = view.getOrDefault(AiRequestObservation.REACTOR_KEY, null);
            AgentRequestContext identity = Objects.nonNull(inherited) ? inherited.getContext() : AiObservationSupport.context(view, selector.getId(), rule.getId());
            final RequestRoute route;
            if (MODEL_DISCOVERY_PATH.equals(StringUtils.removeEnd(exchange.getRequest().getPath().pathWithinApplication().value(), "/"))) {
                final AiProxyHandle handle;
                try {
                    handle = aiProxyPluginHandler.resolveSelectorHandle(selector);
                } catch (IllegalArgumentException invalidConfig) {
                    exchange.getResponse().setStatusCode(HttpStatus.SERVICE_UNAVAILABLE);
                    return observeCall(exchange, identity, inherited, ignored -> exchange.getResponse().setComplete());
                } catch (RuntimeException failure) {
                    return observeCall(exchange, identity, inherited, ignored -> Mono.error(failure));
                }
                if (Objects.nonNull(handle) && handle.isModelDiscoveryEnabled()) {
                    return withProxyKey(exchange, selector, handle, identity, (resolved, ignored) -> modelDiscovery(exchange, handle, selector, resolved, inherited))
                            .onErrorResume(error -> handleFailure(exchange.getResponse(), error));
                }
                route = new RequestRoute(selector, rule, () -> handle);
            } else {
                // Reserve stream capacity before looking up a provider route.
                route = new RequestRoute(selector, rule, () -> aiProxyPluginHandler.resolveSelectorHandle(selector));
            }
            return observeCall(exchange, identity, inherited, observation -> {
                AiStreamRetirement retirement = aiProxyPluginHandler.getStreamRetirement();
                return Objects.isNull(retirement) ? executeRequest(exchange, route, observation, null)
                        : retirement.track(selector, rule, session -> executeRequest(exchange, route, observation, session));
            });
        });
    }

    private Mono<Void> observeCall(final ServerWebExchange exchange, final AgentRequestContext identity, final AiRequestObservation inherited,
                                   final Function<AiRequestObservation, Mono<Void>> call) {
        Object callback = exchange.getAttribute(AgentRuntimeMetrics.KEY);
        AiRequestObservation observation = Objects.nonNull(inherited) ? inherited
                : new AiRequestObservation(observer, identity, callback instanceof AgentRuntimeMetrics metrics ? metrics : AgentRuntimeMetrics.NOOP);
        AiPromptRequestFacts prompt = exchange.getAttribute(AiPromptRequestFacts.EXCHANGE_ATTRIBUTE);
        if (Objects.nonNull(prompt)) {
            AiPromptRequestFacts.Revision revision = prompt.revision();
            observation.updateContext(observation.getContext().withPromptRevision(revision.promptId(), revision.promptVersion()));
        }
        return Mono.defer(() -> call.apply(observation))
                .doOnError(error -> observation.failure(AiObservationSupport.outcome(error)))
                .onErrorResume(error -> handleFailure(exchange.getResponse(), error))
                .doFinally(signal -> {
                    if (Objects.isNull(inherited)) {
                        HttpStatusCode status = exchange.getResponse().getStatusCode();
                        observation.finish(signal, Objects.isNull(status) ? null : status.value());
                    }
                }).contextWrite(context -> context.put(AiRequestObservation.REACTOR_KEY, observation)
                        .put(AgentRequestContext.REACTOR_KEY, observation.getContext()))
                .contextWrite(context -> Objects.isNull(prompt) ? context.delete(AiPromptRequestFacts.EXCHANGE_ATTRIBUTE)
                        : context.put(AiPromptRequestFacts.EXCHANGE_ATTRIBUTE, prompt));
    }

    private Mono<Void> withProxyKey(final ServerWebExchange exchange, final SelectorData selector, final AiProxyHandle handle,
                                    final AgentRequestContext identity, final BiFunction<AgentRequestContext, ProxyApiKeyData, Mono<Void>> admitted) {
        return Mono.deferContextual(view -> {
            if (Objects.isNull(handle) || !"true".equalsIgnoreCase(handle.getProxyEnabled())) {
                return admitted.apply(identity, null);
            }
            String proxyKey = resolveProxyKey(exchange.getRequest().getHeaders(), handle.isProxyBearerEnabled());
            ProxyApiKeyData mapping = StringUtils.isEmpty(proxyKey) ? null : AiProxyApiKeyCache.getInstance().getValidatedMapping(selector.getId(), proxyKey);
            boolean bindsIdentity = handle.hasProxyKeyIdentities();
            if (Objects.isNull(mapping) || !bindsIdentity && Objects.isNull(mapping.getRealApiKey())) {
                exchange.getResponse().setStatusCode(HttpStatus.UNAUTHORIZED);
                return exchange.getResponse().setComplete();
            }
            AgentRequestContext current = identity.withApiKeyId(mapping.getId());
            AgentRequestContext resolved = bindsIdentity ? AiProxyKeyIdentityResolver.resolve(current, mapping, handle.getModelRouting(), selector) : current;
            view.<AiRequestObservation>getOrEmpty(AiRequestObservation.REACTOR_KEY).ifPresent(observation -> observation.updateContext(resolved));
            return admitted.apply(resolved, mapping);
        });
    }

    private Mono<Void> executeRequest(final ServerWebExchange exchange, final RequestRoute route,
                                      final AiRequestObservation observation, final AiStreamRetirement.Session session) {
        SelectorData selector = route.selector();
        final AiProxyHandle handle;
        try {
            handle = route.lookup().get();
        } catch (IllegalArgumentException invalidConfig) {
            exchange.getResponse().setStatusCode(HttpStatus.SERVICE_UNAVAILABLE);
            return exchange.getResponse().setComplete();
        }
        if (Objects.nonNull(handle) && handle.isPassthrough()) {
            return forwardNative(exchange, handle, observation, session);
        }
        return withProxyKey(exchange, selector, handle, observation.getContext(), (resolved, mapping) -> {
            AiCommonConfig config = authorizedConfig(selector, handle, mapping, session);
            Supplier<Mono<Void>> forward = () -> readBody(exchange)
                    .flatMap(body -> {
                        final JsonNode payload = inspectRequest(exchange, body, config, session);
                        if (Objects.nonNull(handle) && Objects.nonNull(handle.getModelRouting())) {
                            return aiProxyEngine.executeRouted(body, config, aiProxyPluginHandler.routing(selector, handle), promptFor(exchange, selector),
                                    response -> writeResponse(exchange.getResponse(), response, observation))
                                    .contextWrite(context -> context.put(AgentRequestContext.REACTOR_KEY, resolved));
                        }
                        Optional<AiCommonConfig> fallback = aiProxyConfigService.resolveDynamicFallbackFromPayload(config, handle, payload)
                                .or(() -> aiProxyConfigService.resolveAdminFallbackConfig(config, handle));
                        return cacheScope(exchange, selector, route.rule()).flatMap(scope ->
                                aiProxyEngine.execute(body, payload, config, fallback, response -> writeResponse(exchange.getResponse(), response, observation))
                                        .contextWrite(context -> scope.map(value -> context.put(AiResponseCacheScope.REACTOR_KEY, value))
                                                .orElseGet(() -> context.delete(AiResponseCacheScope.REACTOR_KEY))));
                    });
            if (AiSelectorCredentials.managed(handle)) {
                return Mono.using(() -> aiProxyPluginHandler.acquireCredential(selector, handle, config),
                        lease -> lease.apply(key -> {
                            config.setApiKey(key);
                            return forward.get();
                        }), PreparedOutboundCredential.Lease::close);
            }
            return forward.get();
        });
    }

    private static String resolveProxyKey(final HttpHeaders headers, final boolean bearerEnabled) {
        String key = headers.getFirst(Constants.X_API_KEY);
        if (!bearerEnabled) {
            return key;
        }
        if (headers.getOrEmpty(Constants.X_API_KEY).size() > 1 || headers.getOrEmpty(HttpHeaders.AUTHORIZATION).size() > 1) {
            return null;
        }
        if (Objects.nonNull(key) && (key.isBlank() || key.contains(","))) {
            return null;
        }
        String authorization = headers.getFirst(HttpHeaders.AUTHORIZATION);
        if (Objects.isNull(authorization)) {
            return key;
        }
        String token = parseBearerToken(authorization);
        return Objects.isNull(key) || key.equals(token) ? token : null;
    }

    private static String parseBearerToken(final String authorization) {
        Matcher bearer = BEARER_TOKEN.matcher(authorization);
        return bearer.matches() ? bearer.group(1) : null;
    }

    private AiCommonConfig authorizedConfig(final SelectorData selector, final AiProxyHandle handle,
                                             final ProxyApiKeyData mapping, final AiStreamRetirement.Session session) {
        if (Objects.nonNull(session) && Objects.nonNull(mapping)) {
            session.authorize(mapping);
        }
        AiCommonConfig config = aiProxyConfigService.resolvePrimaryConfig(selector.getNamespaceId(), handle);
        if (Objects.nonNull(mapping) && !handle.hasProxyKeyIdentities()) {
            config.setApiKey(mapping.getRealApiKey());
        }
        return config;
    }

    private Mono<String> readBody(final ServerWebExchange exchange) {
        return DataBufferUtils.join(exchange.getRequest().getBody(), MAX_REQUEST_BODY_SIZE_BYTES)
                .map(buffer -> {
                    try {
                        return buffer.toString(StandardCharsets.UTF_8);
                    } finally {
                        DataBufferUtils.release(buffer);
                    }
                })
                .defaultIfEmpty("");
    }

    private JsonNode inspectRequest(final ServerWebExchange exchange, final String body, final AiCommonConfig config,
                                    final AiStreamRetirement.Session session) {
        JsonNode payload = AiRequestBody.read(body);
        String protocol = config.getProtocol();
        if (Objects.isNull(protocol) || protocol.isBlank()) {
            Optional<String> resolved = AiProtocolDetector.resolve(exchange, payload);
            resolved.ifPresent(config::setProtocol);
            protocol = resolved.orElse(AiProtocols.UNKNOWN);
        } else {
            warnOnDetectionMismatch(exchange, protocol);
        }
        // A rejected body must also supersede earlier inspections.
        AiRequestViewOperations.ensurePublished(exchange, body, payload, PluginEnum.AI_PROXY.getName(), protocol);
        if (Objects.isNull(payload) || !payload.isObject()) {
            throw new ShenyuException("AI request body must be a valid JSON object");
        }
        checkClientProtocol(exchange, protocol);
        if (Objects.nonNull(session) && !payload.path("stream").asBoolean(Boolean.TRUE.equals(config.getStream()))) {
            session.close();
        }
        return payload;
    }

    private static void checkClientProtocol(final ServerWebExchange exchange, final String protocol) {
        String requiredProtocol = exchange.getAttribute(Constants.AI_REQUIRED_CLIENT_PROTOCOL);
        if (Objects.nonNull(requiredProtocol) && !requiredProtocol.equals(protocol)) {
            throw new AiProxyException(AiProxyException.Kind.ACCESS_DENIED, "AI protocol conflicts with the request policy", null);
        }
    }

    private AiPromptRequestFacts promptFor(final ServerWebExchange exchange, final SelectorData selector) {
        Object attribute = exchange.getAttribute(AiPromptRequestFacts.EXCHANGE_ATTRIBUTE);
        if (Objects.isNull(attribute)) {
            return null;
        }
        if (attribute instanceof AiPromptRequestFacts facts && facts.namespaceId().equals(selector.getNamespaceId())) {
            return facts;
        }
        throw new AiProxyException(AiProxyException.Kind.ACCESS_DENIED, "AI model access denied", null);
    }

    private Mono<Void> modelDiscovery(final ServerWebExchange exchange, final AiProxyHandle handle,
                                      final SelectorData selector, final AgentRequestContext identity, final AiRequestObservation inherited) {
        if (!GET.equals(exchange.getRequest().getMethod())) {
            exchange.getResponse().setStatusCode(HttpStatus.METHOD_NOT_ALLOWED);
            exchange.getResponse().getHeaders().setAllow(Set.of(GET));
            return exchange.getResponse().setComplete();
        }
        AiCommonConfig config = aiProxyConfigService.resolvePrimaryConfig(selector.getNamespaceId(), handle);
        AiPromptRequestFacts prompt = promptFor(exchange, selector);
        AiExchangePlanner.validateRouting(config, identity, prompt);
        String protocol = StringUtils.defaultIfBlank(config.getProtocol(), AiProtocols.OPENAI_CHAT);
        checkClientProtocol(exchange, protocol);
        AiModelRequirements requirements = AiModelRequirements.forText(protocol).forPrompt(prompt);
        AiModelTargetCredentials snapshot = aiProxyPluginHandler.discoveryRouting(selector, handle, protocol);
        return Mono.using(snapshot::retain, admitted -> writeModelDiscovery(exchange.getResponse(), admitted.modelAliases(identity.getTenant(), requirements), inherited),
                AiModelTargetCredentials::release);
    }

    private Mono<Void> writeModelDiscovery(final ServerHttpResponse response, final List<String> aliases, final AiRequestObservation inherited) {
        ObjectNode list = JsonNodeFactory.instance.objectNode().put("object", "list");
        ArrayNode data = list.putArray("data");
        aliases.forEach(alias -> data.addObject().put("id", alias).put("object", "model").put("created", 0).put("owned_by", "shenyu"));
        response.setStatusCode(HttpStatus.OK);
        response.getHeaders().setContentType(MediaType.APPLICATION_JSON);
        response.getHeaders().setCacheControl("no-store");
        Mono<DataBuffer> body = Mono.fromSupplier(() -> response.bufferFactory().wrap(list.toString().getBytes(StandardCharsets.UTF_8)));
        if (Objects.nonNull(inherited)) {
            body = body.doOnNext(ignored -> inherited.downstreamFlushed());
        }
        return response.writeWith(body.doOnDiscard(DataBuffer.class, DataBufferUtils::release));
    }

    private Mono<Void> forwardNative(final ServerWebExchange exchange, final AiProxyHandle handle, final AiRequestObservation observation,
                                     final AiStreamRetirement.Session session) {
        if (AiPassthroughPolicy.isIncompatible(exchange)) {
            exchange.getResponse().setStatusCode(HttpStatus.SERVICE_UNAVAILABLE);
            return exchange.getResponse().setComplete();
        }
        AiPassthroughRequest request = AiPassthroughRequest.from(exchange.getRequest(), handle);
        return aiProxyEngine.forwardNative(request.upstream(), exchange.getRequest().getBody(), request.protocol(), observation,
                upstream -> {
                    if (Objects.nonNull(session) && !upstream.isEventStream()) {
                        session.close();
                    }
                    return writeResponse(exchange.getResponse(), upstream, observation);
                });
    }

    private void warnOnDetectionMismatch(final ServerWebExchange exchange, final String configuredProtocol) {
        // Detection never overrides the configured client protocol.
        if (!AiProtocolDetector.isDetectable(configuredProtocol)) {
            return;
        }
        AiProtocolDetector.resolved(exchange)
                .filter(detected -> !detected.equals(configuredProtocol))
                .ifPresent(detected -> LOG.warn("configured AI protocol {} contradicts the detected protocol {} of path {}",
                        configuredProtocol, detected, exchange.getRequest().getPath().value()));
    }

    private Mono<Optional<AiResponseCacheScope>> cacheScope(final ServerWebExchange exchange, final SelectorData selector, final RuleData rule) {
        if (Objects.isNull(cacheScopeResolver) || !org.springframework.http.HttpMethod.POST.equals(exchange.getRequest().getMethod())
                || !exchange.getRequest().getCookies().isEmpty()
                || exchange.getRequest().getHeaders().containsKey("Cache-Control")
                || exchange.getRequest().getHeaders().containsKey("Pragma")) {
            return Mono.just(Optional.empty());
        }
        return Mono.defer(() -> cacheScopeResolver.resolve(exchange, selector.getId(), rule.getId()))
                .map(scope -> Optional.of(new AiResponseCacheScope(scope.tenant(), scope.subject(), scope.accessScope(),
                        scope.policyRevision(), scope.promptVersion(), selector.getId(), rule.getId())))
                .defaultIfEmpty(Optional.empty());
    }

    private Mono<Void> writeResponse(final ServerHttpResponse response, final AiUpstreamResponse upstream, final AiRequestObservation observation) {
        response.setStatusCode(HttpStatusCode.valueOf(upstream.getStatusCode()));
        AiPassthroughRequest.copyEndToEndHeaders(upstream.getHeaders(), response.getHeaders());
        // the response bytes cross into the downstream write path here: this is the gateway-side
        // handover, not the moment the client receives them, which the gateway cannot observe.
        // It is recorded when the first non-empty chunk actually enters the write path, because a
        // response that carries no byte was never handed over.
        Flux<DataBuffer> body = upstream.getBody()
                .doOnNext(bytes -> {
                    if (bytes.length > 0) {
                        observation.downstreamFlushed();
                    }
                })
                .map(bytes -> response.bufferFactory().wrap(bytes))
                .doOnDiscard(DataBuffer.class, DataBufferUtils::release)
                .doOnCancel(observation::downstreamDisconnected);
        // the body subscription and the outer writing publisher terminate independently: the first
        // one observes a peer that stopped consuming, the second one reports how the write ended,
        // so an aborted or failed write is never inferred from a normal outer completion alone
        return response.writeAndFlushWith(body.map(buffer -> Mono.just(buffer).doOnDiscard(DataBuffer.class, DataBufferUtils::release)))
                .doOnCancel(observation::downstreamDisconnected)
                .doOnError(ignored -> observation.downstreamWriteFailed());
    }

    private Mono<Void> handleFailure(final ServerHttpResponse response, final Throwable error) {
        if (response.isCommitted()) {
            return Mono.error(error);
        }
        AiProxyFailureResponse failureResponse = FAILURE_MAPPER.map(error);
        LOG.warn("AI proxy failed before response commitment: {}", error.getClass().getSimpleName());
        response.setStatusCode(failureResponse.getStatus());
        failureResponse.getHeaders().forEach((name, values) -> response.getHeaders().put(name, values));
        return response.setComplete();
    }

    @Override
    public int getOrder() {
        return PluginEnum.AI_PROXY.getCode();
    }

    @Override
    public String named() {
        return PluginEnum.AI_PROXY.getName();
    }

    private record RequestRoute(SelectorData selector, RuleData rule, Supplier<AiProxyHandle> lookup) {
    }
}
