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

package org.apache.shenyu.plugin.websocket;

import io.netty.handler.codec.http.websocketx.WebSocketClientHandshakeException;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.impl.WebSocketRuleHandle;
import org.apache.shenyu.common.enums.LoadBalanceEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.common.metrics.GatewayRuntimeMetrics;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.result.ShenyuResultEnum;
import org.apache.shenyu.plugin.api.result.ShenyuResultWrap;
import org.apache.shenyu.plugin.api.utils.RequestUrlUtils;
import org.apache.shenyu.plugin.api.utils.WebFluxResultUtils;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.base.utils.LoadbalancerUtils;
import org.apache.shenyu.plugin.websocket.handler.WebSocketPluginDataHandler;
import org.apache.shenyu.plugin.websocket.handler.WebSocketSessionRetirement;
import org.apache.shenyu.plugin.websocket.handler.WebSocketSessionRetirement.Session;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.server.reactive.ServerHttpRequest;
import org.springframework.http.server.reactive.ServerHttpRequestDecorator;
import org.springframework.lang.NonNull;
import org.springframework.util.StringUtils;
import org.springframework.web.reactive.socket.CloseStatus;
import org.springframework.web.reactive.socket.WebSocketHandler;
import org.springframework.web.reactive.socket.WebSocketMessage;
import org.springframework.web.reactive.socket.WebSocketSession;
import org.springframework.web.reactive.socket.client.WebSocketClient;
import org.springframework.web.reactive.socket.server.WebSocketService;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.netty.http.server.HttpServerRequest;

import java.net.URI;
import java.util.Arrays;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Function;
import java.util.stream.Collectors;

/**
 * The type Web socket plugin.
 */
public class WebSocketPlugin extends AbstractShenyuPlugin {

    private static final Logger LOG = LoggerFactory.getLogger(WebSocketPlugin.class);

    private static final String SEC_WEB_SOCKET_PROTOCOL = "Sec-WebSocket-Protocol";

    // IANA-registered close codes added after RFC 6455.
    private static final int SERVICE_RESTART_CLOSE_CODE = 1012;

    private static final int TRY_AGAIN_LATER_CLOSE_CODE = 1013;

    private static final int BAD_GATEWAY_CLOSE_CODE = 1014;

    /**
     * Load balancers that reserve the selected upstream's inflight count during selection.
     * Keep this in one place: the plugin's gate and {@link InflightWebSocketHandler}'s release
     * contract have to agree on exactly this set.
     */
    private static final Set<String> SELECTION_RESERVING_ALGORITHMS = Set.of(
            LoadBalanceEnum.ADAPTIVE.getName(),
            LoadBalanceEnum.P2C.getName(),
            LoadBalanceEnum.SHORTEST_RESPONSE.getName());

    private final WebSocketClient webSocketClient;

    private final WebSocketService webSocketService;

    private final WebSocketSessionRetirement retirement;

    /**
     * Instantiates a new Web socket plugin.
     *
     * @param webSocketClient  the web socket client
     * @param webSocketService the web socket service
     */
    public WebSocketPlugin(final WebSocketClient webSocketClient, final WebSocketService webSocketService) {
        this(webSocketClient, webSocketService, null);
    }

    public WebSocketPlugin(final WebSocketClient webSocketClient, final WebSocketService webSocketService, final WebSocketSessionRetirement retirement) {
        this.retirement = retirement;
        this.webSocketClient = webSocketClient;
        this.webSocketService = webSocketService;
    }
    
    @Override
    protected String getRawPath(final ServerWebExchange exchange) {
        return RequestUrlUtils.getRewrittenRawPath(exchange);
    }

    @Override
    protected Mono<Void> doExecute(final ServerWebExchange exchange, final ShenyuPluginChain chain, final SelectorData selector, final RuleData rule) {
        if (Objects.isNull(retirement)) {
            return connect(exchange, chain, selector, rule, null);
        }
        return retirement.track(selector, rule, session -> connect(exchange, chain, selector, rule, session), Mono.defer(() -> {
            if (exchange.getResponse().isCommitted()) {
                return Mono.empty();
            }
            exchange.getResponse().setStatusCode(HttpStatus.SERVICE_UNAVAILABLE);
            return exchange.getResponse().setComplete();
        }));
    }

    private Mono<Void> connect(final ServerWebExchange exchange, final ShenyuPluginChain chain, final SelectorData selector, final RuleData rule, final Session session) {
        final List<Upstream> upstreamList = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId(selector.getId());
        final ShenyuContext shenyuContext = exchange.getAttribute(Constants.CONTEXT);
        if (CollectionUtils.isEmpty(upstreamList) || Objects.isNull(shenyuContext)) {
            LOG.error("websocket upstream configuration error：{}", rule);
            return chain.execute(exchange);
        }
        final WebSocketRuleHandle ruleHandle = buildRuleHandle(rule);
        Upstream upstream = LoadbalancerUtils.getForExchange(upstreamList, ruleHandle.getLoadBalance(), exchange);
        if (Objects.isNull(upstream)) {
            LOG.error("websocket has no upstream, error:{}", rule);
            Object error = ShenyuResultWrap.error(exchange, ShenyuResultEnum.CANNOT_FIND_HEALTHY_UPSTREAM_URL);
            return WebFluxResultUtils.result(exchange, error);
        }
        if (Objects.nonNull(session)) {
            session.selected(upstream);
        }
        URI wsRequestUrl = buildWsRealPath(exchange, upstream, shenyuContext);
        if (LOG.isDebugEnabled()) {
            LOG.debug("websocket upstream url: {}", toLogUrl(wsRequestUrl));
        }
        HttpHeaders headers = exchange.getRequest().getHeaders();
        // Do not copy raw Sec-WebSocket-* headers. The client builds the upstream offer from
        // the handler's parsed protocols, including an empty list when none were requested.
        HttpHeaders filtered = filterHeaders(headers);
        List<String> protocols = buildWsProtocols(headers);
        // Validate the upstream selection before upgrading the client, then relay on that same connection.
        WebSocketHandler upstreamHandler = withProtocols(protocols, proxy -> upgradeClient(exchange, proxy, protocols, session));
        return startSession(upstream, ruleHandle, upstreamHandler, handler -> webSocketClient.execute(wsRequestUrl, filtered, handler))
                .onErrorResume(WebSocketClientHandshakeException.class, error -> exchange.getResponse().isCommitted()
                        ? Mono.error(error) : rejectHandshake(exchange));
    }

    private Mono<Void> startSession(final Upstream upstream, final WebSocketRuleHandle ruleHandle,
                                    final WebSocketHandler handler, final Function<WebSocketHandler, Mono<Void>> handshake) {
        final boolean selectionAlreadyReserved = SELECTION_RESERVING_ALGORITHMS.contains(ruleHandle.getLoadBalance());
        if (LoadBalanceEnum.LEAST_ACTIVITY.getName().equals(ruleHandle.getLoadBalance()) || selectionAlreadyReserved) {
            InflightWebSocketHandler inflightHandler = new InflightWebSocketHandler(handler, upstream, selectionAlreadyReserved);
            Mono<Void> result = Mono.defer(() -> handshake.apply(inflightHandler));
            if (selectionAlreadyReserved) {
                // An upgrade can finish before its session. Release here only if the session never started.
                return result.doFinally(signalType -> inflightHandler.releaseSelectionIfSessionDidNotStart());
            }
            return result;
        }
        return handshake.apply(handler);
    }

    private Mono<Void> upgradeClient(final ServerWebExchange exchange, final WebSocketSession proxy, final List<String> offered, final Session reservation) {
        if (Objects.nonNull(reservation) && reservation.connected(proxy, null)) {
            return reservation.finish();
        }
        String selected = proxy.getHandshakeInfo().getSubProtocol();
        if (!matchesOffer(offered, selected)) {
            return proxy.close(CloseStatus.PROTOCOL_ERROR).then(Mono.defer(() -> rejectHandshake(exchange)));
        }
        ServerWebExchange negotiated = offered.isEmpty() ? exchange : selectProtocol(exchange, selected);
        List<String> agreed = offered.isEmpty() ? List.of() : List.of(selected);
        // Reactor Netty subscribes to the upgraded session separately. Keep the upstream alive
        // until the relay ends, even when handleRequest completes right after the handshake.
        Sinks.Empty<Void> finished = Sinks.empty();
        AtomicBoolean started = new AtomicBoolean();
        WebSocketHandler downstream = withProtocols(agreed, session -> {
            started.set(true);
            return handleDownstream(session, proxy, selected, reservation, finished).doFinally(signal -> finished.tryEmitEmpty());
        });
        return webSocketService.handleRequest(negotiated, downstream)
                .then(Mono.defer(() -> started.get() ? finished.asMono() : proxy.close()))
                .doFinally(signal -> finished.tryEmitEmpty());
    }

    private Mono<Void> handleDownstream(final WebSocketSession session, final WebSocketSession proxy, final String selected,
                                        final Session reservation, final Sinks.Empty<Void> finished) {
        if (Objects.nonNull(reservation) && reservation.connected(proxy, session)) {
            // The handshake may have signalled finished already. Let this late peer complete its close write.
            return reservation.finish();
        }
        Mono<Void> sessionFlow = Objects.equals(selected, session.getHandshakeInfo().getSubProtocol())
                ? trackedRelay(session, proxy, reservation)
                : Mono.when(session.close(CloseStatus.PROTOCOL_ERROR), proxy.close(CloseStatus.PROTOCOL_ERROR));
        return sessionFlow.takeUntilOther(finished.asMono());
    }

    private static boolean matchesOffer(final List<String> offered, final String selected) {
        if (offered.isEmpty()) {
            return Objects.isNull(selected);
        }
        return StringUtils.hasText(selected) && offered.contains(selected);
    }

    private ServerWebExchange selectProtocol(final ServerWebExchange exchange, final String selected) {
        // Netty also checks the first native header line, independently of the Spring request.
        ServerHttpRequest request = exchange.getRequest();
        if (request.getHeaders().getOrEmpty(SEC_WEB_SOCKET_PROTOCOL).size() > 1
                && ServerHttpRequestDecorator.getNativeRequest(request) instanceof HttpServerRequest nativeRequest) {
            nativeRequest.requestHeaders().set(SEC_WEB_SOCKET_PROTOCOL, selected);
        }
        // Spring matches raw comma-separated values without trimming individual offers.
        return exchange.mutate().request(builder -> builder.headers(headers -> headers.set(SEC_WEB_SOCKET_PROTOCOL, selected))).build();
    }

    private Mono<Void> rejectHandshake(final ServerWebExchange exchange) {
        exchange.getResponse().setStatusCode(HttpStatus.BAD_GATEWAY);
        return exchange.getResponse().setComplete();
    }

    private WebSocketHandler withProtocols(final List<String> protocols, final WebSocketHandler handler) {
        return new WebSocketHandler() {

            @NonNull
            @Override
            public List<String> getSubProtocols() {
                return protocols;
            }

            @NonNull
            @Override
            public Mono<Void> handle(@NonNull final WebSocketSession session) {
                return handler.handle(session);
            }
        };
    }

    private Mono<Void> trackedRelay(final WebSocketSession session, final WebSocketSession proxy, final Session reservation) {
        if (!GatewayRuntimeMetrics.isTrackingEnabled()) {
            return relay(session, proxy, reservation);
        }
        // Count only subscribed relays. A handshake can finish before the sessions close.
        return Mono.defer(() -> relay(session, proxy, reservation))
                .doFirst(GatewayRuntimeMetrics::incrementWebSocketStreams)
                .doFinally(signal -> GatewayRuntimeMetrics.decrementWebSocketStreams());
    }

    private Mono<Void> relay(final WebSocketSession session, final WebSocketSession proxySocketSession, final Session reservation) {
        // Use retain() for Reactor Netty
        Mono<Void> proxySessionSend = proxySocketSession.send(session.receive().doOnNext(WebSocketMessage::retain));
        Mono<Void> serverSessionSend = session.send(proxySocketSession.receive().doOnNext(WebSocketMessage::retain));
        if (Objects.nonNull(reservation)) {
            // zip cancels the opposite receive on the first completion, which can send an empty Close ahead of 1001.
            proxySessionSend = proxySessionSend.then(Mono.defer(reservation::finish));
            serverSessionSend = serverSessionSend.then(Mono.defer(reservation::finish));
        }
        Mono<Void> messages = Mono.zip(proxySessionSend, serverSessionSend).then();
        // Subscribe once to the relay. Stop waiting for new close signals when it ends,
        // but let a close already in progress finish as part of this subscription.
        return messages.publish(done -> Mono.when(propagateClose(proxySocketSession, session, done, reservation),
                propagateClose(session, proxySocketSession, done, reservation), done));
    }

    private Mono<Void> propagateClose(final WebSocketSession source, final WebSocketSession target, final Mono<Void> done, final Session reservation) {
        return source.closeStatus().takeUntilOther(done).filter(status -> target.isOpen())
                .map(WebSocketPlugin::adaptCloseStatus)
                .flatMap(status -> Objects.isNull(reservation) ? target.close(status) : reservation.propagateClose(target, status));
    }

    private WebSocketRuleHandle buildRuleHandle(final RuleData rule) {
        return WebSocketPluginDataHandler.CACHED_HANDLE.get().obtainHandle(CacheKeyUtils.INST.getKey(rule));
    }

    private URI buildWsRealPath(final ServerWebExchange exchange, final Upstream upstream, final ShenyuContext shenyuContext) {
        String protocol = upstream.getProtocol();
        if (!StringUtils.hasLength(protocol)) {
            protocol = "ws://";
        }
        return RequestUrlUtils.buildRequestUri(exchange, upstream.buildDomain(protocol));
    }

    /**
     * Describe the upstream url for logging without the query, fragment or user info,
     * which may carry credentials such as {@code ?token=...}.
     *
     * @param uri the upstream url
     * @return scheme, host, port and path of the url
     */
    static String toLogUrl(final URI uri) {
        StringBuilder builder = new StringBuilder();
        builder.append(uri.getScheme()).append("://").append(uri.getHost());
        if (uri.getPort() != -1) {
            builder.append(':').append(uri.getPort());
        }
        return builder.append(Objects.toString(uri.getRawPath(), "")).toString();
    }

    private List<String> buildWsProtocols(final HttpHeaders headers) {
        return headers.getOrEmpty(SEC_WEB_SOCKET_PROTOCOL).stream()
                .flatMap(header -> Arrays.stream(StringUtils.commaDelimitedListToStringArray(header)))
                .map(String::trim)
                .collect(Collectors.toList());
    }

    private HttpHeaders filterHeaders(final HttpHeaders headers) {
        HttpHeaders filtered = new HttpHeaders();
        headers.entrySet().stream()
                .filter(entry -> !entry.getKey().toLowerCase()
                        .startsWith("sec-websocket"))
                .forEach(header -> filtered.addAll(header.getKey(),
                        header.getValue()));
        filtered.remove(HttpHeaders.HOST);
        return filtered;
    }

    // see https://github.com/spring-cloud/spring-cloud-gateway/pull/2254
    static CloseStatus adaptCloseStatus(final CloseStatus closeStatus) {
        int code = closeStatus.getCode();
        if (code > 2999 && code < 5000) {
            return closeStatus;
        }
        switch (code) {
            case 1000:
            case 1001:
            case 1002:
            case 1003:
            case 1007:
            case 1008:
            case 1009:
            case 1010:
            case 1011:
            case SERVICE_RESTART_CLOSE_CODE:
            case TRY_AGAIN_LATER_CLOSE_CODE:
            case BAD_GATEWAY_CLOSE_CODE:
                return closeStatus;
            case 1004:
            // Should not be used in a close frame
            // RESERVED;
            case 1005:
            // Should not be used in a close frame
            // return CloseStatus.NO_STATUS_CODE;
            case 1006:
            // Should not be used in a close frame
            // return CloseStatus.NO_CLOSE_FRAME;
            case 1015:
            // Should not be used in a close frame
            // return CloseStatus.TLS_HANDSHAKE_FAILURE;
            default:
                return CloseStatus.PROTOCOL_ERROR;
        }
    }

    @Override
    public String named() {
        return PluginEnum.WEB_SOCKET.getName();
    }

    /**
     * plugin is execute.
     *
     * @return default false.
     */
    @Override
    public boolean skip(final ServerWebExchange exchange) {
        return skipExcept(exchange, RpcTypeEnum.WEB_SOCKET);
    }

    @Override
    protected Mono<Void> handleSelectorIfNull(final String pluginName, final ServerWebExchange exchange, final ShenyuPluginChain chain) {
        return WebFluxResultUtils.noSelectorResult(pluginName, exchange);
    }

    @Override
    protected Mono<Void> handleRuleIfNull(final String pluginName, final ServerWebExchange exchange, final ShenyuPluginChain chain) {
        return WebFluxResultUtils.noRuleResult(pluginName, exchange);
    }

    @Override
    public int getOrder() {
        return PluginEnum.WEB_SOCKET.getCode();
    }

    /**
     * Keeps an upstream's outstanding-request count paired with the proxied session.
     *
     * <p>Least active reserves when the session starts, because that algorithm does not reserve on selection.
     * Adaptive, P2C and shortest response already reserved on selection, so this wrapper only releases that
     * reservation: when the session ends, or when the handshake ends without a session. The count cannot be attached only to
     * the Mono the plugin returns, because that one completes as soon as the upgrade handshake is done while
     * the session keeps running.
     */
    private static final class InflightWebSocketHandler implements WebSocketHandler {

        private static final int IDLE = 0;

        private static final int SESSION_STARTED = 1;

        private static final int RELEASED = 2;

        private final WebSocketHandler delegate;

        private final Upstream upstream;

        private final boolean selectionAlreadyReserved;

        private final AtomicInteger reservation = new AtomicInteger(IDLE);

        InflightWebSocketHandler(final WebSocketHandler delegate, final Upstream upstream, final boolean selectionAlreadyReserved) {
            this.delegate = delegate;
            this.upstream = upstream;
            this.selectionAlreadyReserved = selectionAlreadyReserved;
        }

        @NonNull
        @Override
        public Mono<Void> handle(@NonNull final WebSocketSession session) {
            return Mono.defer(() -> {
                if (selectionAlreadyReserved) {
                    reservation.compareAndSet(IDLE, SESSION_STARTED);
                } else {
                    upstream.getInflight().incrementAndGet();
                }
                Mono<Void> proxied;
                try {
                    proxied = delegate.handle(session);
                } catch (RuntimeException e) {
                    // A failure before the session starts must not leave the upstream reserved forever.
                    releaseReservation();
                    throw e;
                }
                if (Objects.isNull(proxied)) {
                    releaseReservation();
                    return Mono.empty();
                }
                return proxied.doFinally(signalType -> releaseReservation());
            });
        }

        private void releaseSelectionIfSessionDidNotStart() {
            if (reservation.compareAndSet(IDLE, RELEASED)) {
                releaseInflight();
            }
        }

        private void releaseReservation() {
            if (!selectionAlreadyReserved) {
                upstream.getInflight().decrementAndGet();
                return;
            }
            int current;
            do {
                current = reservation.get();
                if (current == RELEASED) {
                    return;
                }
            } while (!reservation.compareAndSet(current, RELEASED));
            releaseInflight();
        }

        private void releaseInflight() {
            upstream.getInflight().updateAndGet(current -> current > 0 ? current - 1 : 0);
        }

        @NonNull
        @Override
        public List<String> getSubProtocols() {
            return delegate.getSubProtocols();
        }
    }
}
