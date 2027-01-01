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

package org.apache.shenyu.springboot.plugin.websocket;

import io.netty.channel.ChannelHandler;
import io.netty.channel.ChannelPipeline;
import io.netty.handler.timeout.IdleStateHandler;
import io.netty.handler.timeout.ReadTimeoutHandler;
import io.netty.handler.timeout.WriteTimeoutHandler;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.plugin.api.context.ShenyuContextDecorator;
import org.apache.shenyu.plugin.base.handler.DiscoveryUpstreamDataHandler;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.plugin.websocket.WebSocketPlugin;
import org.apache.shenyu.plugin.websocket.context.WebSocketShenyuContextDecorator;
import org.apache.shenyu.plugin.websocket.handler.WebSocketPluginDataHandler;
import org.apache.shenyu.plugin.websocket.handler.WebSocketSessionRetirement;
import org.apache.shenyu.plugin.websocket.handler.WebSocketUpstreamDataHandler;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.beans.factory.annotation.Qualifier;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.boot.convert.DurationStyle;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.web.reactive.socket.client.ReactorNettyWebSocketClient;
import org.springframework.web.reactive.socket.client.WebSocketClient;
import org.springframework.web.reactive.socket.server.WebSocketService;
import org.springframework.web.reactive.socket.server.support.HandshakeWebSocketService;
import reactor.netty.http.client.HttpClient;
import reactor.netty.http.client.WebsocketClientSpec;

import java.util.Objects;
import java.util.function.Supplier;

/**
 * The type Web socket plugin configuration.
 */
@Configuration
@ConditionalOnProperty(value = {"shenyu.plugins.websocket.enabled"}, havingValue = "true", matchIfMissing = true)
public class WebSocketPluginConfiguration {

    /**
     * Bind the gateway-local retirement limits when explicitly enabled.
     * @param grace initial grace period (e.g. 30s). A value without a unit is in milliseconds.
     * @param maxSessions capacity including handshakes
     * @return policy shared with the sync handlers
     */
    @Bean
    @ConditionalOnProperty(name = "shenyu.plugins.websocket.session-retirement.enabled", havingValue = "true")
    public WebSocketSessionRetirement webSocketSessionRetirement(
            @Value("${shenyu.plugins.websocket.session-retirement.grace:30s}") final String grace,
            @Value("${shenyu.plugins.websocket.session-retirement.max-sessions:1024}") final int maxSessions) {
        return new WebSocketSessionRetirement(DurationStyle.detectAndParse(grace), maxSessions);
    }

    /**
     * Websocket plugin data handler.
     *
     * @param retirement optional session registry
     * @return the plugin data handler
     */
    @Bean
    public PluginDataHandler websocketPluginDataHandler(final ObjectProvider<WebSocketSessionRetirement> retirement) {
        return new WebSocketPluginDataHandler(retirement.getIfAvailable());
    }

    /**
     * Web socket plugin web socket plugin.
     *
     * @param webSocketClient the web socket client
     * @param webSocketService the web socket service
     * @param retirement optional session registry
     * @return the web socket plugin
     */
    @Bean
    public WebSocketPlugin webSocketPlugin(final WebSocketClient webSocketClient, final WebSocketService webSocketService,
                                           final ObjectProvider<WebSocketSessionRetirement> retirement) {
        return new WebSocketPlugin(webSocketClient, webSocketService, retirement.getIfAvailable());
    }

    /**
     * Reactor netty web socket client.
     *
     * @param shenyuConfig the shenyu config
     * @param httpClient the default or application-supplied http client
     * @param websocketClient the dedicated WebSocket upstream client, when available
     * @return the reactor netty web socket client
     */
    @Bean
    public ReactorNettyWebSocketClient reactorNettyWebSocketClient(final ShenyuConfig shenyuConfig,
                                                                   final ObjectProvider<HttpClient> httpClient,
                                                                   @Qualifier("shenyuWebSocketHttpClient") final ObjectProvider<HttpClient> websocketClient) {
        Supplier<WebsocketClientSpec.Builder> builder = () -> WebsocketClientSpec.builder()
                .maxFramePayloadLength(shenyuConfig.getWebsocket().getMaxFramePayloadSize() * Constants.BYTES_PER_MB)
                .handlePing(shenyuConfig.getWebsocket().getEnableProxyPing());
        return new ReactorNettyWebSocketClient(
                webSocketHttpClient(websocketClient.getIfAvailable(() -> httpClient.getIfAvailable(HttpClient::create))), builder);
    }

    /**
     * Remove HTTP channel timeout handlers from the client used for WebSocket connections.
     *
     * <p>The HTTP client factory installs idle/read/write timeouts that are meant for short
     * request/response exchanges. A proxied WebSocket is long-lived, so those handlers must not tear it
     * down while keeping the client's SSL, proxy and connection-pool configuration.</p>
     *
     * @param httpClient the upstream http client
     * @return the http client to use for WebSocket connections
     */
    static HttpClient webSocketHttpClient(final HttpClient httpClient) {
        return httpClient.doOnConnected(connection -> {
            removeHandler(connection.channel().pipeline(), IdleStateHandler.class);
            removeHandler(connection.channel().pipeline(), ReadTimeoutHandler.class);
            removeHandler(connection.channel().pipeline(), WriteTimeoutHandler.class);
        });
    }

    /**
     * Remove a handler from the pipeline when it is present.
     *
     * @param pipeline    the channel pipeline
     * @param handlerType the handler type
     */
    static void removeHandler(final ChannelPipeline pipeline, final Class<? extends ChannelHandler> handlerType) {
        if (Objects.nonNull(pipeline.get(handlerType))) {
            pipeline.remove(handlerType);
        }
    }

    /**
     * Web socket service.
     *
     * @return the web socket service
     */
    @Bean
    public WebSocketService webSocketService() {
        return new HandshakeWebSocketService();
    }

    /**
     * websocket discovery upstream data handler.
     *
     * @param retirement optional session registry
     * @return the websocket upstream data handler
     */
    @Bean
    public DiscoveryUpstreamDataHandler webSocketUpstreamDataHandler(final ObjectProvider<WebSocketSessionRetirement> retirement) {
        return new WebSocketUpstreamDataHandler(retirement.getIfAvailable());
    }

    /**
     * Web socket shenyu context decorator.
     *
     * @return the shenyu context decorator
     */
    @Bean
    public ShenyuContextDecorator webSocketShenyuContextDecorator() {
        return new WebSocketShenyuContextDecorator();
    }
}
