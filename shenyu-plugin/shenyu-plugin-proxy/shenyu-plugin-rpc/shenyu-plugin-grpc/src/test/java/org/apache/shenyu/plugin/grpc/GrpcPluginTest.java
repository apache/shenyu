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

package org.apache.shenyu.plugin.grpc;

import com.google.protobuf.DynamicMessage;
import io.grpc.CallOptions;
import io.grpc.ClientCall;
import io.grpc.ManagedChannel;
import io.grpc.Metadata;
import io.grpc.MethodDescriptor;
import io.grpc.Server;
import io.grpc.ServerServiceDefinition;
import io.grpc.Status;
import io.grpc.netty.NettyChannelBuilder;
import io.grpc.netty.NettyServerBuilder;
import io.grpc.stub.ServerCallStreamObserver;
import io.grpc.stub.ServerCalls;
import io.grpc.stub.StreamObserver;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.grpc.cache.ApplicationConfigCache;
import org.apache.shenyu.plugin.grpc.cache.GrpcClientCache;
import org.apache.shenyu.plugin.grpc.cache.GrpcExtInfo;
import org.apache.shenyu.plugin.grpc.client.ShenyuGrpcClient;
import org.apache.shenyu.plugin.grpc.context.GrpcConstants;
import org.apache.shenyu.plugin.grpc.proto.ShenyuGrpcResponse;
import org.apache.shenyu.protocol.grpc.message.JsonMessage;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.Mockito;
import org.mockito.Spy;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.lang.reflect.Field;
import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * The Test Case For {@link GrpcPlugin}.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public class GrpcPluginTest {

    @Spy
    private GrpcPlugin grpcPlugin;

    @Mock
    private ShenyuPluginChain chain;

    @Mock
    private SelectorData selector;

    @BeforeEach
    public void setUp() {
        ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        SpringBeanUtils.getInstance().setApplicationContext(context);
        when(context.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());

        when(selector.getName()).thenReturn("/grpc");
        when(selector.getId()).thenReturn("grpcId");
    }

    @AfterEach
    public void tearDown() {
        GrpcClientCache.removeClient("grpcId");
    }

    @Test
    public void testDoExecute() throws ClassNotFoundException, NoSuchFieldException, IllegalAccessException {
        ServerWebExchange exchange = getServerWebExchange(new InetSocketAddress("127.0.0.1", 8090));
        executeRequest(exchange, "127.0.0.1", getMetaData(), MethodDescriptor.MethodType.SERVER_STREAMING);
    }

    @Test
    public void testCancellationPropagatesToOriginalClientResult()
            throws ClassNotFoundException, NoSuchFieldException, IllegalAccessException {
        ServerWebExchange exchange = getServerWebExchange();
        exchange.getAttributes().put(Constants.PARAM_TRANSFORM, "{message:1}");
        MetaData metaData = getMetaData();
        exchange.getAttributes().put(Constants.META_DATA, metaData);
        CompletableFuture<ShenyuGrpcResponse> result = new CompletableFuture<>();
        ShenyuGrpcClient mockClient = mock(ShenyuGrpcClient.class);
        when(mockClient.call(Mockito.any(), Mockito.any(), Mockito.any(), Mockito.any())).thenReturn(result);
        Class<?> grpcClientCacheClass = Class.forName("org.apache.shenyu.plugin.grpc.cache.GrpcClientCache");
        Field grpcClientCacheField = grpcClientCacheClass.getDeclaredField("CLIENT_CACHE");
        grpcClientCacheField.setAccessible(true);
        @SuppressWarnings("unchecked")
        Map<String, ShenyuGrpcClient> clientCacheMap = (Map<String, ShenyuGrpcClient>) grpcClientCacheField.get(grpcClientCacheClass);
        clientCacheMap.put("grpcId", mockClient);
        when(chain.execute(Mockito.any())).thenReturn(Mono.empty());
        RuleData data = mock(RuleData.class);

        reactor.core.Disposable subscription = grpcPlugin.doExecute(exchange, chain, selector, data).subscribe();
        subscription.dispose();

        assertTrue(result.isCancelled());
    }

    @Test
    public void testCancellationReachesRealTransport()
            throws ClassNotFoundException, NoSuchFieldException, IllegalAccessException {
        ServerWebExchange exchange = getServerWebExchange();
        exchange.getAttributes().put(Constants.PARAM_TRANSFORM, "{\"data\":[{\"message\":1}]}");
        exchange.getAttributes().put(Constants.META_DATA, getMetaData());
        RecordingCall call = new RecordingCall();
        ManagedChannel channel = mock(ManagedChannel.class);
        Mockito.doReturn(call).when(channel).newCall(Mockito.any(), Mockito.any());
        putClient(new ShenyuGrpcClient(channel));
        when(chain.execute(Mockito.any())).thenReturn(Mono.empty());
        RuleData data = mock(RuleData.class);

        Mono<Void> response = grpcPlugin.doExecute(exchange, chain, selector, data);
        Mockito.verifyNoInteractions(channel);

        StepVerifier.create(response).thenCancel().verify();

        assertEquals(1, call.cancellations.get());
    }

    @Test
    public void testCancellationLeavesConcurrentRpcOnLoopbackChannelRunning() throws Exception {
        MetaData streamingMetaData = getMetaData();
        streamingMetaData.setRpcExt("{\"timeout\":30000,\"methodType\":\"SERVER_STREAMING\"}");
        MetaData concurrentMetaData = getMetaData();
        concurrentMetaData.setId("grpc-concurrent");
        concurrentMetaData.setMethodName("concurrent");
        concurrentMetaData.setRpcExt(streamingMetaData.getRpcExt());
        CountDownLatch streamingStarted = new CountDownLatch(1);
        CountDownLatch upstreamCancelled = new CountDownLatch(1);
        CompletableFuture<StreamObserver<DynamicMessage>> concurrentResponse = new CompletableFuture<>();
        MethodDescriptor<DynamicMessage, DynamicMessage> streamingDescriptor = streamingMethod(streamingMetaData);
        ServerServiceDefinition service = ServerServiceDefinition.builder(streamingDescriptor.getServiceName())
                .addMethod(streamingDescriptor, ServerCalls.asyncServerStreamingCall((request, response) -> {
                    ((ServerCallStreamObserver<DynamicMessage>) response).setOnCancelHandler(upstreamCancelled::countDown);
                    response.onNext(JsonMessage.buildJsonMessage("{\"value\":\"partial\"}"));
                    streamingStarted.countDown();
                }))
                .addMethod(streamingMethod(concurrentMetaData), ServerCalls.asyncServerStreamingCall(
                        (request, response) -> concurrentResponse.complete(response)))
                .build();
        InetAddress loopback = InetAddress.getLoopbackAddress();
        Server server = NettyServerBuilder.forAddress(new InetSocketAddress(loopback, 0)).addService(service).build().start();
        try {
            ManagedChannel channel = NettyChannelBuilder.forAddress(new InetSocketAddress(loopback, server.getPort())).usePlaintext().build();
            try {
                putClient(new ShenyuGrpcClient(channel));
                when(chain.execute(Mockito.any())).thenReturn(Mono.empty());
                ServerWebExchange streamingExchange = streamingExchange(streamingMetaData);
                ServerWebExchange concurrentExchange = streamingExchange(concurrentMetaData);
                RuleData rule = mock(RuleData.class);

                CompletableFuture<Void> streaming = grpcPlugin.doExecute(streamingExchange, chain, selector, rule).toFuture();
                assertTrue(streamingStarted.await(5, TimeUnit.SECONDS));
                final CompletableFuture<Void> concurrent = grpcPlugin.doExecute(concurrentExchange, chain, selector, rule).toFuture();
                final StreamObserver<DynamicMessage> response = concurrentResponse.get(5, TimeUnit.SECONDS);
                assertTrue(streaming.cancel(false));
                assertTrue(upstreamCancelled.await(5, TimeUnit.SECONDS));
                assertFalse(streamingExchange.getAttributes().containsKey(Constants.RPC_RESULT));

                response.onNext(JsonMessage.buildJsonMessage("{\"value\":\"concurrent\"}"));
                response.onCompleted();
                concurrent.get(5, TimeUnit.SECONDS);
                assertEquals(List.of(Map.of("value", "concurrent")), concurrentExchange.getAttribute(Constants.RPC_RESULT));
                assertFalse(channel.isShutdown());
            } finally {
                channel.shutdownNow().awaitTermination(5, TimeUnit.SECONDS);
            }
        } finally {
            server.shutdownNow().awaitTermination(5, TimeUnit.SECONDS);
        }
    }

    private MethodDescriptor<DynamicMessage, DynamicMessage> streamingMethod(final MetaData metaData) {
        DynamicMessage message = JsonMessage.buildJsonMessage();
        return JsonMessage.createJsonMarshallerMethodDescriptor(metaData.getServiceName(), metaData.getMethodName(),
                MethodDescriptor.MethodType.SERVER_STREAMING, message, message);
    }

    private ServerWebExchange streamingExchange(final MetaData metaData) {
        ServerWebExchange exchange = getServerWebExchange();
        exchange.getAttributes().put(Constants.PARAM_TRANSFORM, "{\"data\":[{}]}");
        exchange.getAttributes().put(Constants.META_DATA, metaData);
        return exchange;
    }

    @Test
    public void testDoExecuteWithNullRemoteAddress()
            throws ClassNotFoundException, NoSuchFieldException, IllegalAccessException {
        ServerWebExchange exchange = getServerWebExchange();
        executeRequest(exchange, "", getMetaData(), MethodDescriptor.MethodType.SERVER_STREAMING);
    }

    @Test
    public void testDoExecuteWithNullRpcExt()
            throws ClassNotFoundException, NoSuchFieldException, IllegalAccessException {
        ServerWebExchange exchange = getServerWebExchange();
        MetaData metaData = getMetaData();
        metaData.setRpcExt(null);
        executeRequest(exchange, "", metaData, MethodDescriptor.MethodType.UNARY);
    }

    @Test
    public void testDoExecuteWithEmptyRpcExt()
            throws ClassNotFoundException, NoSuchFieldException, IllegalAccessException {
        ServerWebExchange exchange = getServerWebExchange();
        MetaData metaData = getMetaData();
        metaData.setRpcExt("");
        executeRequest(exchange, "", metaData, MethodDescriptor.MethodType.UNARY);
    }

    @Test
    public void testDoExecuteWithBlankRpcExt()
            throws ClassNotFoundException, NoSuchFieldException, IllegalAccessException {
        ServerWebExchange exchange = getServerWebExchange();
        MetaData metaData = getMetaData();
        metaData.setRpcExt(" ");
        executeRequest(exchange, "", metaData, MethodDescriptor.MethodType.UNARY);
    }

    @SuppressWarnings("unchecked")
    private void executeRequest(final ServerWebExchange exchange, final String expectedRemoteAddress,
                                final MetaData metaData, final MethodDescriptor.MethodType expectedMethodType)
            throws ClassNotFoundException, NoSuchFieldException, IllegalAccessException {
        exchange.getAttributes().put(Constants.PARAM_TRANSFORM, "{message:1}");
        exchange.getAttributes().put(Constants.META_DATA, metaData);

        Class<?> grpcClientCacheClass = Class.forName("org.apache.shenyu.plugin.grpc.cache.GrpcClientCache");
        Field clientCacheField = grpcClientCacheClass.getDeclaredField("CLIENT_CACHE");
        clientCacheField.setAccessible(true);
        Map<String, ShenyuGrpcClient> clientCacheMap = (Map<String, ShenyuGrpcClient>) clientCacheField.get(grpcClientCacheClass);
        ShenyuGrpcClient mockClient = mock(ShenyuGrpcClient.class);
        ShenyuGrpcResponse response = new ShenyuGrpcResponse();
        response.getResults().add("success");
        when(mockClient.call(Mockito.any(), Mockito.any(), Mockito.any(), Mockito.any()))
                .thenAnswer(invocation -> {
                    assertEquals(expectedMethodType, invocation.getArgument(3));
                    CallOptions callOptions = invocation.getArgument(1);
                    assertNotNull(callOptions);
                    assertNotNull(callOptions.getDeadline());
                    assertEquals("grpcId", callOptions.getOption(GrpcConstants.GRPC_SELECTOR_ID_OPTION));
                    assertEquals("ruleId", callOptions.getOption(GrpcConstants.GRPC_RULE_ID_OPTION));
                    assertEquals(expectedRemoteAddress, callOptions.getOption(GrpcConstants.GRPC_REMOTE_ADDRESS_OPTION));
                    return CompletableFuture.completedFuture(response);
                });
        clientCacheMap.put("grpcId", mockClient);

        when(chain.execute(Mockito.any())).thenReturn(Mono.empty());
        RuleData data = mock(RuleData.class);
        when(data.getId()).thenReturn("ruleId");
        StepVerifier.create(grpcPlugin.doExecute(exchange, chain, selector, data)).expectSubscription().verifyComplete();
    }

    @Test
    public void testDoExecuteReusesParsedRpcExt()
            throws ClassNotFoundException, NoSuchFieldException, IllegalAccessException {
        ServerWebExchange exchange1 = getServerWebExchange();
        MetaData metaData = getMetaData();
        executeRequest(exchange1, "", metaData, MethodDescriptor.MethodType.SERVER_STREAMING);

        GrpcExtInfo cached = ApplicationConfigCache.getInstance().obtainGrpcExtInfo(metaData);

        ServerWebExchange exchange2 = getServerWebExchange();
        executeRequest(exchange2, "", metaData, MethodDescriptor.MethodType.SERVER_STREAMING);

        GrpcExtInfo second = ApplicationConfigCache.getInstance().obtainGrpcExtInfo(metaData);
        assertSame(cached, second);
    }

    @Test
    public void testDoExecuteMetaDataError() {
        ServerWebExchange exchange = getServerWebExchange();
        exchange.getAttributes().put(Constants.META_DATA, getMetaData());
        RuleData data = mock(RuleData.class);
        StepVerifier.create(grpcPlugin.doExecute(exchange, chain, selector, data)).expectSubscription().verifyComplete();
    }

    @Test
    public void testDoExecuteParaIsBlankError() {
        ServerWebExchange exchange = getServerWebExchange();
        exchange.getAttributes().put(Constants.META_DATA, new MetaData());
        RuleData data = mock(RuleData.class);
        StepVerifier.create(grpcPlugin.doExecute(exchange, chain, selector, data)).expectSubscription().verifyComplete();
    }

    @Test
    public void testGetOrder() {
        final int result = grpcPlugin.getOrder();
        assertEquals(PluginEnum.GRPC.getCode(), result);
    }

    @Test
    public void testNamed() {
        final String result = grpcPlugin.named();
        assertEquals(PluginEnum.GRPC.getName(), result);
    }

    @Test
    public void testSkip() {
        final boolean result = grpcPlugin.skip(getServerWebExchange());
        assertFalse(result);
    }

    @SuppressWarnings("unchecked")
    private void putClient(final ShenyuGrpcClient client)
            throws ClassNotFoundException, NoSuchFieldException, IllegalAccessException {
        Class<?> grpcClientCacheClass = Class.forName("org.apache.shenyu.plugin.grpc.cache.GrpcClientCache");
        Field clientCacheField = grpcClientCacheClass.getDeclaredField("CLIENT_CACHE");
        clientCacheField.setAccessible(true);
        Map<String, ShenyuGrpcClient> clientCacheMap =
                (Map<String, ShenyuGrpcClient>) clientCacheField.get(grpcClientCacheClass);
        clientCacheMap.put("grpcId", client);
    }

    private MetaData getMetaData() {
        return MetaData.builder()
                .id("1332017977771636096")
                .appName("grpc")
                .contextPath("/grpc").path("/grpc/echo")
                .serviceName("echo.EchoService")
                .methodName("echo")
                .rpcType(RpcTypeEnum.GRPC.getName())
                .rpcExt("{\"timeout\":5000,\"methodType\":\"SERVER_STREAMING\"}")
                .parameterTypes("param")
                .enabled(true).build();
    }

    private ServerWebExchange getServerWebExchange() {
        return getServerWebExchange(null);
    }

    private ServerWebExchange getServerWebExchange(final InetSocketAddress remoteAddress) {
        MockServerHttpRequest.BaseBuilder<?> requestBuilder = MockServerHttpRequest.get("http://localhost/grpc/echo");
        if (Objects.nonNull(remoteAddress)) {
            requestBuilder.remoteAddress(remoteAddress);
        }
        ServerWebExchange exchange = MockServerWebExchange.from(requestBuilder.build());
        ShenyuContext shenyuContext = mock(ShenyuContext.class);
        when(shenyuContext.getRpcType()).thenReturn(RpcTypeEnum.GRPC.getName());
        exchange.getAttributes().put(Constants.CONTEXT, shenyuContext);
        return exchange;
    }

    private static final class RecordingCall extends ClientCall<DynamicMessage, DynamicMessage> {

        private final AtomicInteger cancellations = new AtomicInteger();

        private Listener<DynamicMessage> listener;

        @Override
        public void start(final Listener<DynamicMessage> responseListener, final Metadata headers) {
            this.listener = responseListener;
        }

        @Override
        public void request(final int numMessages) {
        }

        @Override
        public void cancel(final String message, final Throwable cause) {
            cancellations.incrementAndGet();
            listener.onClose(Status.CANCELLED.withDescription(message).withCause(cause), new Metadata());
        }

        @Override
        public void halfClose() {
        }

        @Override
        public void sendMessage(final DynamicMessage message) {
        }
    }
}
