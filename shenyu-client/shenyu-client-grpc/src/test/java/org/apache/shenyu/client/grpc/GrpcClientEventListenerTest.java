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

package org.apache.shenyu.client.grpc;

import com.google.protobuf.DynamicMessage;
import com.google.protobuf.Mixin;
import io.grpc.BindableService;
import io.grpc.CallOptions;
import io.grpc.ManagedChannel;
import io.grpc.ManagedChannelBuilder;
import io.grpc.MethodDescriptor;
import io.grpc.Server;
import io.grpc.ServerBuilder;
import io.grpc.ServerServiceDefinition;
import io.grpc.protobuf.ProtoUtils;
import io.grpc.stub.ClientCalls;
import io.grpc.stub.ServerCalls;
import io.grpc.stub.StreamObserver;
import org.apache.shenyu.client.core.constant.ShenyuClientConstants;
import org.apache.shenyu.client.core.disruptor.ShenyuClientRegisterEventPublisher;
import org.apache.shenyu.client.grpc.common.annotation.ShenyuGrpcClient;
import org.apache.shenyu.client.grpc.common.dto.GrpcExt;
import org.apache.shenyu.client.grpc.json.JsonServerServiceInterceptor;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.protocol.grpc.message.JsonMessage;
import org.apache.shenyu.register.client.api.ShenyuClientRegisterRepository;
import org.apache.shenyu.register.common.config.ShenyuClientConfig;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedStatic;

import java.util.Map;
import java.util.Properties;
import java.util.function.Function;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.Mockito.atLeastOnce;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.verify;

/**
 * Test cases for {@link GrpcClientEventListener}.
 */
public final class GrpcClientEventListenerTest {

    @Test
    void testMethodsAreRegisteredWithTheNamesOfTheProtoFile() {
        Map<String, MetaDataRegisterDTO> metaData = register().metaData();

        assertEquals(Map.of("/demo/hello", "SayHello", "/demo/greet", "greet", "/demo/list", "list_all_items", "/demo/import", "Import", "/demo/other", "notAnRpc"),
                metaData.values().stream().collect(Collectors.toMap(MetaDataRegisterDTO::getPath, MetaDataRegisterDTO::getMethodName)));
        assertEquals(MethodDescriptor.MethodType.UNARY, GsonUtils.getInstance().fromJson(metaData.get("/demo/hello").getRpcExt(), GrpcExt.class).getMethodType());
    }

    @Test
    void testRpcNamesComeFromTheServiceOfTheBean() throws Exception {
        // the JSON methods of all services of the JVM are kept in a static map, also those of an earlier version of the service
        JsonServerServiceInterceptor.useJsonMessages(ServerServiceDefinition.builder(GreeterGrpc.SERVICE_NAME)
                .addMethod(GreeterGrpc.method("sayHello"), ServerCalls.asyncUnaryCall((request, observer) -> observer.onCompleted())).build());

        assertEquals("SayHello", register().metaData().get("/demo/hello").getMethodName());
    }

    @Test
    void testRegisteredMethodsCanBeCalledThroughTheJsonService() throws Exception {
        Registration registration = register();
        ServerBuilder<?> builder = ServerBuilder.forPort(0);
        registration.listener().getServiceDefinitions().forEach(builder::addService);
        Server server = builder.build().start();
        ManagedChannel channel = ManagedChannelBuilder.forAddress("127.0.0.1", server.getPort()).usePlaintext().build();
        try {
            assertEquals("hello", call(channel, registration.metaData().get("/demo/hello")));
            assertEquals("greet", call(channel, registration.metaData().get("/demo/greet")));
            assertEquals("list", call(channel, registration.metaData().get("/demo/list")));
            assertEquals("import", call(channel, registration.metaData().get("/demo/import")));
        } finally {
            channel.shutdownNow();
            server.shutdownNow();
        }
    }

    private String call(final ManagedChannel channel, final MetaDataRegisterDTO metaData) {
        DynamicMessage request = JsonMessage.buildJsonMessage("{\"name\":\"shenyu\"}");
        MethodDescriptor<DynamicMessage, DynamicMessage> method = JsonMessage.createJsonMarshallerMethodDescriptor(metaData.getServiceName(),
                metaData.getMethodName(), MethodDescriptor.MethodType.UNARY, request, JsonMessage.buildJsonMessage());
        DynamicMessage response = ClientCalls.blockingUnaryCall(channel, method, CallOptions.DEFAULT, request);
        return String.valueOf(GsonUtils.getInstance().toObjectMap(JsonMessage.getDataFromDynamicMessage(response)).get("root"));
    }

    private Registration register() {
        Properties properties = new Properties();
        properties.setProperty(ShenyuClientConstants.CONTEXT_PATH, "/demo");
        properties.setProperty(ShenyuClientConstants.IP_PORT, "127.0.0.1:8080");
        properties.setProperty(ShenyuClientConstants.PORT, "8080");
        ShenyuClientConfig.ClientPropertiesConfig clientProperties = new ShenyuClientConfig.ClientPropertiesConfig();
        clientProperties.setProps(properties);
        ShenyuClientConfig config = new ShenyuClientConfig();
        config.setClient(Map.of("grpc", clientProperties));
        ShenyuClientRegisterEventPublisher publisher = mock(ShenyuClientRegisterEventPublisher.class);
        try (MockedStatic<ShenyuClientRegisterEventPublisher> publishers = mockStatic(ShenyuClientRegisterEventPublisher.class)) {
            publishers.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(publisher);
            GrpcClientEventListener listener = new GrpcClientEventListener(config, mock(ShenyuClientRegisterRepository.class));
            listener.handle("greeter", new GreeterService());
            ArgumentCaptor<MetaDataRegisterDTO> published = ArgumentCaptor.forClass(MetaDataRegisterDTO.class);
            verify(publisher, atLeastOnce()).publishEvent(published.capture());
            return new Registration(listener, published.getAllValues().stream().collect(Collectors.toMap(MetaDataRegisterDTO::getPath, Function.identity())));
        }
    }

    private record Registration(GrpcClientEventListener listener, Map<String, MetaDataRegisterDTO> metaData) {
    }

    /**
     * Has the shape of the class that the gRPC generator writes for a service.
     */
    public static final class GreeterGrpc {

        public static final String SERVICE_NAME = "demo.Greeter";

        private static MethodDescriptor<Mixin, Mixin> method(final String rpcName) {
            return MethodDescriptor.<Mixin, Mixin>newBuilder().setType(MethodDescriptor.MethodType.UNARY)
                    .setFullMethodName(MethodDescriptor.generateFullMethodName(SERVICE_NAME, rpcName))
                    .setRequestMarshaller(ProtoUtils.marshaller(Mixin.getDefaultInstance()))
                    .setResponseMarshaller(ProtoUtils.marshaller(Mixin.getDefaultInstance()))
                    .build();
        }

        public abstract static class GreeterImplBase implements BindableService {

            /**
             * rpc SayHello.
             *
             * @param request the request
             * @param observer the observer
             */
            public abstract void sayHello(Mixin request, StreamObserver<Mixin> observer);

            /**
             * rpc greet.
             *
             * @param request the request
             * @param observer the observer
             */
            public abstract void greet(Mixin request, StreamObserver<Mixin> observer);

            /**
             * rpc list_all_items.
             *
             * @param request the request
             * @param observer the observer
             */
            public abstract void listAllItems(Mixin request, StreamObserver<Mixin> observer);

            // CHECKSTYLE:OFF
            /**
             * rpc Import, the generator appends an underscore to a Java keyword.
             *
             * @param request the request
             * @param observer the observer
             */
            public abstract void import_(Mixin request, StreamObserver<Mixin> observer);
            // CHECKSTYLE:ON

            @Override
            public final ServerServiceDefinition bindService() {
                return ServerServiceDefinition.builder(SERVICE_NAME)
                        .addMethod(method("SayHello"), ServerCalls.asyncUnaryCall(this::sayHello))
                        .addMethod(method("greet"), ServerCalls.asyncUnaryCall(this::greet))
                        .addMethod(method("list_all_items"), ServerCalls.asyncUnaryCall(this::listAllItems))
                        .addMethod(method("Import"), ServerCalls.asyncUnaryCall(this::import_))
                        .build();
            }
        }
    }

    private static final class GreeterService extends GreeterGrpc.GreeterImplBase {

        @Override
        @ShenyuGrpcClient(path = "/hello")
        public void sayHello(final Mixin request, final StreamObserver<Mixin> observer) {
            reply(observer, "hello");
        }

        @Override
        @ShenyuGrpcClient(path = "/greet")
        public void greet(final Mixin request, final StreamObserver<Mixin> observer) {
            reply(observer, "greet");
        }

        @Override
        @ShenyuGrpcClient(path = "/list")
        public void listAllItems(final Mixin request, final StreamObserver<Mixin> observer) {
            reply(observer, "list");
        }

        // CHECKSTYLE:OFF
        @Override
        @ShenyuGrpcClient(path = "/import")
        public void import_(final Mixin request, final StreamObserver<Mixin> observer) {
            reply(observer, "import");
        }
        // CHECKSTYLE:ON

        @ShenyuGrpcClient(path = "/other")
        public void notAnRpc() {
        }

        private void reply(final StreamObserver<Mixin> observer, final String value) {
            observer.onNext(Mixin.newBuilder().setRoot(value).build());
            observer.onCompleted();
        }
    }
}
