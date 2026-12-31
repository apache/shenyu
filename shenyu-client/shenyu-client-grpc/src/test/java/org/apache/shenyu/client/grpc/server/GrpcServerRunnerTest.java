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

package org.apache.shenyu.client.grpc.server;

import com.google.protobuf.Mixin;
import io.grpc.CallOptions;
import io.grpc.ManagedChannel;
import io.grpc.ManagedChannelBuilder;
import io.grpc.MethodDescriptor;
import io.grpc.ServerBuilder;
import io.grpc.ServerServiceDefinition;
import io.grpc.protobuf.ProtoUtils;
import io.grpc.stub.ClientCalls;
import io.grpc.stub.ServerCalls;
import org.apache.shenyu.client.grpc.GrpcClientEventListener;
import org.junit.jupiter.api.Test;
import org.springframework.context.SmartLifecycle;
import org.springframework.context.event.ContextRefreshedEvent;
import org.springframework.context.support.GenericApplicationContext;

import java.net.ServerSocket;
import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

public class GrpcServerRunnerTest {

    private static final MethodDescriptor<Mixin, Mixin> SAY_HELLO = MethodDescriptor.<Mixin, Mixin>newBuilder()
            .setType(MethodDescriptor.MethodType.UNARY)
            .setFullMethodName("demo.Greeter/SayHello")
            .setRequestMarshaller(ProtoUtils.marshaller(Mixin.getDefaultInstance()))
            .setResponseMarshaller(ProtoUtils.marshaller(Mixin.getDefaultInstance()))
            .build();

    private final ContextRefreshedEvent testEvent = mock(ContextRefreshedEvent.class);

    private final GrpcClientEventListener testGrpcClientEventListener = mock(GrpcClientEventListener.class);

    @Test
    public void testOnApplicationEvent() {
        GrpcServerBuilder testGrpcServerBuilder = () -> ServerBuilder.forPort(8088);

        GrpcServerRunner testGrpcServerRunner = new GrpcServerRunner(testGrpcServerBuilder, testGrpcClientEventListener);

        testGrpcServerRunner.onApplicationEvent(testEvent);
    }

    @Test
    public void testServerHasTheServicesWhenAChildContextIsRefreshedFirst() throws Exception {
        final int port;
        try (ServerSocket socket = new ServerSocket(0)) {
            port = socket.getLocalPort();
        }
        List<ServerServiceDefinition> services = new ArrayList<>();
        when(testGrpcClientEventListener.getServiceDefinitions()).thenReturn(services);
        try (GenericApplicationContext application = new GenericApplicationContext(); GenericApplicationContext child = new GenericApplicationContext()) {
            child.setParent(application);
            // the services of the application context are collected right before the server is started
            application.addApplicationListener(event -> {
                if (event instanceof ContextRefreshedEvent refreshed && refreshed.getApplicationContext() == application) {
                    services.add(echoService());
                }
            });
            application.registerBean(GrpcServerRunner.class, () -> new GrpcServerRunner(() -> ServerBuilder.forPort(port), testGrpcClientEventListener));
            // the context of a separate management port is refreshed before the application context publishes its own event
            application.registerBean(ChildContextLifecycle.class, () -> new ChildContextLifecycle(child));

            application.refresh();

            assertTrue(child.isActive());
            ManagedChannel channel = ManagedChannelBuilder.forAddress("127.0.0.1", port).usePlaintext().build();
            try {
                Mixin request = Mixin.newBuilder().setName("shenyu").build();
                assertEquals(request, ClientCalls.blockingUnaryCall(channel, SAY_HELLO, CallOptions.DEFAULT, request));
            } finally {
                channel.shutdownNow();
            }
        }
    }

    private static ServerServiceDefinition echoService() {
        return ServerServiceDefinition.builder("demo.Greeter").addMethod(SAY_HELLO, ServerCalls.asyncUnaryCall((request, observer) -> {
            observer.onNext(request);
            observer.onCompleted();
        })).build();
    }

    private record ChildContextLifecycle(GenericApplicationContext child) implements SmartLifecycle {

        @Override
        public void start() {
            child.refresh();
        }

        @Override
        public void stop() {
            child.close();
        }

        @Override
        public boolean isRunning() {
            return child.isActive();
        }
    }
}
