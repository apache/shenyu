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

package org.apache.shenyu.plugin.grpc.cache;

import com.google.protobuf.DynamicMessage;
import io.grpc.CallOptions;
import io.grpc.ManagedChannel;
import io.grpc.MethodDescriptor;
import io.grpc.Server;
import io.grpc.ServerServiceDefinition;
import io.grpc.Status;
import io.grpc.netty.NettyChannelBuilder;
import io.grpc.netty.NettyServerBuilder;
import io.grpc.stub.ServerCalls;
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.base.lifecycle.ResourceRetirementSource.References;
import org.apache.shenyu.plugin.grpc.client.ShenyuGrpcClient;
import org.apache.shenyu.protocol.grpc.message.JsonMessage;
import org.junit.jupiter.api.Test;

import java.net.InetSocketAddress;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;
import java.util.function.Function;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Tests for gRPC client generation retirement.
 */
class GrpcClientRegistryTest {

    private static final String SELECTOR = "orders";

    private static final Duration GRACE = Duration.ofSeconds(30);

    private final AtomicLong clock = new AtomicLong();

    private final ShenyuGrpcClient first = mock(ShenyuGrpcClient.class);

    private final ShenyuGrpcClient second = mock(ShenyuGrpcClient.class);

    @SuppressWarnings("unchecked")
    private final Function<String, ShenyuGrpcClient> factory = mock(Function.class);

    private final GrpcClientRegistry registry = new GrpcClientRegistry(new ConcurrentHashMap<>(), factory, clock::get, GRACE, 1);

    @Test
    void testDuplicateDiscoveryKeepsCurrentGeneration() {
        when(factory.apply(SELECTOR)).thenReturn(first);

        registry.init(SELECTOR);
        registry.init(SELECTOR);

        assertSame(first, registry.get(SELECTOR));
        verify(factory).apply(SELECTOR);
        verify(first, never()).close();
    }

    @Test
    void testCapDefersCreationUntilOldChannelTerminates() {
        when(factory.apply(SELECTOR)).thenReturn(first, second);
        registry.init(SELECTOR);
        registry.remove(SELECTOR);
        registry.init(SELECTOR);

        assertNull(registry.get(SELECTOR));
        verify(factory).apply(SELECTOR);
        var retirement = inOrder(first);
        retirement.verify(first).stopAdmission();
        retirement.verify(first).close();

        clock.set(GRACE.toNanos() - 1);
        registry.reap();
        verify(first, never()).forceShutdown();

        clock.set(GRACE.toNanos());
        registry.reap();
        verify(first).forceShutdown();
        assertNull(registry.get(SELECTOR));
        verify(factory).apply(SELECTOR);

        when(first.isTerminated()).thenReturn(true);
        registry.reap();
        assertSame(second, registry.get(SELECTOR));
        verify(factory, times(2)).apply(SELECTOR);
        verify(second, never()).forceShutdown();
    }

    @Test
    void testFailedDeferredCreationRetriesOnNextReap() {
        when(factory.apply(SELECTOR)).thenReturn(first)
                .thenThrow(new IllegalStateException("client creation failed")).thenReturn(second);
        registry.init(SELECTOR);
        registry.remove(SELECTOR);
        registry.init(SELECTOR);
        verify(factory).apply(SELECTOR);

        when(first.isTerminated()).thenReturn(true);
        registry.reap();
        assertNull(registry.get(SELECTOR));

        registry.reap();
        assertSame(second, registry.get(SELECTOR));
        verify(factory, times(3)).apply(SELECTOR);
    }

    @Test
    void testLoweredRetirementLimitAppliesToNewAdmissions() {
        ShenyuGrpcClient replacement = mock(ShenyuGrpcClient.class);
        when(factory.apply(SELECTOR)).thenReturn(first, second, replacement);
        registry.configure(GRACE.toNanos(), 2);
        registry.init(SELECTOR);
        registry.remove(SELECTOR);
        registry.init(SELECTOR);
        registry.remove(SELECTOR);

        registry.configure(GRACE.toNanos(), 1);
        registry.init(SELECTOR);
        assertNull(registry.get(SELECTOR));
        verify(factory, times(2)).apply(SELECTOR);

        when(first.isTerminated()).thenReturn(true);
        registry.reap();
        assertNull(registry.get(SELECTOR));
        verify(factory, times(2)).apply(SELECTOR);

        when(second.isTerminated()).thenReturn(true);
        registry.reap();
        assertSame(replacement, registry.get(SELECTOR));
        verify(factory, times(3)).apply(SELECTOR);
    }

    @Test
    void testDeleteDiscardsDeferredGeneration() {
        when(factory.apply(SELECTOR)).thenReturn(first, second);
        registry.init(SELECTOR);
        registry.remove(SELECTOR);
        registry.init(SELECTOR);
        registry.remove(SELECTOR);

        when(first.isTerminated()).thenReturn(true);
        clock.set(GRACE.toNanos());
        registry.reap();

        verify(factory).apply(SELECTOR);
        verify(first, never()).forceShutdown();
        assertNull(registry.get(SELECTOR));
    }

    @Test
    void testDisableRetiresAndReenableRestoresRequestedSelector() {
        when(factory.apply(SELECTOR)).thenReturn(first, second);
        registry.init(SELECTOR);
        registry.setEnabled(false);
        when(first.isTerminated()).thenReturn(true);
        registry.reap();

        assertNull(registry.get(SELECTOR));
        verify(first).stopAdmission();
        verify(first).close();
        verify(factory).apply(SELECTOR);

        registry.setEnabled(true);
        assertSame(second, registry.get(SELECTOR));
    }

    @Test
    void testShutdownFailureRetriesAndAllowsBoundedRecovery() {
        ShenyuGrpcClient third = mock(ShenyuGrpcClient.class);
        when(factory.apply(SELECTOR)).thenReturn(first, second, third);
        doThrow(new IllegalStateException("shutdown failed")).when(first).forceShutdown();
        registry.init(SELECTOR);
        registry.remove(SELECTOR);
        registry.init(SELECTOR);

        clock.set(GRACE.toNanos());
        registry.reap();
        registry.reap();
        registry.reap();
        registry.reap();

        verify(first, times(3)).forceShutdown();
        assertSame(second, registry.get(SELECTOR));

        registry.remove(SELECTOR);
        registry.init(SELECTOR);
        clock.addAndGet(GRACE.toNanos());
        registry.reap();
        registry.reap();
        registry.reap();
        registry.reap();

        assertNull(registry.get(SELECTOR));
        verify(factory, times(2)).apply(SELECTOR);
        verify(first, times(3)).forceShutdown();

        when(first.isTerminated()).thenReturn(true);
        registry.reap();
        verify(factory, times(3)).apply(SELECTOR);
        assertSame(third, registry.get(SELECTOR));
    }

    private Map<?, ?> observed(final GrpcRetirement source) {
        return (Map<?, ?>) ((List<?>) source.snapshot(() -> false).get("generations")).get(0);
    }

    @Test
    void testExpiryForceClosesAnEstablishedRpc() throws Exception {
        final String serviceName = "test.RetirementRegistry";
        final String methodName = "hold";
        DynamicMessage message = JsonMessage.buildJsonMessage();
        MethodDescriptor<DynamicMessage, DynamicMessage> method = JsonMessage.createJsonMarshallerMethodDescriptor(
                serviceName, methodName, MethodDescriptor.MethodType.UNARY, message, message);
        CompletableFuture<Void> started = new CompletableFuture<>();
        ServerServiceDefinition service = ServerServiceDefinition.builder(method.getServiceName())
                .addMethod(method, ServerCalls.asyncUnaryCall((request, observer) -> started.complete(null))).build();
        Server server = NettyServerBuilder.forAddress(new InetSocketAddress("127.0.0.1", 0)).addService(service).build().start();
        try {
            ManagedChannel channel = NettyChannelBuilder.forAddress(new InetSocketAddress("127.0.0.1", server.getPort())).usePlaintext().build();
            try {
                ShenyuGrpcClient client = new ShenyuGrpcClient(channel);
                References references = mock(References.class);
                when(references.selectorRef("tenant", "grpc", SELECTOR)).thenReturn("ref");
                GrpcRetirement source = new GrpcRetirement(references, clock::get);
                source.bind(mock(ShenyuPlugin.class));
                when(factory.apply(SELECTOR)).thenReturn(client);
                registry.init(SELECTOR, source.capture(SELECTOR, "tenant", null));
                MetaData metadata = MetaData.builder().serviceName(serviceName).methodName(methodName).build();
                CallOptions options = CallOptions.DEFAULT.withDeadlineAfter(20, TimeUnit.SECONDS);
                final var call = client.call(metadata, options, null, MethodDescriptor.MethodType.UNARY);
                started.get(5, TimeUnit.SECONDS);
                registry.remove(SELECTOR);
                assertEquals(1, client.activeCalls());
                assertEquals(1, observed(source).get("activeCalls"));
                assertEquals("RETIRING", observed(source).get("state"));

                clock.set(GRACE.toNanos());
                registry.reap();

                ExecutionException failure = assertThrows(ExecutionException.class, () -> call.get(5, TimeUnit.SECONDS));
                assertEquals(Status.Code.UNAVAILABLE, Status.fromThrowable(failure).getCode());
                assertEquals(0, client.activeCalls());
                assertTrue(channel.awaitTermination(5, TimeUnit.SECONDS));
                registry.reap();
                assertEquals("TERMINATED", observed(source).get("state"));
                assertEquals(1, observed(source).get("forceAttempts"));
                assertEquals(0, observed(source).get("activeCalls"));
            } finally {
                channel.shutdownNow();
            }
        } finally {
            server.shutdownNow();
            server.awaitTermination(5, TimeUnit.SECONDS);
        }
    }
}
