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

package org.apache.shenyu.plugin.grpc.intercept;

import io.grpc.CallOptions;
import io.grpc.Channel;
import io.grpc.ClientCall;
import io.grpc.Context;
import io.grpc.Metadata;
import io.grpc.MethodDescriptor;
import org.apache.shenyu.plugin.grpc.GrpcPlugin;
import org.junit.jupiter.api.Test;

import java.util.HashMap;
import java.util.Map;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link ContextClientInterceptor}.
 */
public final class ContextClientInterceptorTest {

    @Test
    @SuppressWarnings("unchecked")
    public void testStartCopiesRpcContextMapIntoGrpcMetadataHeaders() {
        MethodDescriptor<String, String> method = mock(MethodDescriptor.class);
        Channel channel = mock(Channel.class);
        ClientCall<String, String> delegateCall = mock(ClientCall.class);
        when(channel.newCall(method, CallOptions.DEFAULT)).thenReturn(delegateCall);

        ContextClientInterceptor interceptor = new ContextClientInterceptor();
        ClientCall<String, String> intercepted = interceptor.interceptCall(method, CallOptions.DEFAULT, channel);
        ClientCall.Listener<String> listener = mock(ClientCall.Listener.class);
        Metadata headers = new Metadata();

        Context rpcContext = Context.current().withValue(
                GrpcPlugin.RPC_CONTEXT_KEY, Map.of("x-trace-id", "trace-123", "x-tenant", "tenant-a"));
        Context previous = rpcContext.attach();
        try {
            intercepted.start(listener, headers);
        } finally {
            rpcContext.detach(previous);
        }

        verify(delegateCall).start(listener, headers);
        assertEquals("trace-123", headers.get(Metadata.Key.of("x-trace-id", Metadata.ASCII_STRING_MARSHALLER)));
        assertEquals("tenant-a", headers.get(Metadata.Key.of("x-tenant", Metadata.ASCII_STRING_MARSHALLER)));
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testStartLeavesOutNullValuesOfTheRpcContext() {
        MethodDescriptor<String, String> method = mock(MethodDescriptor.class);
        Channel channel = mock(Channel.class);
        ClientCall<String, String> delegateCall = mock(ClientCall.class);
        when(channel.newCall(method, CallOptions.DEFAULT)).thenReturn(delegateCall);
        ClientCall<String, String> intercepted = new ContextClientInterceptor()
                .interceptCall(method, CallOptions.DEFAULT, channel);
        ClientCall.Listener<String> listener = mock(ClientCall.Listener.class);
        Metadata headers = new Metadata();
        Map<String, String> values = new HashMap<>();
        values.put("x-trace-id", null);
        values.put("x-tenant", "tenant-a");

        Context.current().withValue(GrpcPlugin.RPC_CONTEXT_KEY, values).run(() -> intercepted.start(listener, headers));

        verify(delegateCall).start(listener, headers);
        assertEquals(Set.of("x-tenant"), headers.keys());
        assertEquals("tenant-a", headers.get(Metadata.Key.of("x-tenant", Metadata.ASCII_STRING_MARSHALLER)));
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testStartWithoutRpcContextLeavesHeadersUnchanged() {
        MethodDescriptor<String, String> method = mock(MethodDescriptor.class);
        Channel channel = mock(Channel.class);
        ClientCall<String, String> delegateCall = mock(ClientCall.class);
        when(channel.newCall(method, CallOptions.DEFAULT)).thenReturn(delegateCall);

        ClientCall<String, String> intercepted = new ContextClientInterceptor()
                .interceptCall(method, CallOptions.DEFAULT, channel);
        ClientCall.Listener<String> listener = mock(ClientCall.Listener.class);
        Metadata headers = new Metadata();

        intercepted.start(listener, headers);

        verify(delegateCall).start(listener, headers);
        assertTrue(headers.keys().isEmpty());
    }
}
