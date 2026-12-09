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
import io.grpc.Channel;
import io.grpc.MethodDescriptor;
import io.grpc.stub.StreamObserver;
import org.apache.shenyu.plugin.grpc.loadbalance.GrpcAttributeUtils;
import org.apache.shenyu.plugin.grpc.proto.ShenyuGrpcCallRequest;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.mockito.Mockito.mock;

/**
 * Test cases for {@link GrpcExtInfo}, {@link ShenyuGrpcCallRequest} and {@link GrpcAttributeUtils}.
 */
public final class GrpcExtInfoTest {

    @Test
    public void testDefaultsSettersEqualsAndHashCode() {
        GrpcExtInfo defaults = new GrpcExtInfo();
        assertEquals(Integer.valueOf(5000), defaults.getTimeout());
        assertEquals(MethodDescriptor.MethodType.UNARY, defaults.getMethodType());

        GrpcExtInfo configured = new GrpcExtInfo(3000, MethodDescriptor.MethodType.SERVER_STREAMING);
        assertEquals(Integer.valueOf(3000), configured.getTimeout());
        assertEquals(MethodDescriptor.MethodType.SERVER_STREAMING, configured.getMethodType());

        defaults.setTimeout(3000);
        defaults.setMethodType(MethodDescriptor.MethodType.SERVER_STREAMING);
        assertEquals(defaults, defaults);
        assertEquals(defaults, configured);
        assertEquals(defaults.hashCode(), configured.hashCode());
        assertNotEquals(defaults, null);
        assertNotEquals(defaults, "ext");

        defaults.setMethodType(MethodDescriptor.MethodType.BIDI_STREAMING);
        assertNotEquals(defaults, configured);
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testShenyuGrpcCallRequestAndAttributeKey() {
        assertEquals("appName", GrpcAttributeUtils.APP_NAME.toString());

        Channel channel = mock(Channel.class);
        List<DynamicMessage> requests = List.of(mock(DynamicMessage.class));
        MethodDescriptor<DynamicMessage, DynamicMessage> descriptor = mock(MethodDescriptor.class);
        StreamObserver<DynamicMessage> observer = mock(StreamObserver.class);

        ShenyuGrpcCallRequest callRequest = new ShenyuGrpcCallRequest();
        callRequest.setChannel(channel);
        callRequest.setCallOptions(CallOptions.DEFAULT);
        callRequest.setRequests(requests);
        callRequest.setMethodDescriptor(descriptor);
        callRequest.setResponseObserver(observer);

        assertSame(channel, callRequest.getChannel());
        assertSame(CallOptions.DEFAULT, callRequest.getCallOptions());
        assertSame(requests, callRequest.getRequests());
        assertSame(descriptor, callRequest.getMethodDescriptor());
        assertSame(observer, callRequest.getResponseObserver());
    }
}
