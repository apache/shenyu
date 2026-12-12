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

package org.apache.shenyu.plugin.grpc.loadbalance;

import io.grpc.Attributes;
import io.grpc.ConnectivityState;
import io.grpc.ConnectivityStateInfo;
import io.grpc.EquivalentAddressGroup;
import io.grpc.LoadBalancer;
import io.grpc.ManagedChannel;
import io.grpc.Status;
import io.netty.channel.local.LocalAddress;
import jakarta.annotation.Nonnull;
import org.apache.shenyu.plugin.grpc.loadbalance.picker.EmptyPicker;
import org.apache.shenyu.plugin.grpc.loadbalance.picker.ShenyuPicker;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link ShenyuLoadBalancerProvider} and {@link AbstractLoadBalancer}.
 */
public final class ShenyuLoadBalancerProviderTest {

    @Test
    public void testProviderMetadata() {
        ShenyuLoadBalancerProvider provider = new ShenyuLoadBalancerProvider();

        assertTrue(provider.isAvailable());
        assertEquals(6, provider.getPriority());
        assertEquals(LoadBalancerStrategy.SHENYU.getStrategy(), provider.getPolicyName());
    }

    @Test
    public void testLoadBalancerLifecycleStateTransitionsResolutionErrorsAndShutdown() {
        RecordingHelper helper = new RecordingHelper();
        LoadBalancer lb = new ShenyuLoadBalancerProvider().newLoadBalancer(helper);

        EquivalentAddressGroup first = new EquivalentAddressGroup(
                new LocalAddress("addr-1"), SubChannels.createAttributes(10, "true", "127.0.0.1:8081"));
        EquivalentAddressGroup second = new EquivalentAddressGroup(
                new LocalAddress("addr-2"), SubChannels.createAttributes(20, "true", "127.0.0.1:8082"));
        Attributes lbAttrs = Attributes.newBuilder().set(GrpcAttributeUtils.APP_NAME, "grpc-demo").build();

        lb.handleResolvedAddresses(LoadBalancer.ResolvedAddresses.newBuilder()
                .setAddresses(List.of(first, second))
                .setAttributes(lbAttrs)
                .build());

        assertEquals(2, helper.subchannels.size());
        assertEquals(ConnectivityState.CONNECTING, helper.lastState);
        assertInstanceOf(EmptyPicker.class, helper.lastPicker);

        // Name resolution error before READY replaces picker with error EmptyPicker.
        lb.handleNameResolutionError(Status.UNAVAILABLE.withDescription("dns down"));
        assertEquals(ConnectivityState.TRANSIENT_FAILURE, helper.lastState);
        assertInstanceOf(EmptyPicker.class, helper.lastPicker);

        // Subchannel transitions to READY -> ShenyuPicker published.
        RecordingSubchannel ch1 = helper.subchannels.get(0);
        final RecordingSubchannel ch2 = helper.subchannels.get(1);
        ch1.emit(ConnectivityStateInfo.forNonError(ConnectivityState.READY));
        assertEquals(ConnectivityState.READY, helper.lastState);
        LoadBalancer.SubchannelPicker readyPicker = helper.lastPicker;
        assertInstanceOf(ShenyuPicker.class, readyPicker);

        // Name resolution error while READY keeps the ready picker.
        lb.handleNameResolutionError(Status.UNAVAILABLE.withDescription("transient"));
        assertEquals(ConnectivityState.TRANSIENT_FAILURE, helper.lastState);
        assertSame(readyPicker, helper.lastPicker);

        // TRANSIENT_FAILURE ignores CONNECTING/IDLE downgrades on ch2.
        ch2.emit(ConnectivityStateInfo.forTransientFailure(Status.UNAVAILABLE));
        int requestsBeforeIdle = ch2.connectionRequests;
        ch2.emit(ConnectivityStateInfo.forNonError(ConnectivityState.IDLE));
        assertEquals(requestsBeforeIdle + 1, ch2.connectionRequests);
        assertEquals(ConnectivityState.TRANSIENT_FAILURE, SubChannels.getStateInfo(ch2).getState());

        // Update first address weight and drop second address.
        EquivalentAddressGroup firstUpdated = new EquivalentAddressGroup(
                new LocalAddress("addr-1"), SubChannels.createAttributes(50, "true", "127.0.0.1:8081"));
        lb.handleResolvedAddresses(LoadBalancer.ResolvedAddresses.newBuilder()
                .setAddresses(List.of(firstUpdated))
                .setAttributes(lbAttrs)
                .build());
        assertEquals(50, SubChannels.getWeight(ch1));
        assertTrue(ch2.shutdownCalled);
        assertEquals(ConnectivityState.SHUTDOWN, SubChannels.getStateInfo(ch2).getState());

        // State updates from removed subchannel are ignored.
        ch2.emit(ConnectivityStateInfo.forNonError(ConnectivityState.READY));
        assertEquals(ConnectivityState.SHUTDOWN, SubChannels.getStateInfo(ch2).getState());

        lb.shutdown();
        assertTrue(ch1.shutdownCalled);
        assertEquals(ConnectivityState.SHUTDOWN, SubChannels.getStateInfo(ch1).getState());
    }

    private static final class RecordingHelper extends LoadBalancer.Helper {

        private final List<RecordingSubchannel> subchannels = new ArrayList<>();

        private ConnectivityState lastState;

        private LoadBalancer.SubchannelPicker lastPicker;

        @Override
        public ManagedChannel createOobChannel(final EquivalentAddressGroup eag, final String authority) {
            return null;
        }

        @Override
        public void updateBalancingState(@Nonnull final ConnectivityState newState,
                                         @Nonnull final LoadBalancer.SubchannelPicker newPicker) {
            this.lastState = newState;
            this.lastPicker = newPicker;
        }

        @Override
        public String getAuthority() {
            return "localhost";
        }

        @Override
        public LoadBalancer.Subchannel createSubchannel(final LoadBalancer.CreateSubchannelArgs args) {
            RecordingSubchannel subchannel = new RecordingSubchannel(args);
            subchannels.add(subchannel);
            return subchannel;
        }
    }

    private static final class RecordingSubchannel extends LoadBalancer.Subchannel {

        private final LoadBalancer.CreateSubchannelArgs args;

        private LoadBalancer.SubchannelStateListener listener;

        private int connectionRequests;

        private boolean shutdownCalled;

        private RecordingSubchannel(final LoadBalancer.CreateSubchannelArgs args) {
            this.args = args;
        }

        @Override
        public void start(final LoadBalancer.SubchannelStateListener stateListener) {
            this.listener = stateListener;
        }

        void emit(final ConnectivityStateInfo stateInfo) {
            if (Objects.nonNull(listener)) {
                listener.onSubchannelState(stateInfo);
            }
        }

        @Override
        public void shutdown() {
            this.shutdownCalled = true;
        }

        @Override
        public void requestConnection() {
            this.connectionRequests++;
        }

        @Override
        public Attributes getAttributes() {
            return args.getAttributes();
        }

        @Override
        public List<EquivalentAddressGroup> getAllAddresses() {
            return args.getAddresses();
        }
    }
}
