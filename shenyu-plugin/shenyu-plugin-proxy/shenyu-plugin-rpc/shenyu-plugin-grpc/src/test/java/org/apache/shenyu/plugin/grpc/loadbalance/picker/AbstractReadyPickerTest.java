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

package org.apache.shenyu.plugin.grpc.loadbalance.picker;

import io.grpc.Attributes;
import io.grpc.ConnectivityState;
import io.grpc.ConnectivityStateInfo;
import io.grpc.EquivalentAddressGroup;
import io.grpc.LoadBalancer;
import io.grpc.Status;
import io.netty.channel.local.LocalAddress;
import org.apache.shenyu.plugin.grpc.loadbalance.SubChannelCopy;
import org.apache.shenyu.plugin.grpc.loadbalance.SubChannels;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.NoSuchElementException;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link AbstractReadyPicker}.
 */
public final class AbstractReadyPickerTest {

    @Test
    public void testFiltersReadyAndEnabledSubchannelsAndPicksResult() {
        LoadBalancer.Subchannel readyEnabled = subchannel("addr-1", 10, "true", "127.0.0.1:8081",
                ConnectivityStateInfo.forNonError(ConnectivityState.READY));
        LoadBalancer.Subchannel readyDisabled = subchannel("addr-2", 20, "false", "127.0.0.1:8082",
                ConnectivityStateInfo.forNonError(ConnectivityState.READY));
        LoadBalancer.Subchannel idle = subchannel("addr-3", 30, "true", "127.0.0.1:8083",
                ConnectivityStateInfo.forNonError(ConnectivityState.IDLE));

        FirstReadyPicker picker = new FirstReadyPicker(List.of(readyEnabled, readyDisabled, idle), false);

        List<SubChannelCopy> available = picker.getSubchannels();
        assertEquals(1, available.size());
        assertSame(readyEnabled, available.get(0).getChannel());
        assertSame(readyEnabled, picker.pick(available).getChannel());

        LoadBalancer.PickResult result = picker.pickSubchannel(mock(LoadBalancer.PickSubchannelArgs.class));
        assertSame(readyEnabled, result.getSubchannel());
        assertEquals(Status.OK, result.getStatus());

        String info = picker.getSubchannelsInfo();
        assertTrue(info.contains("weight=10"));
        assertTrue(info.contains("READY"));
    }

    @Test
    public void testEmptyPickReturnsNoResultWhenIdleOrConnectingAndUnavailableOtherwise() {
        LoadBalancer.Subchannel connecting = subchannel("addr-c", 10, "true", "127.0.0.1:8081",
                ConnectivityStateInfo.forNonError(ConnectivityState.CONNECTING));
        FirstReadyPicker withIdle = new FirstReadyPicker(List.of(connecting), false);
        LoadBalancer.PickResult idleResult = withIdle.pickSubchannel(mock(LoadBalancer.PickSubchannelArgs.class));
        assertNull(idleResult.getSubchannel());
        assertTrue(idleResult.getStatus().isOk());

        LoadBalancer.Subchannel failed = subchannel("addr-f", 10, "true", "127.0.0.1:8082",
                ConnectivityStateInfo.forTransientFailure(Status.UNAVAILABLE));
        FirstReadyPicker withoutIdle = new FirstReadyPicker(List.of(failed), false);
        LoadBalancer.PickResult errorResult = withoutIdle.pickSubchannel(mock(LoadBalancer.PickSubchannelArgs.class));
        assertEquals(Status.Code.UNAVAILABLE, errorResult.getStatus().getCode());
        assertInstanceOf(NoSuchElementException.class, errorResult.getStatus().getCause());

        LoadBalancer.Subchannel ready = subchannel("addr-r", 10, "true", "127.0.0.1:8083",
                ConnectivityStateInfo.forNonError(ConnectivityState.READY));
        FirstReadyPicker returningNull = new FirstReadyPicker(List.of(ready), true);
        LoadBalancer.PickResult nullPickError = returningNull.pickSubchannel(mock(LoadBalancer.PickSubchannelArgs.class));
        assertEquals(Status.Code.UNAVAILABLE, nullPickError.getStatus().getCode());
    }

    @Test
    public void testIsEquivalentToComparesPickerTypeAndSubchannelSet() {
        LoadBalancer.Subchannel ch1 = subchannel("addr-1", 10, "true", "127.0.0.1:8081",
                ConnectivityStateInfo.forNonError(ConnectivityState.READY));
        LoadBalancer.Subchannel ch2 = subchannel("addr-2", 20, "true", "127.0.0.1:8082",
                ConnectivityStateInfo.forNonError(ConnectivityState.READY));

        FirstReadyPicker first = new FirstReadyPicker(List.of(ch1, ch2), false);
        FirstReadyPicker reversed = new FirstReadyPicker(List.of(ch2, ch1), false);
        FirstReadyPicker single = new FirstReadyPicker(List.of(ch1), false);

        assertTrue(first.isEquivalentTo(first));
        assertTrue(first.isEquivalentTo(reversed));
        assertFalse(first.isEquivalentTo(single));
        assertFalse(first.isEquivalentTo(new EmptyPicker(Status.OK)));
    }

    private static LoadBalancer.Subchannel subchannel(final String id, final int weight, final String status,
                                                      final String url, final ConnectivityStateInfo stateInfo) {
        LoadBalancer.Subchannel ch = mock(LoadBalancer.Subchannel.class);
        LoadBalancer.Helper helper = mock(LoadBalancer.Helper.class);
        EquivalentAddressGroup eag = new EquivalentAddressGroup(new LocalAddress(id));
        Attributes base = SubChannels.createAttributes(weight, status, url);
        when(helper.createSubchannel(org.mockito.ArgumentMatchers.any())).thenAnswer(inv -> {
            LoadBalancer.CreateSubchannelArgs args = inv.getArgument(0);
            when(ch.getAttributes()).thenReturn(args.getAttributes());
            when(ch.getAddresses()).thenReturn(eag);
            return ch;
        });
        LoadBalancer.Subchannel created = SubChannels.createSubChannel(helper, eag, base);
        SubChannels.setStateInfo(created, stateInfo);
        return created;
    }

    private static final class FirstReadyPicker extends AbstractReadyPicker {

        private final boolean returnNull;

        private FirstReadyPicker(final List<LoadBalancer.Subchannel> list, final boolean returnNull) {
            super(list);
            this.returnNull = returnNull;
        }

        @Override
        protected SubChannelCopy pick(final List<SubChannelCopy> list, final LoadBalancer.PickSubchannelArgs args) {
            return returnNull ? null : list.get(0);
        }
    }
}
