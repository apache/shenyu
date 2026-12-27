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
import io.netty.channel.local.LocalAddress;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link SubChannelCopy}.
 */
public final class SubChannelCopyTest {

    @Test
    public void testSnapshotsSubchannelFieldsAndSupportsEquality() {
        EquivalentAddressGroup eag = new EquivalentAddressGroup(new LocalAddress("copy-addr-1"));
        LoadBalancer.Subchannel channel = subchannel(eag, 50, "true", "127.0.0.1:8080", ConnectivityState.READY);

        SubChannelCopy copy = new SubChannelCopy(channel);
        assertEquals(50, copy.getWeight());
        assertEquals("true", copy.getStatus());
        assertEquals("127.0.0.1:8080", copy.getUrl());
        assertSame(channel, copy.getChannel());
        assertSame(eag, copy.getAddressGroup());
        assertEquals(ConnectivityState.READY, copy.getState().getState());

        SubChannelCopy identical = new SubChannelCopy(channel);
        assertEquals(copy, copy);
        assertEquals(copy, identical);
        assertEquals(copy.hashCode(), identical.hashCode());
        assertNotEquals(copy, null);
        assertNotEquals(copy, "not-a-copy");

        SubChannels.updateAttributes(channel, SubChannels.createAttributes(80, "false", "127.0.0.1:8080"));
        SubChannelCopy mutated = new SubChannelCopy(channel);
        assertNotEquals(copy, mutated);
        assertEquals(80, mutated.getWeight());
        assertEquals("false", mutated.getStatus());
    }

    private static LoadBalancer.Subchannel subchannel(final EquivalentAddressGroup eag, final int weight,
                                                      final String status, final String url,
                                                      final ConnectivityState state) {
        LoadBalancer.Subchannel ch = mock(LoadBalancer.Subchannel.class);
        LoadBalancer.Helper helper = mock(LoadBalancer.Helper.class);
        Attributes attrs = SubChannels.createAttributes(weight, status, url);
        when(helper.createSubchannel(any())).thenAnswer(inv -> {
            LoadBalancer.CreateSubchannelArgs args = inv.getArgument(0);
            when(ch.getAttributes()).thenReturn(args.getAttributes());
            when(ch.getAddresses()).thenReturn(eag);
            return ch;
        });
        LoadBalancer.Subchannel created = SubChannels.createSubChannel(helper, eag, attrs);
        SubChannels.setStateInfo(created, ConnectivityStateInfo.forNonError(state));
        return created;
    }
}
