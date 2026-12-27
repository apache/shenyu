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

package org.apache.shenyu.k8s.common;

import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.Set;

/** Test cases for {@link GatewayApiOptions}. */
public final class GatewayApiOptionsTest {

    @Test
    public void testDefaultOptionsServeOnlyTheDataPlanePort() {
        GatewayApiOptions options = GatewayApiOptions.defaults(9195);
        Assertions.assertEquals(9195, options.getServedPort());
        Assertions.assertTrue(options.getMappedListenerPorts().isEmpty());
        Assertions.assertTrue(options.getPublishedAddresses().isEmpty());
        Assertions.assertTrue(options.servesPort(9195L));
        Assertions.assertFalse(options.servesPort(80L));
        Assertions.assertFalse(options.servesPort(null));
    }

    @Test
    public void testMappedListenerPortsAreServed() {
        GatewayApiOptions options = new GatewayApiOptions(9195, Set.of(80, 8080), List.of("localhost", "10.0.0.1"));
        Assertions.assertTrue(options.servesPort(9195L));
        Assertions.assertTrue(options.servesPort(80L));
        Assertions.assertTrue(options.servesPort(8080L));
        Assertions.assertFalse(options.servesPort(443L));
        Assertions.assertFalse(options.servesPort(null));
        Assertions.assertEquals(List.of("localhost", "10.0.0.1"), options.getPublishedAddresses());
    }

    @Test
    public void testNullInputsBecomeEmptyOptions() {
        GatewayApiOptions options = new GatewayApiOptions(9195, null, null);
        Assertions.assertTrue(options.getMappedListenerPorts().isEmpty());
        Assertions.assertTrue(options.getPublishedAddresses().isEmpty());
    }
}
