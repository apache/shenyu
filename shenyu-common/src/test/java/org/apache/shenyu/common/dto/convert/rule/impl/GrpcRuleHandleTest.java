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

package org.apache.shenyu.common.dto.convert.rule.impl;

import org.apache.shenyu.common.enums.LoadBalanceEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link GrpcRuleHandle}.
 */
final class GrpcRuleHandleTest {

    @Test
    void testDefaultLoadBalanceAndJsonRoundTrip() {
        GrpcRuleHandle handle = GrpcRuleHandle.newInstance();
        assertEquals(LoadBalanceEnum.RANDOM.getName(), handle.getLoadBalance());

        handle.setLoadBalance(LoadBalanceEnum.ROUND_ROBIN.getName());
        GrpcRuleHandle decoded = GsonUtils.getInstance().fromJson(handle.toJson(), GrpcRuleHandle.class);
        assertEquals(handle, decoded);
        assertEquals(handle.hashCode(), decoded.hashCode());
        assertEquals(handle, handle);
        assertNotEquals(handle, null);
        assertNotEquals(handle, "other");

        decoded.setLoadBalance(LoadBalanceEnum.HASH.getName());
        assertNotEquals(handle, decoded);
        assertTrue(decoded.toString().contains(LoadBalanceEnum.HASH.getName()));
    }
}
