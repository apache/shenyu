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

package org.apache.shenyu.common.dto.convert.rule;

import org.apache.shenyu.common.enums.AiTokenLimiterEnum;
import org.apache.shenyu.common.enums.TimeWindowEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AiTokenLimiterHandle}.
 */
final class AiTokenLimiterHandleTest {

    @Test
    void testDefaultInstanceAndJsonRoundTrip() {
        AiTokenLimiterHandle handle = AiTokenLimiterHandle.newDefaultInstance();
        assertEquals(AiTokenLimiterEnum.CONTEXT_PATH.getName(), handle.getAiTokenLimitType());
        assertEquals(TimeWindowEnum.MINUTE.getSeconds(), handle.getTimeWindowSeconds());
        assertEquals("default", handle.getKeyName());
        assertEquals(100L, handle.getTokenLimit());

        String json = GsonUtils.getInstance().toJson(handle);
        AiTokenLimiterHandle decoded = GsonUtils.getInstance().fromJson(json, AiTokenLimiterHandle.class);
        assertEquals(handle, decoded);
    }

    @Test
    void testEqualsHashCodeAndToString() {
        AiTokenLimiterHandle base = AiTokenLimiterHandle.newDefaultInstance();
        AiTokenLimiterHandle copy = AiTokenLimiterHandle.newDefaultInstance();

        assertEquals(base, base);
        assertEquals(base, copy);
        assertEquals(base.hashCode(), copy.hashCode());
        assertNotEquals(base, null);
        assertNotEquals(base, "other");

        AiTokenLimiterHandle diffType = AiTokenLimiterHandle.newDefaultInstance();
        diffType.setAiTokenLimitType(AiTokenLimiterEnum.HEADER.getName());
        assertNotEquals(base, diffType);

        AiTokenLimiterHandle diffWindow = AiTokenLimiterHandle.newDefaultInstance();
        diffWindow.setTimeWindowSeconds(TimeWindowEnum.HOUR.getSeconds());
        assertNotEquals(base, diffWindow);

        AiTokenLimiterHandle diffKey = AiTokenLimiterHandle.newDefaultInstance();
        diffKey.setKeyName("X-Tenant-Id");
        assertNotEquals(base, diffKey);

        AiTokenLimiterHandle diffLimit = AiTokenLimiterHandle.newDefaultInstance();
        diffLimit.setTokenLimit(5000L);
        assertNotEquals(base, diffLimit);
        assertTrue(diffLimit.toString().contains("5000"));
    }
}
