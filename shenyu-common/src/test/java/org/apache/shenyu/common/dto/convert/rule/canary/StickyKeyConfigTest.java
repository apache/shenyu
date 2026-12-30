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

package org.apache.shenyu.common.dto.convert.rule.canary;

import org.apache.shenyu.common.utils.GsonUtils;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link StickyKeyConfig}.
 */
final class StickyKeyConfigTest {

    @Test
    void testAccessorsEqualsHashCodeAndJson() {
        StickyKeyConfig first = new StickyKeyConfig();
        first.setParamType("header");
        first.setParamName("X-Canary-User");

        StickyKeyConfig second = GsonUtils.getInstance().fromJson(
                GsonUtils.getInstance().toJson(first), StickyKeyConfig.class);

        assertEquals("header", second.getParamType());
        assertEquals("X-Canary-User", second.getParamName());
        assertEquals(first, first);
        assertEquals(first, second);
        assertEquals(first.hashCode(), second.hashCode());
        assertNotEquals(first, null);
        assertNotEquals(first, "other");

        second.setParamName("X-Tenant-Id");
        assertNotEquals(first, second);
        assertTrue(second.toString().contains("X-Tenant-Id"));
    }
}
