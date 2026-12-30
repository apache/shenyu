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

import org.apache.shenyu.common.enums.AiModelProviderEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AiRequestTransformerHandle}.
 */
final class AiRequestTransformerHandleTest {

    @Test
    void testDefaultInstanceAndToJson() {
        AiRequestTransformerHandle handle = AiRequestTransformerHandle.newDefaultInstance();
        assertEquals(AiModelProviderEnum.OPEN_AI.getName(), handle.getProvider());
        assertEquals("https://api.openai.com", handle.getBaseUrl());
        assertEquals("your-api-key", handle.getApiKey());
        assertEquals("gpt-4o-mini", handle.getModel());
        assertEquals("user-content", handle.getContent());

        String json = handle.toJson();
        AiRequestTransformerHandle decoded = GsonUtils.getInstance().fromJson(json, AiRequestTransformerHandle.class);
        assertEquals(handle, decoded);
    }

    @Test
    void testEqualsHashCodeAndToString() {
        AiRequestTransformerHandle first = AiRequestTransformerHandle.newDefaultInstance();
        AiRequestTransformerHandle second = AiRequestTransformerHandle.newDefaultInstance();

        assertEquals(first, first);
        assertEquals(first, second);
        assertEquals(first.hashCode(), second.hashCode());
        assertNotEquals(first, null);
        assertNotEquals(first, "other");

        second.setContent("rewrite prompt");
        assertNotEquals(first, second);
        assertTrue(second.toString().contains("rewrite prompt"));
    }
}
