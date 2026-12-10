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

import org.apache.shenyu.common.utils.GsonUtils;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AiResponseTransformerHandle}.
 */
final class AiResponseTransformerHandleTest {

    @Test
    void testDefaultInstanceAndToJson() {
        AiResponseTransformerHandle handle = AiResponseTransformerHandle.newDefaultInstance();
        assertNull(handle.getProvider());
        assertNull(handle.getBaseUrl());
        assertNull(handle.getApiKey());
        assertNull(handle.getModel());
        assertNull(handle.getContent());

        handle.setProvider("OpenAI");
        handle.setBaseUrl("https://api.openai.com");
        handle.setApiKey("sk-resp");
        handle.setModel("gpt-4o");
        handle.setContent("summarize response");

        AiResponseTransformerHandle decoded = GsonUtils.getInstance().fromJson(handle.toJson(), AiResponseTransformerHandle.class);
        assertEquals(handle, decoded);
    }

    @Test
    void testEqualsHashCodeAndToString() {
        AiResponseTransformerHandle first = new AiResponseTransformerHandle();
        first.setProvider("OpenAI");
        first.setBaseUrl("https://api.openai.com");
        first.setApiKey("sk-1");
        first.setModel("gpt-4o-mini");
        first.setContent("extract json");

        AiResponseTransformerHandle second = new AiResponseTransformerHandle();
        second.setProvider("OpenAI");
        second.setBaseUrl("https://api.openai.com");
        second.setApiKey("sk-1");
        second.setModel("gpt-4o-mini");
        second.setContent("extract json");

        assertEquals(first, first);
        assertEquals(first, second);
        assertEquals(first.hashCode(), second.hashCode());
        assertNotEquals(first, null);
        assertNotEquals(first, "other");

        second.setModel("claude-3-5-sonnet");
        assertNotEquals(first, second);
        assertTrue(second.toString().contains("claude-3-5-sonnet"));
    }
}
