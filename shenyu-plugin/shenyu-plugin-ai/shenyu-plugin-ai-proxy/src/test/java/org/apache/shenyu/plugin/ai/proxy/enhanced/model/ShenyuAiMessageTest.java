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

package org.apache.shenyu.plugin.ai.proxy.enhanced.model;

import com.fasterxml.jackson.databind.node.JsonNodeFactory;
import com.fasterxml.jackson.databind.node.ObjectNode;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;

/**
 * Test cases for {@link ShenyuAiMessage}.
 */
class ShenyuAiMessageTest {

    @Test
    void testDefaultMessageHasNullFields() {
        ShenyuAiMessage message = new ShenyuAiMessage();

        assertNull(message.getRole());
        assertNull(message.getContent());
        assertNull(message.getRawPayload());
    }

    @Test
    void testSettersExposeNormalizedFieldsAndCompletePayload() {
        ShenyuAiMessage message = new ShenyuAiMessage();
        ObjectNode payload = JsonNodeFactory.instance.objectNode().put("role", "assistant");

        message.setRole("assistant");
        message.setContent("hello");
        message.setRawPayload(payload);

        assertEquals("assistant", message.getRole());
        assertEquals("hello", message.getContent());
        assertSame(payload, message.getRawPayload());
        assertEquals("assistant", message.getRawPayload().path("role").asText());
    }

    @Test
    void testNullContentMarksStructuredMessage() {
        ShenyuAiMessage message = new ShenyuAiMessage();
        ObjectNode payload = JsonNodeFactory.instance.objectNode();
        payload.putArray("content").addObject();
        message.setRole("user");
        message.setContent(null);
        message.setRawPayload(payload);

        assertEquals("user", message.getRole());
        assertNull(message.getContent());
        assertEquals(1, message.getRawPayload().path("content").size());
    }
}
