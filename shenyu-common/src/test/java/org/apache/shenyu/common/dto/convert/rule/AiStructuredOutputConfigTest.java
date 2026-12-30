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

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.ObjectInputStream;
import java.io.ObjectOutputStream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AiStructuredOutputConfig}.
 */
final class AiStructuredOutputConfigTest {

    @Test
    void testConservativeDefaults() {
        assertEquals(3, AiStructuredOutputConfig.MAX_REPAIR_ATTEMPTS_LIMIT);
        assertEquals(1024, AiStructuredOutputConfig.REPAIR_DEFAULT_MAX_TOKENS);

        AiStructuredOutputConfig config = new AiStructuredOutputConfig();
        assertNull(config.getSchema());
        assertFalse(config.getRepairEnabled());
        assertNull(config.getRepairPrompt());
        assertEquals(1, config.getRepairMaxAttempts());
        assertEquals(AiStructuredOutputConfig.REPAIR_DEFAULT_MAX_TOKENS, config.getRepairMaxTokens());
    }

    @Test
    void testSerializationAndJsonRoundTrip() throws IOException, ClassNotFoundException {
        AiStructuredOutputConfig config = new AiStructuredOutputConfig();
        config.setSchema("{\"type\":\"object\",\"required\":[\"answer\"]}");
        config.setRepairEnabled(true);
        config.setRepairPrompt("Return strictly valid JSON matching the schema.");
        config.setRepairMaxAttempts(2);
        config.setRepairMaxTokens(512);

        ByteArrayOutputStream bytesOut = new ByteArrayOutputStream();
        try (ObjectOutputStream out = new ObjectOutputStream(bytesOut)) {
            out.writeObject(config);
        }
        AiStructuredOutputConfig deserialized;
        try (ObjectInputStream in = new ObjectInputStream(new ByteArrayInputStream(bytesOut.toByteArray()))) {
            deserialized = (AiStructuredOutputConfig) in.readObject();
        }

        assertEquals(config.getSchema(), deserialized.getSchema());
        assertTrue(deserialized.getRepairEnabled());
        assertEquals(config.getRepairPrompt(), deserialized.getRepairPrompt());
        assertEquals(2, deserialized.getRepairMaxAttempts());
        assertEquals(512, deserialized.getRepairMaxTokens());

        AiStructuredOutputConfig fromJson = GsonUtils.getInstance().fromJson(
                GsonUtils.getInstance().toJson(config), AiStructuredOutputConfig.class);
        assertEquals(config.getSchema(), fromJson.getSchema());
        assertTrue(fromJson.getRepairEnabled());
        assertEquals(2, fromJson.getRepairMaxAttempts());
        assertEquals(512, fromJson.getRepairMaxTokens());
    }
}
