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

package org.apache.shenyu.plugin.ai.pii.profile;

import com.google.gson.JsonNull;
import com.google.gson.JsonObject;
import org.junit.jupiter.api.Test;

import java.nio.charset.StandardCharsets;
import java.util.Base64;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link Base64TextDataSlot} and {@link PiiTextSlot#ofBase64TextData}.
 */
class Base64TextDataSlotTest {

    private static final String MEMBER = "file_data";

    @Test
    void testFactoryRejectsAbsentNonPrimitiveOrNonTextualMembers() {
        JsonObject parent = new JsonObject();
        assertNull(PiiTextSlot.ofBase64TextData(parent, MEMBER));

        parent.add(MEMBER, JsonNull.INSTANCE);
        assertNull(PiiTextSlot.ofBase64TextData(parent, MEMBER));

        parent.add(MEMBER, new JsonObject());
        assertNull(PiiTextSlot.ofBase64TextData(parent, MEMBER));

        parent.addProperty(MEMBER, "data:image/png;base64,iVBORw0KGgo=");
        assertNull(PiiTextSlot.ofBase64TextData(parent, MEMBER));
    }

    @Test
    void testCachesDecodedPayloadAndReencodesReplacementUnderOriginalPrefix() {
        String header = "data:text/plain;charset=utf-8;base64,";
        String initialEncoded = header + Base64.getEncoder().encodeToString("secret 13800138000".getBytes(StandardCharsets.UTF_8));
        JsonObject parent = new JsonObject();
        parent.addProperty(MEMBER, initialEncoded);

        PiiTextSlot slot = PiiTextSlot.ofBase64TextData(parent, MEMBER);
        assertNotNull(slot);
        assertEquals("secret 13800138000", slot.text());

        parent.addProperty(MEMBER, header + Base64.getEncoder().encodeToString("mutated".getBytes(StandardCharsets.UTF_8)));
        assertEquals("secret 13800138000", slot.text());

        slot.replace("secret <PHONE_CN>");
        assertEquals("secret <PHONE_CN>", slot.text());
        String updated = parent.get(MEMBER).getAsString();
        assertTrue(updated.startsWith(header));
        assertEquals("secret <PHONE_CN>", Base64TextData.decode(updated));
    }

    @Test
    void testDirectSlotHandlesMissingOrNonTextualMemberGracefully() {
        JsonObject parent = new JsonObject();
        Base64TextDataSlot missingSlot = new Base64TextDataSlot(parent, MEMBER);

        assertNull(missingSlot.text());
        missingSlot.replace("updated");
        assertEquals("updated", missingSlot.text());
        assertNull(parent.get(MEMBER));

        parent.addProperty(MEMBER, "not-a-data-url");
        Base64TextDataSlot nonDataSlot = new Base64TextDataSlot(parent, MEMBER);
        assertNull(nonDataSlot.text());
        nonDataSlot.replace("ignored-write");
        assertEquals("ignored-write", nonDataSlot.text());
        assertEquals("not-a-data-url", parent.get(MEMBER).getAsString());
    }
}
