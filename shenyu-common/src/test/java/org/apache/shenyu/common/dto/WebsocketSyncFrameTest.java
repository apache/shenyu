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

package org.apache.shenyu.common.dto;

import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.apache.shenyu.common.utils.GsonUtils;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link WebsocketSyncFrame} and {@link WebsocketSyncFrameV2}.
 */
final class WebsocketSyncFrameTest {

    @Test
    void testV1DataAndCompletionFrames() {
        assertEquals("MYSELF_V1:", WebsocketSyncFrame.REQUEST_PREFIX);
        assertEquals("INITIAL_SYNC_V1", WebsocketSyncFrame.EVENT_TYPE);
        assertEquals("MYSELF_SYNC_V2", WebsocketSyncFrame.STRUCTURED_SYNC_CAPABILITY);

        WebsocketSyncFrame dataFrame = new WebsocketSyncFrame("req-1", 0, "{\"groupType\":\"PLUGIN\"}");
        assertEquals("req-1", dataFrame.getRequestId());
        assertEquals(0, dataFrame.getSequence());
        assertEquals("{\"groupType\":\"PLUGIN\"}", dataFrame.getPayload());

        JsonObject serialized = JsonParser.parseString(GsonUtils.getInstance().toJson(dataFrame)).getAsJsonObject();
        assertEquals(WebsocketSyncFrame.EVENT_TYPE, serialized.get("eventType").getAsString());
        assertEquals("req-1", serialized.get("requestId").getAsString());
        assertEquals(0, serialized.get("sequence").getAsInt());
        assertTrue(serialized.get("payload").isJsonPrimitive());

        WebsocketSyncFrame completionFrame = new WebsocketSyncFrame("req-1", 1, null);
        assertNull(completionFrame.getPayload());
        assertEquals(1, completionFrame.getSequence());
    }

    @Test
    void testV2EmbedsStructuredJsonWithoutDoubleEscaping() {
        assertEquals("INITIAL_SYNC_V2", WebsocketSyncFrameV2.EVENT_TYPE);

        JsonObject innerPayload = new JsonObject();
        innerPayload.addProperty("groupType", "RULE");
        innerPayload.addProperty("eventType", "MYSELF");

        WebsocketSyncFrameV2 frame = new WebsocketSyncFrameV2("req-v2", 2, innerPayload);
        assertEquals("req-v2", frame.getRequestId());
        assertEquals(2, frame.getSequence());
        assertEquals(innerPayload, frame.getPayload());

        String wireJson = GsonUtils.getInstance().toJson(frame);
        JsonObject wireObject = JsonParser.parseString(wireJson).getAsJsonObject();
        assertEquals(WebsocketSyncFrameV2.EVENT_TYPE, wireObject.get("eventType").getAsString());
        assertEquals("req-v2", wireObject.get("requestId").getAsString());
        assertEquals(2, wireObject.get("sequence").getAsInt());
        assertTrue(wireObject.get("payload").isJsonObject());
        assertEquals("RULE", wireObject.getAsJsonObject("payload").get("groupType").getAsString());

        WebsocketSyncFrameV2 completionFrame = new WebsocketSyncFrameV2("req-v2", 3, null);
        assertNull(completionFrame.getPayload());
    }
}
