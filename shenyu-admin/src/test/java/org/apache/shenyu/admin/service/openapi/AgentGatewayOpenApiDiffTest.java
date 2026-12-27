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

package org.apache.shenyu.admin.service.openapi;

import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.apache.shenyu.admin.model.result.AgentGatewayOpenApiPreview.Generated;
import org.apache.shenyu.admin.model.result.AgentGatewayOpenApiPreview.Item;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;

class AgentGatewayOpenApiDiffTest {

    private final AgentGatewayOpenApiDiff diff = new AgentGatewayOpenApiDiff();

    private final JsonObject manifest = JsonParser.parseString("""
            {"catalog":{"getPet":{"name":"lookup","plan":{"path":"/pets"}}}}
            """).getAsJsonObject();

    @Test
    void blocksRenamingAnOwnedToolEvenWhenNewNameIsFree() {
        JsonObject current = JsonParser.parseString("""
                {"lookup":{"path":"/pets"}}
                """).getAsJsonObject();
        Item renamed = new Item("getPet", "findPet", "GENERATED", null, "{\"path\":\"/pets\"}", List.of());
        Generated generated = new Generated(Map.of("getPet", renamed), List.of("getPet"));

        List<Item> result = diff.preview(generated, current, manifest, "catalog");

        assertEquals(1, result.size());
        Item conflict = result.get(0);
        assertEquals("CONFLICT", conflict.action());
        assertEquals("findPet", conflict.toolName());
        assertEquals(current.get("lookup").toString(), conflict.before());
        assertEquals(renamed.after(), conflict.after());
    }

    @Test
    void reservesClaimedNameForOtherSourcesEvenWhenToolIsMissing() {
        Item item = new Item("search", "lookup", "GENERATED", null, "{}", List.of());
        Generated generated = new Generated(Map.of("search", item), List.of("search"));

        Item conflict = diff.preview(generated, new JsonObject(), manifest, "other").get(0);

        assertEquals("CONFLICT", conflict.action());
        assertNull(conflict.before());
        assertEquals(item.after(), conflict.after());
    }

    @Test
    void blocksRemovalOfManuallyEditedTool() {
        JsonObject current = JsonParser.parseString("""
                {"lookup":{"path":"/custom"}}
                """).getAsJsonObject();

        Item conflict = diff.preview(new Generated(Map.of(), List.of()), current, manifest, "catalog").get(0);

        assertEquals("CONFLICT", conflict.action());
        assertEquals("getPet", conflict.identity());
        assertEquals(current.get("lookup").toString(), conflict.before());
        assertNull(conflict.after());
    }

    @Test
    void keepsUnsupportedOperationDiagnosticWithoutSchedulingRemoval() {
        Item item = new Item("getPet", "lookup", "UNSUPPORTED", null, null, List.of("Unsupported schema"));
        Generated generated = new Generated(Map.of("getPet", item), List.of("getPet"));

        assertEquals(List.of(item), diff.preview(generated, new JsonObject(), manifest, "catalog"));
    }
}
