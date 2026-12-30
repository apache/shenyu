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

package org.apache.shenyu.plugin.mcp.server.model;

import com.google.gson.JsonElement;
import com.google.gson.JsonNull;
import com.google.gson.JsonObject;
import com.google.gson.JsonPrimitive;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link ShenyuMcpServerTool}.
 */
public final class ShenyuMcpServerToolTest {

    @Test
    public void testNewInstanceInitializesEmptyDefaults() {
        ShenyuMcpServerTool tool = ShenyuMcpServerTool.newInstance();

        assertEquals("", tool.getName());
        assertEquals("", tool.getDescription());
        assertNull(tool.getRequestConfig());
        assertTrue(tool.getParameters().isEmpty());
    }

    @Test
    public void testRequestConfigHandlesStringJsonElementAndNull() {
        ShenyuMcpServerTool tool = new ShenyuMcpServerTool();
        assertNull(tool.getRequestConfig());

        tool.setRequestConfig("{\"method\":\"GET\"}");
        assertEquals("{\"method\":\"GET\"}", tool.getRequestConfig());

        tool.setRequestConfig((String) null);
        assertNull(tool.getRequestConfig());

        tool.setRequestConfig(JsonNull.INSTANCE);
        assertNull(tool.getRequestConfig());

        tool.setRequestConfig(new JsonPrimitive("raw-config"));
        assertEquals("raw-config", tool.getRequestConfig());

        JsonObject jsonObject = new JsonObject();
        jsonObject.addProperty("url", "/api/orders");
        tool.setRequestConfig((JsonElement) jsonObject);
        assertEquals("{\"url\":\"/api/orders\"}", tool.getRequestConfig());
    }

    @Test
    public void testEqualsHashCodeAndToString() {
        McpServerToolParameter param = new McpServerToolParameter();
        param.setName("id");
        param.setType("string");

        ShenyuMcpServerTool first = new ShenyuMcpServerTool();
        first.setName("getOrder");
        first.setDescription("Fetch order");
        first.setRequestConfig("{\"method\":\"GET\"}");
        first.setParameters(List.of(param));

        ShenyuMcpServerTool second = new ShenyuMcpServerTool();
        second.setName("getOrder");
        second.setDescription("Fetch order");
        second.setRequestConfig("{\"method\":\"GET\"}");
        second.setParameters(List.of(param));

        assertEquals(first, first);
        assertEquals(first, second);
        assertEquals(first.hashCode(), second.hashCode());
        assertNotEquals(first, null);
        assertNotEquals(first, "tool");

        second.setName("otherTool");
        assertNotEquals(first, second);

        assertTrue(first.toString().contains("name: getOrder"));
        assertTrue(first.toString().contains("description: Fetch order"));
        assertTrue(first.toString().contains("requestConfig: {\"method\":\"GET\"}"));
    }
}
