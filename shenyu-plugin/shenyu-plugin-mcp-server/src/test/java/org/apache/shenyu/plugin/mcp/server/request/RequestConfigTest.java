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

package org.apache.shenyu.plugin.mcp.server.request;

import com.google.gson.JsonObject;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link RequestConfig}.
 */
public final class RequestConfigTest {

    @Test
    public void testConstructorAndAccessorsRoundTripAllFields() {
        JsonObject bodyJson = new JsonObject();
        bodyJson.addProperty("k", "v");
        JsonObject template = new JsonObject();
        template.addProperty("url", "/orders");
        JsonObject input = new JsonObject();
        input.addProperty("id", 42);

        RequestConfig config = new RequestConfig("POST", "/api/orders", bodyJson, template, true, input);

        assertEquals("POST", config.getMethod());
        assertEquals("/api/orders", config.getPath());
        assertSame(bodyJson, config.getBodyJson());
        assertSame(template, config.getRequestTemplate());
        assertTrue(config.isArgsToJsonBody());
        assertSame(input, config.getInputJson());

        JsonObject updatedBody = new JsonObject();
        JsonObject updatedTemplate = new JsonObject();
        JsonObject updatedInput = new JsonObject();
        config.setMethod("GET");
        config.setPath("/api/items");
        config.setBodyJson(updatedBody);
        config.setRequestTemplate(updatedTemplate);
        config.setArgsToJsonBody(false);
        config.setInputJson(updatedInput);

        assertEquals("GET", config.getMethod());
        assertEquals("/api/items", config.getPath());
        assertSame(updatedBody, config.getBodyJson());
        assertSame(updatedTemplate, config.getRequestTemplate());
        assertFalse(config.isArgsToJsonBody());
        assertSame(updatedInput, config.getInputJson());
    }
}
