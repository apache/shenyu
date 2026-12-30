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

import java.util.Collections;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link ShadowHandle}.
 */
final class ShadowHandleTest {

    @Test
    void testDefaultResourceBounds() {
        ShadowHandle handle = new ShadowHandle();
        assertFalse(handle.getEnabled());
        assertNull(handle.getTarget());
        assertEquals(List.of("GET", "HEAD", "OPTIONS", "TRACE"), handle.getMethods());
        assertEquals(0D, handle.getSampleRate());
        assertEquals(8, handle.getMaxConcurrent());
        assertEquals(64, handle.getQueueCapacity());
        assertEquals(1000, handle.getTimeoutMillis());
        assertEquals(64 * 1024, handle.getMaxRequestBodyBytes());
        assertEquals(64 * 1024, handle.getMaxResponseBodyBytes());
        assertEquals(List.of("Content-Type"), handle.getCompareHeaders());
        assertEquals(Collections.emptyList(), handle.getIgnoreJsonPaths());
        assertEquals(List.of("Accept", "Content-Type"), handle.getForwardHeaders());
        assertNull(handle.getExtraHeaders());
    }

    @Test
    void testToStringNeverExposesExtraHeaderCredentials() {
        ShadowHandle handle = new ShadowHandle();
        handle.setEnabled(true);
        handle.setTarget("https://shadow-candidate.internal:8443");
        handle.setExtraHeaders(Map.of("Authorization", "Bearer top-secret-shadow-token"));

        String rendered = handle.toString();
        assertTrue(rendered.contains("https://shadow-candidate.internal:8443"));
        assertFalse(rendered.contains("top-secret-shadow-token"));
        assertFalse(rendered.contains("extraHeaders"));
    }

    @Test
    void testAccessorsAndJsonRoundTrip() {
        ShadowHandle handle = new ShadowHandle();
        handle.setEnabled(true);
        handle.setTarget("http://candidate:8080");
        handle.setMethods(List.of("GET", "POST"));
        handle.setSampleRate(0.25D);
        handle.setMaxConcurrent(16);
        handle.setQueueCapacity(128);
        handle.setTimeoutMillis(2500);
        handle.setMaxRequestBodyBytes(32768);
        handle.setMaxResponseBodyBytes(131072);
        handle.setCompareHeaders(List.of("Content-Type", "X-Schema-Version"));
        handle.setIgnoreJsonPaths(List.of("$.timestamp", "$.requestId"));
        handle.setForwardHeaders(List.of("Accept", "X-Tenant-Id"));
        handle.setExtraHeaders(Map.of("X-Shadow-Traffic", "1"));

        String json = GsonUtils.getInstance().toJson(handle);
        ShadowHandle decoded = GsonUtils.getInstance().fromJson(json, ShadowHandle.class);

        assertTrue(decoded.getEnabled());
        assertEquals("http://candidate:8080", decoded.getTarget());
        assertEquals(List.of("GET", "POST"), decoded.getMethods());
        assertEquals(0.25D, decoded.getSampleRate());
        assertEquals(16, decoded.getMaxConcurrent());
        assertEquals(128, decoded.getQueueCapacity());
        assertEquals(2500, decoded.getTimeoutMillis());
        assertEquals(32768, decoded.getMaxRequestBodyBytes());
        assertEquals(131072, decoded.getMaxResponseBodyBytes());
        assertEquals(List.of("Content-Type", "X-Schema-Version"), decoded.getCompareHeaders());
        assertEquals(List.of("$.timestamp", "$.requestId"), decoded.getIgnoreJsonPaths());
        assertEquals(List.of("Accept", "X-Tenant-Id"), decoded.getForwardHeaders());
        assertEquals(Map.of("X-Shadow-Traffic", "1"), decoded.getExtraHeaders());
    }
}
