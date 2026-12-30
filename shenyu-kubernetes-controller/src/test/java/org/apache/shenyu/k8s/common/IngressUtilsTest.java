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

package org.apache.shenyu.k8s.common;

import org.junit.jupiter.api.Test;

import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * Test cases for {@link IngressUtils}.
 */
public final class IngressUtilsTest {

    private static final String DEFAULT_PROTOCOL = "http://";

    @Test
    public void testNullMissingOrBlankAnnotationsReturnDefaultProtocol() {
        assertEquals(DEFAULT_PROTOCOL, IngressUtils.getUpstreamProtocol(null, 0, DEFAULT_PROTOCOL));
        assertEquals(DEFAULT_PROTOCOL, IngressUtils.getUpstreamProtocol(Map.of(), 0, DEFAULT_PROTOCOL));
        assertEquals(DEFAULT_PROTOCOL, IngressUtils.getUpstreamProtocol(
                Map.of(IngressConstants.UPSTREAMS_PROTOCOL_ANNOTATION_KEY, "   "), 0, DEFAULT_PROTOCOL));
    }

    @Test
    public void testIndexedCommaSeparatedProtocolsTrimWhitespaceAndFallBackWhenMissing() {
        Map<String, String> annotations = Map.of(
                IngressConstants.UPSTREAMS_PROTOCOL_ANNOTATION_KEY, " https:// , , ws:// ");

        assertEquals("https://", IngressUtils.getUpstreamProtocol(annotations, 0, DEFAULT_PROTOCOL));
        assertEquals(DEFAULT_PROTOCOL, IngressUtils.getUpstreamProtocol(annotations, 1, DEFAULT_PROTOCOL));
        assertEquals("ws://", IngressUtils.getUpstreamProtocol(annotations, 2, DEFAULT_PROTOCOL));
        assertEquals(DEFAULT_PROTOCOL, IngressUtils.getUpstreamProtocol(annotations, 3, DEFAULT_PROTOCOL));
    }
}
