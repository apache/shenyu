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

package org.apache.shenyu.client.core.utils;

import org.junit.jupiter.api.Test;

import java.util.Arrays;
import java.util.Collections;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link UrlPathUtils}.
 */
public final class UrlPathUtilsTest {

    @Test
    public void testSlashConstant() {
        assertEquals("/", UrlPathUtils.SLASH);
    }

    @Test
    public void testFixPathRemovesSurroundingSlashes() {
        assertEquals("a/b", UrlPathUtils.fixPath("/a/b/"));
        assertEquals("a/b", UrlPathUtils.fixPath("a/b"));
        assertEquals("a/b", UrlPathUtils.fixPath("  /a/b/  "));
        assertEquals("a", UrlPathUtils.fixPath("/a"));
    }

    @Test
    public void testFixPathRootBecomesEmpty() {
        assertEquals("", UrlPathUtils.fixPath("/"));
        assertEquals("", UrlPathUtils.fixPath("   "));
    }

    @Test
    public void testFixPathWithNullReturnsNull() {
        assertNull(UrlPathUtils.fixPath(null));
    }

    @Test
    public void testGetSegments() {
        List<String> segments = UrlPathUtils.getSegments("/shenyu/register/uri/");
        assertEquals(Arrays.asList("shenyu", "register", "uri"), segments);
    }

    @Test
    public void testGetSegmentsWithSingleSegment() {
        assertEquals(Collections.singletonList("shenyu"), UrlPathUtils.getSegments("shenyu"));
    }

    @Test
    public void testGetSegmentsWithEmptyPath() {
        assertTrue(UrlPathUtils.getSegments("/").isEmpty());
        assertTrue(UrlPathUtils.getSegments("").isEmpty());
        assertTrue(UrlPathUtils.getSegments("   ").isEmpty());
    }

    @Test
    public void testGetSegmentsWithNullPath() {
        assertTrue(UrlPathUtils.getSegments(null).isEmpty());
    }
}
