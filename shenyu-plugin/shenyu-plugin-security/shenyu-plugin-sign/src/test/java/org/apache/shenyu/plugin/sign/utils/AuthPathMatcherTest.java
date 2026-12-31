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

package org.apache.shenyu.plugin.sign.utils;

import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Authorized path entries with and without a method prefix.
 */
public final class AuthPathMatcherTest {

    private static final String ORDER = "/openapi/demo/order";

    private static final String ORDER_ID = "/openapi/lis/report/{id}";

    @Test
    public void plainEntryAuthorizesAnyMethod() {
        assertTrue(AuthPathMatcher.match(ORDER, "GET", ORDER));
        assertTrue(AuthPathMatcher.match(ORDER, "POST", ORDER));
        assertTrue(AuthPathMatcher.match("/openapi/demo/**", "DELETE", ORDER));
        assertTrue(AuthPathMatcher.match(ORDER, null, ORDER));
    }

    @Test
    public void methodEntryAuthorizesThatMethodOnly() {
        assertTrue(AuthPathMatcher.match("GET " + ORDER, "GET", ORDER));
        assertTrue(AuthPathMatcher.match("get " + ORDER, "GET", ORDER));
        assertTrue(AuthPathMatcher.match("POST " + ORDER, "post", ORDER));
        assertFalse(AuthPathMatcher.match("GET " + ORDER, "POST", ORDER));
        assertFalse(AuthPathMatcher.match("POST " + ORDER, "GET", ORDER));
        assertFalse(AuthPathMatcher.match("GET " + ORDER, null, ORDER));
    }

    @Test
    public void methodEntryStillSupportsPathPatterns() {
        assertTrue(AuthPathMatcher.match("GET " + ORDER_ID, "GET", "/openapi/lis/report/123"));
        assertFalse(AuthPathMatcher.match("GET " + ORDER_ID, "GET", "/openapi/lis/report/123/detail"));
        assertTrue(AuthPathMatcher.match("GET /openapi/demo/**", "GET", ORDER));
        assertFalse(AuthPathMatcher.match("GET /openapi/demo/**", "GET", "/openapi/other/order"));
    }

    @Test
    public void methodEntryAcceptsAnyMethodToken() {
        assertTrue(AuthPathMatcher.match("PURGE " + ORDER, "purge", ORDER));
        assertFalse(AuthPathMatcher.match("PURGE " + ORDER, "GET", ORDER));
        assertTrue(AuthPathMatcher.match("MKCOL /openapi/demo/**", "MKCOL", ORDER));
    }

    @Test
    public void whitespaceBetweenMethodAndPathIsNormalised() {
        assertTrue(AuthPathMatcher.match("GET   " + ORDER, "GET", ORDER));
        assertTrue(AuthPathMatcher.match("GET\t" + ORDER, "GET", ORDER));
        assertTrue(AuthPathMatcher.match("  GET " + ORDER, "GET", ORDER));
    }

    @Test
    public void secondTokenNotStartingWithSlashIsAPlainPathPattern() {
        // typo like "GET openapi/demo/order": falls back to plain matching and matches nothing
        assertFalse(AuthPathMatcher.match("GET openapi/demo/order", "GET", ORDER));
        // "a/b /x" is structurally method-scoped (second token starts with "/"),
        // and the method then simply never equals a real request method
        assertFalse(AuthPathMatcher.match("a/b " + ORDER, "GET", ORDER));
    }

    @Test
    public void blankEntryAuthorizesNothing() {
        assertFalse(AuthPathMatcher.match(null, "GET", ORDER));
        assertFalse(AuthPathMatcher.match("", "GET", ORDER));
        assertFalse(AuthPathMatcher.match("   ", "GET", ORDER));
    }
}
