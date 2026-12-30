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

package org.apache.shenyu.admin.utils;

import org.apache.shenyu.common.constant.Constants;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * Unit tests for {@link NamespaceUtils}.
 */
public final class NamespaceUtilsTest {

    @Test
    public void testNormalizeNamespaceDefaultsNullBlankAndDefaultAliases() {
        assertEquals(Constants.SYS_DEFAULT_NAMESPACE_ID, NamespaceUtils.normalizeNamespace(null));
        assertEquals(Constants.SYS_DEFAULT_NAMESPACE_ID, NamespaceUtils.normalizeNamespace(""));
        assertEquals(Constants.SYS_DEFAULT_NAMESPACE_ID, NamespaceUtils.normalizeNamespace("   "));
        assertEquals(Constants.SYS_DEFAULT_NAMESPACE_ID, NamespaceUtils.normalizeNamespace("default"));
        assertEquals(Constants.SYS_DEFAULT_NAMESPACE_ID, NamespaceUtils.normalizeNamespace("DEFAULT"));
    }

    @Test
    public void testNormalizeNamespacePreservesCustomNamespaceId() {
        assertEquals("ns-prod-01", NamespaceUtils.normalizeNamespace("ns-prod-01"));
    }
}
