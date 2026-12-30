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

package org.apache.shenyu.common.constant;

import org.junit.jupiter.api.Test;

import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link ApolloPathConstants}.
 */
final class ApolloPathConstantsTest {

    @Test
    void testDefaultAndNamespacedPathKeySets() {
        assertEquals("DEFAULT_GROUP", ApolloPathConstants.GROUP);
        assertEquals("{}", ApolloPathConstants.EMPTY_CONFIG_DEFAULT_VALUE);
        assertEquals(6000L, ApolloPathConstants.DEFAULT_TIME_OUT);

        Set<String> defaultKeys = ApolloPathConstants.pathKeySet();
        assertEquals(Set.of("plugin", "selector", "rule", "auth", "meta", "proxy.selector", "discovery"), defaultKeys);

        // Mutating returned set must not affect subsequent calls
        defaultKeys.clear();
        assertEquals(7, ApolloPathConstants.pathKeySet().size());

        Set<String> namespaced = ApolloPathConstants.pathKeySet("shenyu-prod");
        assertEquals(7, namespaced.size());
        assertTrue(namespaced.contains("shenyu-prod.plugin"));
        assertTrue(namespaced.contains("shenyu-prod.selector"));
        assertTrue(namespaced.contains("shenyu-prod.rule"));
        assertTrue(namespaced.contains("shenyu-prod.auth"));
        assertTrue(namespaced.contains("shenyu-prod.meta"));
        assertTrue(namespaced.contains("shenyu-prod.proxy.selector"));
        assertTrue(namespaced.contains("shenyu-prod.discovery"));
    }
}
