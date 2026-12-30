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

package org.apache.shenyu.admin.model.entity;

import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * Tests {@link DiscoveryDO} constructor field assignment.
 */
final class DiscoveryDOTest {

    @Test
    void sixArgumentConstructorKeepsDiscoveryLevel() {
        DiscoveryDO discovery = new DiscoveryDO("a", "local", "expected", "server", "plugin", "{}");
        assertEquals("a", discovery.getDiscoveryName());
        assertEquals("local", discovery.getDiscoveryType());
        assertEquals("expected", discovery.getDiscoveryLevel());
        assertEquals("server", discovery.getServerList());
        assertEquals("plugin", discovery.getPluginName());
        assertEquals("{}", discovery.getProps());
    }

    @Test
    void sixArgumentConstructorKeepsNullDiscoveryLevel() {
        DiscoveryDO discovery = new DiscoveryDO("a", "local", null, "server", "plugin", "{}");
        assertNull(discovery.getDiscoveryLevel());
    }
}
