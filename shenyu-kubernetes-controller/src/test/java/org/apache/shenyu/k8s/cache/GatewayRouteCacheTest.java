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

package org.apache.shenyu.k8s.cache;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link GatewayRouteCache}.
 */
public final class GatewayRouteCacheTest {

    private final GatewayRouteCache cache = GatewayRouteCache.getInstance();

    @BeforeEach
    public void setUp() {
        cache.clear();
    }

    @AfterEach
    public void tearDown() {
        cache.clear();
    }

    @Test
    public void testGetInstanceReturnsSingletonAndStoresSelectorsPerPlugin() {
        assertSame(cache, GatewayRouteCache.getInstance());
        assertNull(cache.getRouteSelectors("app-ns", "route-1", "divide"));

        List<String> selectors = List.of("sel-1", "sel-2");
        cache.putRouteSelectors("app-ns", "route-1", "divide", selectors);

        assertEquals(selectors, cache.getRouteSelectors("app-ns", "route-1", "divide"));
        assertNull(cache.getRouteSelectors("app-ns", "route-1", "rewrite"));
        assertEquals(selectors, cache.removeRouteSelectors("app-ns", "route-1", "divide"));
        assertNull(cache.getRouteSelectors("app-ns", "route-1", "divide"));
    }

    @Test
    public void testBindRouteToGatewayMergesListenersAndTracksReverseLookup() {
        assertNull(cache.getRoutesByGateway("gw-ns", "gw-1"));
        assertTrue(cache.getRoutesByListener("gw-ns", "gw-1", "http").isEmpty());
        assertNull(cache.getGatewaysForRoute("app-ns", "route-1"));

        cache.bindRouteToGateway("gw-ns", "gw-1", Set.of("http"), "app-ns", "route-1");
        cache.bindRouteToGateway("gw-ns", "gw-1", Set.of("https"), "app-ns", "route-1");
        cache.bindRouteToGateway("gw-ns", "gw-1", Set.of("http"), "app-ns", "route-2");
        cache.bindRouteToGateway("gw-ns", "gw-2", Set.of("http"), "app-ns", "route-1");

        assertEquals(Set.of("app-ns/route-1", "app-ns/route-2"), cache.getRoutesByGateway("gw-ns", "gw-1"));
        assertEquals(Set.of("app-ns/route-1", "app-ns/route-2"), cache.getRoutesByListener("gw-ns", "gw-1", "http"));
        assertEquals(Set.of("app-ns/route-1"), cache.getRoutesByListener("gw-ns", "gw-1", "https"));
        assertTrue(cache.getRoutesByListener("gw-ns", "gw-1", "other").isEmpty());
        assertEquals(Set.of("gw-ns/gw-1", "gw-ns/gw-2"), cache.getGatewaysForRoute("app-ns", "route-1"));
    }

    @Test
    public void testRemoveRouteBindingAndRemoveRoutesByGateway() {
        cache.bindRouteToGateway("gw-ns", "gw-1", Set.of("http"), "app-ns", "route-1");
        cache.bindRouteToGateway("gw-ns", "gw-1", Set.of("http"), "app-ns", "route-2");
        cache.bindRouteToGateway("gw-ns", "gw-2", Set.of("http"), "app-ns", "route-1");

        cache.removeRouteGatewayBinding("app-ns", "route-1");

        assertNull(cache.getGatewaysForRoute("app-ns", "route-1"));
        assertEquals(Set.of("app-ns/route-2"), cache.getRoutesByGateway("gw-ns", "gw-1"));
        assertNull(cache.getRoutesByGateway("gw-ns", "gw-2"));
        assertNull(cache.removeRoutesByGateway("gw-ns", "gw-2"));

        assertEquals(Set.of("app-ns/route-2"), cache.removeRoutesByGateway("gw-ns", "gw-1"));
        assertNull(cache.getRoutesByGateway("gw-ns", "gw-1"));
    }
}
