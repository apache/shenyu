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

import io.kubernetes.client.openapi.models.V1ServiceBackendPort;
import org.apache.shenyu.k8s.common.IngressBackendPort;
import org.apache.shenyu.k8s.common.ServiceIngressRelation;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link ServiceIngressCache}.
 */
public final class ServiceIngressCacheTest {

    private static final String SVC_NS = "svc-ingress-cache-test-ns";

    private static final String SVC_NAME = "backend-svc";

    private final ServiceIngressCache cache = ServiceIngressCache.getInstance();

    @AfterEach
    public void tearDown() {
        cache.removeAllIngressName(SVC_NS, SVC_NAME);
    }

    @Test
    public void testPutReplacesSameIngressPortWithoutDuplicatingRelation() {
        assertSame(cache, ServiceIngressCache.getInstance());
        assertTrue(cache.getIngressName(SVC_NS, SVC_NAME).isEmpty());

        IngressBackendPort port80 = IngressBackendPort.from(new V1ServiceBackendPort().number(80));
        IngressBackendPort port8080 = IngressBackendPort.from(new V1ServiceBackendPort().number(8080));
        ServiceIngressRelation first = new ServiceIngressRelation("app-ns", "ing-1", port80);
        ServiceIngressRelation second = new ServiceIngressRelation("app-ns", "ing-2", port80);
        ServiceIngressRelation updatedFirst = new ServiceIngressRelation("app-ns", "ing-1", port8080);

        cache.putIngressName(SVC_NS, SVC_NAME, first);
        cache.putIngressName(SVC_NS, SVC_NAME, second);
        cache.putIngressName(SVC_NS, SVC_NAME, updatedFirst);

        assertEquals(List.of(second, updatedFirst), cache.getIngressName(SVC_NS, SVC_NAME));
    }

    @Test
    public void testRemoveSpecifiedAndRemoveAllRelations() {
        cache.removeSpecifiedIngressName(SVC_NS, SVC_NAME, "app-ns", "missing");

        ServiceIngressRelation first = new ServiceIngressRelation("app-ns", "ing-1", null);
        ServiceIngressRelation second = new ServiceIngressRelation("app-ns", "ing-2", null);
        cache.putIngressName(SVC_NS, SVC_NAME, first);
        cache.putIngressName(SVC_NS, SVC_NAME, second);

        cache.removeSpecifiedIngressName(SVC_NS, SVC_NAME, "app-ns", "ing-1");
        assertEquals(List.of(second), cache.getIngressName(SVC_NS, SVC_NAME));

        assertEquals(List.of(second), cache.removeAllIngressName(SVC_NS, SVC_NAME));
        assertTrue(cache.getIngressName(SVC_NS, SVC_NAME).isEmpty());
        assertNull(cache.removeAllIngressName(SVC_NS, SVC_NAME));
    }

    @Test
    public void testKeysWithHyphensDoNotCollideAcrossNamespaces() {
        ServiceIngressRelation first = new ServiceIngressRelation("ns-a", "ing-1", null);
        ServiceIngressRelation second = new ServiceIngressRelation("ns", "ing-2", null);
        try {
            cache.putIngressName("ns-a", "b", first);
            cache.putIngressName("ns", "a-b", second);

            assertEquals(List.of(first), cache.getIngressName("ns-a", "b"));
            assertEquals(List.of(second), cache.getIngressName("ns", "a-b"));

            cache.removeSpecifiedIngressName("ns-a", "b", "ns-a", "ing-1");
            assertTrue(cache.getIngressName("ns-a", "b").isEmpty());
            assertEquals(List.of(second), cache.getIngressName("ns", "a-b"));
        } finally {
            cache.removeAllIngressName("ns-a", "b");
            cache.removeAllIngressName("ns", "a-b");
        }
    }
}
