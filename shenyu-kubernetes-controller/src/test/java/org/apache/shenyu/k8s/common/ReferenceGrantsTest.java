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

import com.google.gson.JsonParser;
import io.kubernetes.client.informer.cache.Lister;
import io.kubernetes.client.util.generic.dynamic.DynamicKubernetesObject;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link ReferenceGrants}.
 */
public final class ReferenceGrantsTest {

    @Test
    public void testEmptyOrMalformedGrantsDenyReference() {
        Lister<DynamicKubernetesObject> emptyLister = listerFor("backend-ns", List.of());
        assertFalse(ReferenceGrants.isGranted(emptyLister, "backend-ns", "route-ns", "", "Service", "svc-a"));

        DynamicKubernetesObject noSpec = grant("{}");
        DynamicKubernetesObject noFrom = grant("{\"spec\":{\"to\":[{\"group\":\"\",\"kind\":\"Service\"}]}}");
        DynamicKubernetesObject noTo = grant("{\"spec\":{\"from\":[{\"group\":\"gateway.networking.k8s.io\","
                + "\"kind\":\"HTTPRoute\",\"namespace\":\"route-ns\"}]}}");
        Lister<DynamicKubernetesObject> malformedLister = listerFor("backend-ns", List.of(noSpec, noFrom, noTo));
        assertFalse(ReferenceGrants.isGranted(malformedLister, "backend-ns", "route-ns", "", "Service", "svc-a"));
    }

    @Test
    public void testGrantWithoutToNameAllowsAnyResourceOfMatchingGroupAndKind() {
        DynamicKubernetesObject wildcardGrant = grant("{\"spec\":{"
                + "\"from\":[{\"group\":\"gateway.networking.k8s.io\",\"kind\":\"HTTPRoute\",\"namespace\":\"route-ns\"}],"
                + "\"to\":[{\"group\":\"\",\"kind\":\"Service\"}]"
                + "}}");
        Lister<DynamicKubernetesObject> lister = listerFor("backend-ns", List.of(wildcardGrant));

        assertTrue(ReferenceGrants.isGranted(lister, "backend-ns", "route-ns", "", "Service", "any-svc"));
        assertTrue(ReferenceGrants.isGranted(lister, "backend-ns", "route-ns", "", "Service", null));
        assertFalse(ReferenceGrants.isGranted(lister, "backend-ns", "other-ns", "", "Service", "any-svc"));
        assertFalse(ReferenceGrants.isGranted(lister, "backend-ns", "route-ns", "apps", "Service", "any-svc"));
        assertFalse(ReferenceGrants.isGranted(lister, "backend-ns", "route-ns", "", "Secret", "any-svc"));
    }

    @Test
    public void testGrantWithToNameRestrictsToNamedResourceAndEvaluatesAllGrants() {
        DynamicKubernetesObject wrongFromKind = grant("{\"spec\":{"
                + "\"from\":[{\"group\":\"gateway.networking.k8s.io\",\"kind\":\"TCPRoute\",\"namespace\":\"route-ns\"}],"
                + "\"to\":[{\"group\":\"\",\"kind\":\"Service\",\"name\":\"svc-a\"}]"
                + "}}");
        DynamicKubernetesObject namedGrant = grant("{\"spec\":{"
                + "\"from\":[{\"group\":\"gateway.networking.k8s.io\",\"kind\":\"HTTPRoute\",\"namespace\":\"route-ns\"}],"
                + "\"to\":[{\"group\":\"\",\"kind\":\"Service\",\"name\":\"svc-a\"}]"
                + "}}");
        Lister<DynamicKubernetesObject> lister = listerFor("backend-ns", List.of(wrongFromKind, namedGrant));

        assertTrue(ReferenceGrants.isGranted(lister, "backend-ns", "route-ns", "", "Service", "svc-a"));
        assertFalse(ReferenceGrants.isGranted(lister, "backend-ns", "route-ns", "", "Service", "svc-b"));
        assertFalse(ReferenceGrants.isGranted(lister, "backend-ns", "route-ns", "", "Service", null));
    }

    @SuppressWarnings("unchecked")
    private static Lister<DynamicKubernetesObject> listerFor(final String namespace,
                                                             final List<DynamicKubernetesObject> grants) {
        Lister<DynamicKubernetesObject> root = mock(Lister.class);
        Lister<DynamicKubernetesObject> namespaced = mock(Lister.class);
        when(root.namespace(namespace)).thenReturn(namespaced);
        when(namespaced.list()).thenReturn(grants);
        return root;
    }

    private static DynamicKubernetesObject grant(final String json) {
        return new DynamicKubernetesObject(JsonParser.parseString(json).getAsJsonObject());
    }
}
