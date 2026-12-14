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

package org.apache.shenyu.k8s.reconciler;

import com.google.gson.JsonParser;
import io.kubernetes.client.extended.controller.reconciler.Request;
import io.kubernetes.client.extended.controller.reconciler.Result;
import io.kubernetes.client.extended.workqueue.RateLimitingQueue;
import io.kubernetes.client.informer.SharedIndexInformer;
import io.kubernetes.client.informer.cache.Indexer;
import io.kubernetes.client.util.generic.dynamic.DynamicKubernetesObject;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link ReferenceGrantReconciler}.
 */
public final class ReferenceGrantReconcilerTest {

    @Test
    @SuppressWarnings("unchecked")
    public void testRequeuesOnlyCrossNamespaceRoutesReferencingGrantNamespace() {
        DynamicKubernetesObject sameNamespace = route("backend-ns", "same-ns-route",
                "\"parentRefs\":[{\"namespace\":\"backend-ns\"}]");
        DynamicKubernetesObject parentRefMatch = route("route-ns", "via-parent-ref",
                "\"parentRefs\":[\"ignored\",{\"namespace\":\"backend-ns\"}]");
        DynamicKubernetesObject backendRefMatch = route("route-ns", "via-backend-ref",
                "\"rules\":[\"ignored\",{\"backendRefs\":[\"ignored\",{\"namespace\":\"backend-ns\"}]}]");
        DynamicKubernetesObject unrelatedRoute = route("route-ns", "unrelated",
                "\"parentRefs\":[{\"namespace\":\"other-ns\"}],\"rules\":[{\"backendRefs\":[{\"namespace\":\"other-ns\"}]}]");
        DynamicKubernetesObject noSpec = new DynamicKubernetesObject(JsonParser.parseString(
                "{\"metadata\":{\"namespace\":\"route-ns\",\"name\":\"no-spec\"}}").getAsJsonObject());

        Indexer<DynamicKubernetesObject> indexer = mock(Indexer.class);
        when(indexer.list()).thenReturn(List.of(sameNamespace, parentRefMatch, backendRefMatch, unrelatedRoute, noSpec));
        SharedIndexInformer<DynamicKubernetesObject> informer = mock(SharedIndexInformer.class);
        when(informer.getIndexer()).thenReturn(indexer);
        RateLimitingQueue<Request> queue = mock(RateLimitingQueue.class);

        Result result = new ReferenceGrantReconciler(informer, queue).reconcile(new Request("backend-ns", "allow-routes"));

        assertFalse(result.isRequeue());
        verify(queue).add(new Request("route-ns", "via-parent-ref"));
        verify(queue).add(new Request("route-ns", "via-backend-ref"));
        verify(queue, never()).add(new Request("backend-ns", "same-ns-route"));
        verify(queue, never()).add(new Request("route-ns", "unrelated"));
        verify(queue, never()).add(new Request("route-ns", "no-spec"));
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testReconcileRequestsRetryWhenListingFails() {
        Indexer<DynamicKubernetesObject> indexer = mock(Indexer.class);
        when(indexer.list()).thenThrow(new IllegalStateException("indexer unavailable"));
        SharedIndexInformer<DynamicKubernetesObject> informer = mock(SharedIndexInformer.class);
        when(informer.getIndexer()).thenReturn(indexer);
        RateLimitingQueue<Request> queue = mock(RateLimitingQueue.class);

        Result result = new ReferenceGrantReconciler(informer, queue).reconcile(new Request("backend-ns", "grant-1"));

        assertTrue(result.isRequeue());
        verify(queue, never()).add(any());
    }

    private static DynamicKubernetesObject route(final String namespace, final String name, final String specBody) {
        String json = String.format("{\"metadata\":{\"namespace\":\"%s\",\"name\":\"%s\"},\"spec\":{%s}}",
                namespace, name, specBody);
        return new DynamicKubernetesObject(JsonParser.parseString(json).getAsJsonObject());
    }
}
