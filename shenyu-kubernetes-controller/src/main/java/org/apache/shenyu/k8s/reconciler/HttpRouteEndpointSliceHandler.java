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

import io.kubernetes.client.extended.controller.reconciler.Request;
import io.kubernetes.client.extended.workqueue.RateLimitingQueue;
import io.kubernetes.client.informer.ResourceEventHandler;
import io.kubernetes.client.informer.SharedIndexInformer;
import io.kubernetes.client.openapi.models.V1EndpointSlice;
import io.kubernetes.client.openapi.models.V1ObjectMeta;
import io.kubernetes.client.util.generic.dynamic.DynamicKubernetesObject;
import org.apache.shenyu.k8s.common.GatewayApiConstants;

import java.util.Map;
import java.util.Objects;

/** Bridges EndpointSlice events to HTTPRoute reconciliation through the referenced Service name. */
public final class HttpRouteEndpointSliceHandler extends HttpRouteBackendHandler implements ResourceEventHandler<V1EndpointSlice> {

    public HttpRouteEndpointSliceHandler(final SharedIndexInformer<DynamicKubernetesObject> httpRouteInformer,
                                         final RateLimitingQueue<Request> httpRouteWorkQueue) {
        super(httpRouteInformer, httpRouteWorkQueue);
    }

    @Override
    public void onAdd(final V1EndpointSlice slice) {
        enqueueForSlice(metadataOf(slice));
    }

    @Override
    public void onUpdate(final V1EndpointSlice oldSlice, final V1EndpointSlice newSlice) {
        V1ObjectMeta previous = metadataOf(oldSlice);
        V1ObjectMeta current = metadataOf(newSlice);
        enqueueForSlice(previous);
        // A relabelled slice can drop the old Service (or add a new one): both Services need a requeue.
        if (!sameService(previous, current)) {
            enqueueForSlice(current);
        }
    }

    @Override
    public void onDelete(final V1EndpointSlice slice, final boolean unknownState) {
        enqueueForSlice(metadataOf(slice));
    }

    private void enqueueForSlice(final V1ObjectMeta metadata) {
        if (Objects.isNull(metadata)) {
            return;
        }
        enqueueAffectedRoutes(namespaceOf(metadata), serviceNameOf(metadata));
    }

    private static V1ObjectMeta metadataOf(final V1EndpointSlice slice) {
        return Objects.isNull(slice) ? null : slice.getMetadata();
    }

    private static String serviceNameOf(final V1ObjectMeta metadata) {
        Map<String, String> labels = Objects.isNull(metadata) ? null : metadata.getLabels();
        return Objects.isNull(labels) ? null : labels.get(GatewayApiConstants.ENDPOINT_SLICE_SERVICE_LABEL);
    }

    private static boolean sameService(final V1ObjectMeta left, final V1ObjectMeta right) {
        String leftService = serviceNameOf(left);
        return Objects.nonNull(leftService) && leftService.equals(serviceNameOf(right))
                && Objects.equals(namespaceOf(left), namespaceOf(right));
    }
}
