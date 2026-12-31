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

import io.kubernetes.client.openapi.models.V1IngressServiceBackend;
import org.apache.commons.lang3.StringUtils;

import java.util.Objects;

/**
 * Immutable Kubernetes Service backend identity declared by an Ingress path or default backend.
 *
 * @param serviceName Kubernetes Service name
 * @param port raw declared backend port, may be null
 */
public record BackendTarget(String serviceName, IngressBackendPort port) {

    /**
     * Build a backend target from an Ingress Service backend reference.
     *
     * @param backend Ingress Service backend, may be null
     * @return backend target, or null when the backend or Service name is absent
     */
    public static BackendTarget from(final V1IngressServiceBackend backend) {
        if (Objects.isNull(backend) || StringUtils.isBlank(backend.getName())) {
            return null;
        }
        return new BackendTarget(backend.getName(), IngressBackendPort.from(backend.getPort()));
    }
}
