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

package org.apache.shenyu.client.core.register;

import org.apache.shenyu.register.common.dto.URIRegisterDTO;

/**
 * Snapshot of the six fields used to enqueue a local URI once across API discoveries.
 * The scheme is an attribute of the selected client configuration at this stage.
 */
public record UriIdentity(String namespaceId, String rpcType, String appName, String contextPath, String host, int port) {

    /**
     * Capture the registration without mutable event and instance data.
     *
     * @param uri the local registration
     * @return its instance identity
     */
    public static UriIdentity from(final URIRegisterDTO uri) {
        return new UriIdentity(uri.getNamespaceId(), uri.getRpcType(), uri.getAppName(), uri.getContextPath(), uri.getHost(), uri.getPort());
    }
}
