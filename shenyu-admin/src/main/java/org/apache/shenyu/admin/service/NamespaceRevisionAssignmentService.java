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

package org.apache.shenyu.admin.service;

import org.apache.shenyu.common.dto.NamespaceConfigRevision;

import java.util.Optional;

/**
 * Publication scope and the durable assignment used for WebSocket reconciliation.
 */
public interface NamespaceRevisionAssignmentService {

    /**
     * Check whether ordinary Rewrite edits belong to a publication draft.
     *
     * @param namespaceId namespace
     * @return whether the namespace is enrolled
     */
    boolean isRevisionManaged(String namespaceId);

    /**
     * Resolve only the version explicitly assigned to this participating instance.
     *
     * @param namespaceId namespace
     * @param targetId stable gateway identity
     * @return assigned complete snapshot, if available
     */
    Optional<NamespaceConfigRevision> findAssignedRevision(String namespaceId, String targetId);
}
