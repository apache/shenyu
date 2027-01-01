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

import org.apache.shenyu.admin.model.vo.NamespacePluginVO;
import org.apache.shenyu.admin.service.permission.NamespacePermissionResolver;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.springframework.stereotype.Service;

import static org.apache.shenyu.admin.service.permission.NamespacePermissionResolver.persistedNamespaceOf;

/**
 * Runs the plugin syncs a user asks for, once the user is permitted to modify plugins in the namespace synced.
 *
 * <p>{@link SyncDataService} itself is not checked: the gateways that connect and the configuration import
 * call it without a user to authorize.
 */
@Service
public class NamespacePluginSyncService {

    private static final String MODIFY_PERMISSION = "system:plugin:modify";

    private final SyncDataService syncDataService;

    private final NamespacePluginService namespacePluginService;

    private final NamespacePermissionResolver namespacePermissionResolver;

    public NamespacePluginSyncService(final SyncDataService syncDataService,
                                      final NamespacePluginService namespacePluginService,
                                      final NamespacePermissionResolver namespacePermissionResolver) {
        this.syncDataService = syncDataService;
        this.namespacePluginService = namespacePluginService;
        this.namespacePermissionResolver = namespacePermissionResolver;
    }

    /**
     * Sync all the data of the namespace.
     *
     * @param namespaceId namespace id
     * @return whether the sync succeeded
     */
    public boolean syncAll(final String namespaceId) {
        namespacePermissionResolver.requirePermission(namespaceId, MODIFY_PERMISSION);
        return syncDataService.syncAllByNamespaceId(DataEventTypeEnum.REFRESH, namespaceId);
    }

    /**
     * Sync the plugin of a namespace with its selectors and rules.
     *
     * @param id namespace plugin relation id
     * @return whether the sync succeeded
     */
    public boolean syncPluginData(final String id) {
        final NamespacePluginVO namespacePluginVO = namespacePluginService.findById(id);
        // a relation that does not exist has no namespace, which leaves only the grant of a global role to permit the request
        namespacePermissionResolver.requirePermission(persistedNamespaceOf(namespacePluginVO, NamespacePluginVO::getNamespaceId), MODIFY_PERMISSION);
        return syncDataService.syncPluginData(id);
    }
}
