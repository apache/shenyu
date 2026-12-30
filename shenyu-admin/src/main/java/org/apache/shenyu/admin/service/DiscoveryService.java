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

import org.apache.shenyu.admin.exception.ValidFailException;
import org.apache.shenyu.admin.model.dto.DiscoveryDTO;
import org.apache.shenyu.admin.model.dto.DiscoveryHandlerDTO;
import org.apache.shenyu.admin.model.result.ConfigImportResult;
import org.apache.shenyu.admin.model.vo.DiscoveryVO;
import org.apache.shenyu.admin.service.configs.ConfigsImportContext;
import org.apache.shenyu.register.common.dto.DiscoveryConfigRegisterDTO;

import java.util.List;
import java.util.Objects;

public interface DiscoveryService {

    /**
     * the list of discovery type.
     *
     * @return the list of discovery type
     */
    List<String> typeEnums();

    /**
     * get the discovery by plugin and name.
     *
     * @param pluginName plugin name
     * @param level      level
     * @param namespaceId namespaceId
     * @return the discovery
     */
    DiscoveryVO discovery(String pluginName, String level, String namespaceId);

    /**
     * Look up a discovery definition with an optional selector or type scope.
     *
     * @param pluginName plugin name
     * @param level discovery level
     * @param namespaceId namespace ID
     * @param selectorId optional selector ID for selector-level lookup
     * @param discoveryType optional type for plugin-level lookup
     * @return the matching discovery or null
     */
    default DiscoveryVO discovery(final String pluginName, final String level, final String namespaceId,
                                  final String selectorId, final String discoveryType) {
        if (Objects.nonNull(selectorId) || Objects.nonNull(discoveryType)) {
            throw new ValidFailException("The configured discovery service does not support selectorId or discoveryType.");
        }
        return discovery(pluginName, level, namespaceId);
    }

    /**
     * Create or update string.
     *
     * @param discoveryDTO the discovery dto
     * @return the string
     */
    DiscoveryVO createOrUpdate(DiscoveryDTO discoveryDTO);


    /**
     * registerDiscoveryConfig.
     * <p>
     * shenyu-client create discovery .
     * </p>
     *
     * @param discoveryConfigRegisterDTO discoveryConfigRegisterDTO
     */
    void registerDiscoveryConfig(DiscoveryConfigRegisterDTO discoveryConfigRegisterDTO);


    /**
     * delete by id.
     *
     * @param discoveryId discoveryId
     * @param namespaceId namespaceId
     * @return msg
     */
    String delete(String discoveryId, String namespaceId);

    /**
     * Restore persisted external discovery subscriptions for this Admin.
     * The method name is retained for compatibility with the Eureka recovery hooks.
     *
     * @param async run off the cluster election thread
     */
    void startEurekaDiscovery(boolean async);

    /**
     * Relinquish external discovery subscriptions on shutdown or loss of leadership.
     */
    void stopEurekaDiscovery();

    /**
     * syncData.
     */
    void syncData();

    /**
     * Sync data by namespaceId.
     *
     * @param namespaceId the namespaceId
     */
    void syncDataByNamespaceId(String namespaceId);

    /**
     * list all vo.
     *
     * @return discovery vo
     */
    List<DiscoveryVO> listAllData();

    /**
     * list all vo.
     *
     * @param namespaceId namespaceId
     * @return discovery vo
     */
    List<DiscoveryVO> listAllDataByNamespaceId(String namespaceId);

    /**
     * findDiscoveryHandlerBySelectorId.
     *
     * @param selectorId selectorId
     * @return DiscoveryHandlerDTO
     */
    DiscoveryHandlerDTO findDiscoveryHandlerBySelectorId(String selectorId);


    /**
     * registerDefaultDiscovery.
     *
     * @param selectorId selectorId
     * @param pluginName pluginName
     * @param namespaceId namespaceId
     * @return the local discovery handler id, or null when a non-local discovery owns the selector
     */
    String registerDefaultDiscovery(String selectorId, String pluginName, String namespaceId);

    /**
     * Import discovery data list.
     *
     * @param discoveryList the discovery data
     * @return config import result
     */
    ConfigImportResult importData(List<DiscoveryDTO> discoveryList);

    /**
     * Import discovery data list.
     *
     * @param namespace the namespace
     * @param discoveryList the discovery data
     * @param context import context
     * @return config import result
     */
    ConfigImportResult importData(String namespace, List<DiscoveryDTO> discoveryList, ConfigsImportContext context);
}
