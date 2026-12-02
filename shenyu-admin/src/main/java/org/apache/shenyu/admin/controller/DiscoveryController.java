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

package org.apache.shenyu.admin.controller;

import org.apache.shenyu.admin.aspect.annotation.RestApi;
import org.apache.shenyu.admin.exception.ValidFailException;
import org.apache.shenyu.admin.mapper.NamespaceMapper;
import org.apache.shenyu.admin.model.dto.DiscoveryDTO;
import org.apache.shenyu.admin.model.result.ShenyuAdminResult;
import org.apache.shenyu.admin.model.vo.DiscoveryVO;
import org.apache.shenyu.admin.service.DiscoveryService;
import org.apache.shenyu.admin.utils.ShenyuResultMessage;
import org.apache.shenyu.admin.validation.annotation.Existed;
import org.apache.shiro.authz.annotation.RequiresPermissions;
import org.springframework.http.HttpStatus;
import org.springframework.web.bind.annotation.DeleteMapping;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestParam;

import jakarta.validation.Valid;

import java.util.Objects;

/**
 * this is discovery controller.
 */
@RestApi("/discovery")
public class DiscoveryController {

    private final DiscoveryService discoveryService;

    public DiscoveryController(final DiscoveryService discoveryService) {
        this.discoveryService = discoveryService;
    }

    /**
     * Discovery type enums API.
     *
     * @return {@linkplain ShenyuAdminResult}
     */
    @GetMapping("/typeEnums")
    public ShenyuAdminResult typeEnums() {
        return ShenyuAdminResult.success(ShenyuResultMessage.SUCCESS, discoveryService.typeEnums());
    }

    /**
     * Query discovery by plugin, level and namespace, optionally narrowing the lookup.
     *
     * @param pluginName plugin name
     * @param level      level
     * @param namespaceId namespaceId
     * @param selectorId optional regular selector ID for level 0
     * @param discoveryType optional discovery type for level 1
     * @return {@link org.apache.shenyu.admin.model.vo.DiscoveryVO}
     */
    @GetMapping
    public ShenyuAdminResult discovery(final String pluginName, final String level, final String namespaceId,
                                       @RequestParam(value = "selectorId", required = false) final String selectorId,
                                       @RequestParam(value = "discoveryType", required = false) final String discoveryType) {
        try {
            DiscoveryVO discovery = Objects.isNull(selectorId) && Objects.isNull(discoveryType)
                    ? discoveryService.discovery(pluginName, level, namespaceId)
                    : discoveryService.discovery(pluginName, level, namespaceId, selectorId, discoveryType);
            return ShenyuAdminResult.success(ShenyuResultMessage.SUCCESS, discovery);
        } catch (ValidFailException ex) {
            return ShenyuAdminResult.error(HttpStatus.BAD_REQUEST.value(), ex.getMessage());
        }
    }

    /**
     * Insert or update a standalone discovery.
     * When editing a discovery from {@code GET /discovery}, map {@code discoveryName} to {@code name}
     * and {@code discoveryType} to {@code type} in the write DTO.
     * Omit {@code discoveryHandler} and {@code discoveryRel} from the write DTO.
     * Use {@code POST /proxy-selector/binding} to create a selector discovery binding.
     *
     * @param discoveryDTO {@link DiscoveryDTO}
     * @return the saved discovery, or HTTP 400 when the request includes nested binding data
     */
    @PostMapping("/insertOrUpdate")
    @RequiresPermissions("system:plugin:edit")
    public ShenyuAdminResult createOrUpdate(@Valid @RequestBody final DiscoveryDTO discoveryDTO) {
        return ShenyuAdminResult.success(ShenyuResultMessage.SUCCESS, discoveryService.createOrUpdate(discoveryDTO));
    }

    /**
     * delete by id.
     *
     * @param discoveryId discoveryId
     * @param namespaceId namespaceId
     * @return {@linkplain ShenyuAdminResult}
     */
    @DeleteMapping("/{discoveryId}")
    @RequiresPermissions("system:plugin:delete")
    public ShenyuAdminResult delete(@PathVariable("discoveryId") final String discoveryId,
                                    @Existed(message = "namespaceId is not existed", provider = NamespaceMapper.class)
                                    @RequestParam("namespaceId") final String namespaceId) {
        return ShenyuAdminResult.success(ShenyuResultMessage.SUCCESS, discoveryService.delete(discoveryId, namespaceId));
    }

}
