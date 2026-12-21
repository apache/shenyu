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

import jakarta.validation.Valid;
import jakarta.validation.constraints.NotNull;
import org.apache.shenyu.admin.aspect.annotation.RestApi;
import org.apache.shenyu.register.common.dto.InstanceBeatInfoDTO;
import org.apache.shenyu.register.common.protocol.RegistrationLeaseProtocol;
import org.apache.shenyu.register.common.protocol.RegistrationProtocol;
import org.apache.shenyu.admin.model.page.CommonPager;
import org.apache.shenyu.admin.model.page.PageParameter;
import org.apache.shenyu.admin.model.query.InstanceQuery;
import org.apache.shenyu.admin.model.query.InstanceQueryCondition;
import org.apache.shenyu.admin.model.result.ShenyuAdminResult;
import org.apache.shenyu.admin.model.vo.InstanceDiagnosticsVO;
import org.apache.shenyu.admin.model.vo.InstanceInfoVO;
import org.apache.shenyu.admin.service.InstanceInfoService;
import org.apache.shenyu.admin.service.MachineAccessPolicy;
import org.apache.shenyu.admin.service.PageService;
import org.apache.shenyu.admin.service.impl.InstanceCheckService;
import org.apache.shenyu.admin.service.impl.InstanceDiagnosticsService;
import org.apache.shenyu.admin.utils.ShenyuResultMessage;
import org.apache.shiro.authz.annotation.RequiresPermissions;
import org.springframework.util.CollectionUtils;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestHeader;
import org.springframework.web.bind.annotation.RequestParam;

import java.util.Arrays;
import java.util.Objects;

/**
 * this is instance controller.
 */
@RestApi("/instance")
public class InstanceController implements PagedController<InstanceQueryCondition, InstanceInfoVO> {

    private final InstanceInfoService instanceInfoService;

    private final InstanceCheckService instanceCheckService;

    private final InstanceDiagnosticsService instanceDiagnosticsService;

    private final MachineAccessPolicy machineAccessPolicy;

    public InstanceController(final InstanceInfoService instanceInfoService,
                              final InstanceCheckService instanceCheckService,
                              final InstanceDiagnosticsService instanceDiagnosticsService,
                              final MachineAccessPolicy machineAccessPolicy) {
        this.instanceInfoService = instanceInfoService;
        this.instanceCheckService = instanceCheckService;
        this.instanceDiagnosticsService = instanceDiagnosticsService;
        this.machineAccessPolicy = machineAccessPolicy;
    }

    /**
     * query instance info.
     *
     * @param instanceType instance type.
     * @param instanceIp   instance ip.
     * @param instancePort instance port.
     * @param namespaceId  namespace id.
     * @param currentPage  current page.
     * @param pageSize     page size.
     * @return {@linkplain ShenyuAdminResult}
     */
    @GetMapping
    public ShenyuAdminResult queryPlugins(@RequestParam(name = "instanceType", required = false) final String instanceType,
                                          @RequestParam(name = "instanceIp", required = false) final String instanceIp,
                                          @RequestParam(name = "instancePort", required = false) final String instancePort,
                                          @RequestParam(name = "namespaceId") final String namespaceId,
                                          @NotNull @RequestParam(name = "currentPage") final Integer currentPage,
                                          @NotNull @RequestParam(name = "pageSize") final Integer pageSize) {
        CommonPager<InstanceInfoVO> commonPager = instanceInfoService.listByPage(
                new InstanceQuery(
                        new PageParameter(currentPage, pageSize),
                        instanceType,
                        instanceIp,
                        instancePort,
                        namespaceId
                )
        );
        if (!CollectionUtils.isEmpty(commonPager.getDataList())) {
            commonPager.getDataList().forEach(instanceInfoVO -> {
                String instanceKey = instanceCheckService.getInstanceKey(instanceInfoVO);
                InstanceInfoVO instanceHealthBeatInfo = instanceCheckService.getInstanceHealthBeatInfo(instanceKey);
                if (Objects.isNull(instanceHealthBeatInfo)) {
                    if (instanceInfoVO.getLastHeartBeatTime() <= 0 && Objects.nonNull(instanceInfoVO.getDateUpdated())) {
                        instanceInfoVO.setLastHeartBeatTime(instanceInfoVO.getDateUpdated().getTime());
                    }
                } else {
                    instanceInfoVO.setLastHeartBeatTime(instanceHealthBeatInfo.getLastHeartBeatTime());
                    instanceInfoVO.setInstanceState(instanceHealthBeatInfo.getInstanceState());
                    instanceInfoVO.setDateUpdated(instanceHealthBeatInfo.getDateUpdated());
                }
            });
        }
        return ShenyuAdminResult.success(ShenyuResultMessage.QUERY_SUCCESS, commonPager);
    }

    /**
     * detail instance info.
     *
     * @param id instance id.
     * @return {@linkplain ShenyuAdminResult}
     */
    @GetMapping("/{id}")
    @RequiresPermissions("system:instance:edit")
    public ShenyuAdminResult detailInstanceInfo(@PathVariable("id") final String id) {
        InstanceInfoVO instanceInfoVO = instanceInfoService.findById(id);
        return ShenyuAdminResult.success(ShenyuResultMessage.DETAIL_SUCCESS, instanceInfoVO);
    }

    /**
     * instance diagnostics: correlation metadata and navigation links to the
     * operator-configured metrics, logs and trace backends.
     *
     * @param id        instance id.
     * @param startTime optional time window start, epoch millis.
     * @param endTime   optional time window end, epoch millis.
     * @return {@linkplain ShenyuAdminResult}
     */
    @GetMapping("/{id}/diagnostics")
    @RequiresPermissions("system:instance:edit")
    public ShenyuAdminResult instanceDiagnostics(@PathVariable("id") final String id,
                                                 @RequestParam(name = "startTime", required = false) final Long startTime,
                                                 @RequestParam(name = "endTime", required = false) final Long endTime) {
        InstanceDiagnosticsVO diagnosticsVO = instanceDiagnosticsService.getInstanceDiagnostics(id, startTime, endTime);
        if (Objects.isNull(diagnosticsVO)) {
            return ShenyuAdminResult.error(ShenyuResultMessage.NOT_FOUND_EXCEPTION);
        }
        return ShenyuAdminResult.success(ShenyuResultMessage.QUERY_SUCCESS, diagnosticsVO);
    }

    /**
     * receive beat. Legacy v1 callers get the exact legacy plain-text response; a
     * caller that advertises the {@code registration-lease-v1} capability receives a
     * structured lease response instead.
     *
     * @param capabilities the client capability header, may be absent
     * @param instanceBeatInfoDTO instanceBeatInfoDTO.
     * @return the legacy status string, or a structured lease response
     */
    @PostMapping("/beat")
    public Object beat(@RequestHeader(name = RegistrationProtocol.CAPABILITIES_HEADER, required = false)
                       final String capabilities,
                       @Valid @RequestBody final InstanceBeatInfoDTO instanceBeatInfoDTO) {
        machineAccessPolicy.requireHeartbeat(instanceBeatInfoDTO.getNamespaceId());
        if (presentsLeaseCapability(capabilities)) {
            return instanceCheckService.handleLeaseBeat(instanceBeatInfoDTO);
        }
        boolean accepted = instanceCheckService.handleBeatInfo(instanceBeatInfoDTO);
        return accepted ? ShenyuResultMessage.SUCCESS : ShenyuResultMessage.PARAMETER_ERROR;
    }

    private boolean presentsLeaseCapability(final String capabilities) {
        if (Objects.isNull(capabilities) || capabilities.isBlank()) {
            return false;
        }
        return Arrays.stream(capabilities.split(","))
                .anyMatch(token -> RegistrationLeaseProtocol.CAPABILITY.equals(token.trim()));
    }

    /**
     * visual instance info.
     *
     * @param namespaceId namespace id.
     * @return {@linkplain ShenyuAdminResult}
     */
    @GetMapping("/analysis/{namespaceId}")
    public ShenyuAdminResult getInstanceDataVisual(@PathVariable("namespaceId") final String namespaceId) {
        return ShenyuAdminResult.success(ShenyuResultMessage.QUERY_SUCCESS, instanceCheckService.getInstanceDataVisual(namespaceId));
    }


    @Override
    public PageService<InstanceQueryCondition, InstanceInfoVO> pageService() {
        return instanceInfoService;
    }
}
