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

import com.github.pagehelper.PageInfo;
import jakarta.validation.Valid;
import jakarta.validation.constraints.NotNull;
import org.apache.shenyu.admin.aspect.annotation.RestApi;
import org.apache.shenyu.admin.listener.websocket.WebsocketCollector;
import org.apache.shenyu.admin.model.page.CommonPager;
import org.apache.shenyu.admin.model.page.PageCondition;
import org.apache.shenyu.admin.model.page.PageParameter;
import org.apache.shenyu.admin.model.query.InstanceQuery;
import org.apache.shenyu.admin.model.query.InstanceQueryCondition;
import org.apache.shenyu.admin.model.result.AdminResult;
import org.apache.shenyu.admin.model.result.ShenyuAdminResult;
import org.apache.shenyu.admin.model.vo.InstanceDiagnosticsVO;
import org.apache.shenyu.admin.model.vo.InstanceInfoVO;
import org.apache.shenyu.admin.service.InstanceInfoService;
import org.apache.shenyu.admin.service.MachineAccessPolicy;
import org.apache.shenyu.admin.service.NamespaceUserService;
import org.apache.shenyu.admin.service.PageService;
import org.apache.shenyu.admin.service.impl.InstanceCheckService;
import org.apache.shenyu.admin.service.impl.InstanceDiagnosticsService;
import org.apache.shenyu.admin.utils.ResultUtil;
import org.apache.shenyu.admin.utils.SessionUtil;
import org.apache.shenyu.admin.utils.ShenyuResultMessage;
import org.apache.shenyu.register.common.dto.InstanceBeatInfoDTO;
import org.apache.shiro.authz.UnauthorizedException;
import org.apache.shiro.authz.annotation.RequiresPermissions;
import org.springframework.util.CollectionUtils;
import org.springframework.validation.annotation.Validated;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestParam;

import java.util.List;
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

    private final NamespaceUserService namespaceUserService;

    public InstanceController(final InstanceInfoService instanceInfoService,
                              final InstanceCheckService instanceCheckService,
                              final InstanceDiagnosticsService instanceDiagnosticsService,
                              final MachineAccessPolicy machineAccessPolicy,
                              final NamespaceUserService namespaceUserService) {
        this.instanceInfoService = instanceInfoService;
        this.instanceCheckService = instanceCheckService;
        this.instanceDiagnosticsService = instanceDiagnosticsService;
        this.machineAccessPolicy = machineAccessPolicy;
        this.namespaceUserService = namespaceUserService;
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
    @GetMapping({"", "/list"})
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
            commonPager.getDataList().forEach(this::enrichInstanceTelemetry);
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
        enrichInstanceTelemetry(instanceInfoVO);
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
     * Read current Admin-local application status for a namespace's latest Divide rule update.
     *
     * @param namespaceId target namespace
     * @return latest observations if available
     */
    @GetMapping("/rule-application")
    @RequiresPermissions("system:instance:edit")
    public ShenyuAdminResult ruleApplication(@RequestParam("namespaceId") final String namespaceId) {
        if (!SessionUtil.isAdmin() && !Objects.requireNonNullElse(
                namespaceUserService.listNamespaceIdByUserId(SessionUtil.visitorId()), List.of()).contains(namespaceId)) {
            throw new UnauthorizedException("Current user is not a member of namespace " + namespaceId);
        }
        return ShenyuAdminResult.success(ShenyuResultMessage.QUERY_SUCCESS, WebsocketCollector.latestRuleApplication(namespaceId));
    }

    /**
     * receive beat.
     *
     * @param instanceBeatInfoDTO instanceBeatInfoDTO.
     * @return {@linkplain ShenyuAdminResult}
     */
    @PostMapping("/beat")
    public String beat(@Valid @RequestBody final InstanceBeatInfoDTO instanceBeatInfoDTO) {
        machineAccessPolicy.requireHeartbeat(instanceBeatInfoDTO.getNamespaceId());
        boolean accepted = instanceCheckService.handleBeatInfo(instanceBeatInfoDTO);
        return accepted ? ShenyuResultMessage.SUCCESS : ShenyuResultMessage.PARAMETER_ERROR;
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
    @PostMapping("list/search")
    public AdminResult<PageInfo<InstanceInfoVO>> search(@RequestBody @Validated final PageCondition<InstanceQueryCondition> pageCondition) {
        PageInfo<InstanceInfoVO> pageInfo = pageService().searchByPage(pageCondition);
        if (Objects.nonNull(pageInfo) && !CollectionUtils.isEmpty(pageInfo.getList())) {
            pageInfo.getList().forEach(this::enrichInstanceTelemetry);
        }
        return ResultUtil.ok(pageInfo, ShenyuResultMessage.QUERY_SUCCESS);
    }

    @Override
    @PostMapping("list/search/adaptor")
    public AdminResult<CommonPager<InstanceInfoVO>> searchAdaptor(
            @RequestBody @Validated final PageCondition<InstanceQueryCondition> pageCondition) {
        CommonPager<InstanceInfoVO> pager = pageService().searchByPageToPager(pageCondition);
        if (Objects.nonNull(pager) && !CollectionUtils.isEmpty(pager.getDataList())) {
            pager.getDataList().forEach(this::enrichInstanceTelemetry);
        }
        return ResultUtil.ok(pager, ShenyuResultMessage.QUERY_SUCCESS);
    }

    private void enrichInstanceTelemetry(final InstanceInfoVO instanceInfoVO) {
        if (Objects.isNull(instanceInfoVO)) {
            return;
        }
        String instanceKey = instanceCheckService.getInstanceKey(instanceInfoVO);
        InstanceInfoVO instanceHealthBeatInfo = instanceCheckService.getInstanceHealthBeatInfo(instanceKey);
        if (Objects.isNull(instanceHealthBeatInfo)) {
            if (instanceInfoVO.getLastHeartBeatTime() <= 0 && Objects.nonNull(instanceInfoVO.getDateUpdated())) {
                instanceInfoVO.setLastHeartBeatTime(instanceInfoVO.getDateUpdated().getTime());
            }
            if (Objects.nonNull(instanceInfoVO.getObservationTime())) {
                instanceInfoVO.setLastObservationAge(Math.max(0L, System.currentTimeMillis() - instanceInfoVO.getObservationTime()));
            }
        } else {
            instanceInfoVO.setLastHeartBeatTime(instanceHealthBeatInfo.getLastHeartBeatTime());
            instanceInfoVO.setInstanceState(instanceHealthBeatInfo.getInstanceState());
            instanceInfoVO.setDateUpdated(instanceHealthBeatInfo.getDateUpdated());
            instanceInfoVO.setBootId(instanceHealthBeatInfo.getBootId());
            instanceInfoVO.setReadinessStatus(instanceHealthBeatInfo.getReadinessStatus());
            instanceInfoVO.setReasonCode(instanceHealthBeatInfo.getReasonCode());
            instanceInfoVO.setObservationTime(instanceHealthBeatInfo.getObservationTime());
            Long obsTime = instanceHealthBeatInfo.getObservationTime();
            if (Objects.nonNull(obsTime)) {
                instanceInfoVO.setLastObservationAge(Math.max(0L, System.currentTimeMillis() - obsTime));
            } else {
                instanceInfoVO.setLastObservationAge(instanceHealthBeatInfo.getLastObservationAge());
            }
        }
    }

    @Override
    public PageService<InstanceQueryCondition, InstanceInfoVO> pageService() {
        return instanceInfoService;
    }
}
