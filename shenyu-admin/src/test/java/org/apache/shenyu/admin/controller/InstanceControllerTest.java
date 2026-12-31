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
import org.apache.shenyu.admin.listener.websocket.RuleApplicationTracker;
import org.apache.shenyu.admin.listener.websocket.WebsocketCollector;
import org.apache.shenyu.admin.model.custom.UserInfo;
import org.apache.shenyu.admin.model.page.CommonPager;
import org.apache.shenyu.admin.model.page.PageCondition;
import org.apache.shenyu.admin.model.page.PageParameter;
import org.apache.shenyu.admin.model.query.InstanceQuery;
import org.apache.shenyu.admin.model.query.InstanceQueryCondition;
import org.apache.shenyu.admin.model.vo.InstanceDataVisualVO;
import org.apache.shenyu.admin.model.vo.InstanceDiagnosticsVO;
import org.apache.shenyu.admin.model.vo.InstanceInfoVO;
import org.apache.shenyu.admin.service.InstanceInfoService;
import org.apache.shenyu.admin.service.NamespaceUserService;
import org.apache.shenyu.admin.service.impl.InstanceCheckService;
import org.apache.shenyu.admin.service.impl.InstanceDiagnosticsService;
import org.apache.shenyu.admin.utils.SessionUtil;
import org.apache.shenyu.admin.utils.ShenyuResultMessage;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shiro.authz.UnauthorizedException;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.MockedStatic;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;
import org.springframework.http.MediaType;
import org.springframework.test.web.servlet.MockMvc;
import org.springframework.test.web.servlet.request.MockMvcRequestBuilders;
import org.springframework.test.web.servlet.setup.MockMvcBuilders;

import java.sql.Timestamp;
import java.util.ArrayList;
import java.util.List;

import static org.hamcrest.core.Is.is;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.BDDMockito.given;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.verify;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.jsonPath;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class InstanceControllerTest {

    private MockMvc mockMvc;

    @InjectMocks
    private InstanceController instanceController;

    @Mock
    private InstanceInfoService instanceInfoService;

    @Mock
    private InstanceCheckService instanceCheckService;

    @Mock
    private InstanceDiagnosticsService instanceDiagnosticsService;

    @Mock
    private org.apache.shenyu.admin.service.MachineAccessPolicy machineAccessPolicy;

    @Mock
    private NamespaceUserService namespaceUserService;


    private InstanceInfoVO vo;

    @BeforeEach
    public void setUp() {
        this.mockMvc = MockMvcBuilders.standaloneSetup(instanceController)
                .build();
        this.vo = buildVO();
    }

    @Test
    public void testQueryPlugins() throws Exception {
        final PageParameter pageParameter = new PageParameter(1, 10);
        List<InstanceInfoVO> vos = new ArrayList<>();
        vos.add(vo);
        InstanceInfoVO second = buildVO();
        second.setId("instance-2");
        vos.add(second);
        CommonPager<InstanceInfoVO> pager = new CommonPager<>();
        pager.setPage(pageParameter);
        pager.setDataList(vos);
        given(this.instanceInfoService.listByPage(any(InstanceQuery.class))).willReturn(pager);
        given(this.instanceCheckService.getInstanceKey((InstanceInfoVO) any())).willReturn("key");
        InstanceInfoVO health = buildVO();
        health.setInstanceState(2);
        health.setLastHeartBeatTime(123L);
        Timestamp healthDateUpdated = new Timestamp(456L);
        health.setDateUpdated(healthDateUpdated);
        health.setBootId("boot-uuid-1");
        health.setReadinessStatus("ready");
        health.setReasonCode("SYNC_OK");
        health.setObservationTime(1000L);
        health.setLastObservationAge(50L);
        given(this.instanceCheckService.getInstanceHealthBeatInfo(anyString())).willReturn(health);

        this.mockMvc.perform(MockMvcRequestBuilders.get("/instance")
                        .param("instanceType", vo.getInstanceType())
                        .param("instanceIp", vo.getInstanceIp())
                        .param("instancePort", vo.getInstancePort())
                        .param("namespaceId", vo.getNamespaceId())
                        .param("currentPage", String.valueOf(pageParameter.getCurrentPage()))
                        .param("pageSize", String.valueOf(pageParameter.getPageSize())))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.QUERY_SUCCESS)))
                .andExpect(jsonPath("$.data.dataList[0].instanceIp", is(vo.getInstanceIp())))
                .andExpect(jsonPath("$.data.dataList[0].id", is("instance-1")))
                .andExpect(jsonPath("$.data.dataList[0].instanceState", is(2)))
                .andExpect(jsonPath("$.data.dataList[0].bootId", is("boot-uuid-1")))
                .andExpect(jsonPath("$.data.dataList[0].readinessStatus", is("ready")))
                .andExpect(jsonPath("$.data.dataList[0].reasonCode", is("SYNC_OK")))
                .andExpect(jsonPath("$.data.dataList[0].observationTime", is(1000)))
                .andExpect(jsonPath("$.data.dataList[0].lastObservationAge").isNumber())
                .andExpect(jsonPath("$.data.dataList[1].id", is("instance-2")));
        assertEquals(health.getLastHeartBeatTime(), vo.getLastHeartBeatTime());
        assertEquals(health.getInstanceState(), vo.getInstanceState());
        assertEquals(healthDateUpdated, vo.getDateUpdated());
        assertEquals("boot-uuid-1", vo.getBootId());
        assertEquals("ready", vo.getReadinessStatus());
        assertEquals("SYNC_OK", vo.getReasonCode());
        assertEquals(Long.valueOf(1000L), vo.getObservationTime());

        // Verify GET /instance/list also queries instances
        this.mockMvc.perform(MockMvcRequestBuilders.get("/instance/list")
                        .param("namespaceId", vo.getNamespaceId())
                        .param("currentPage", "1")
                        .param("pageSize", "10"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.QUERY_SUCCESS)))
                .andExpect(jsonPath("$.data.dataList[0].bootId", is("boot-uuid-1")));
    }

    @Test
    public void testQueryPluginsWithMissingHealthBeatInfo() throws Exception {
        final PageParameter pageParameter = new PageParameter(1, 10);
        Timestamp dateUpdated = new Timestamp(123L);
        vo.setInstanceState(2);
        vo.setLastHeartBeatTime(0L);
        vo.setDateUpdated(dateUpdated);
        InstanceInfoVO persistedHeartbeatVO = buildVO();
        persistedHeartbeatVO.setInstanceState(3);
        persistedHeartbeatVO.setLastHeartBeatTime(456L);
        CommonPager<InstanceInfoVO> pager = new CommonPager<>();
        pager.setPage(pageParameter);
        pager.setDataList(List.of(vo, persistedHeartbeatVO));
        given(this.instanceInfoService.listByPage(any(InstanceQuery.class))).willReturn(pager);
        given(this.instanceCheckService.getInstanceKey((InstanceInfoVO) any())).willReturn("key");
        given(this.instanceCheckService.getInstanceHealthBeatInfo(anyString())).willReturn(null);

        this.mockMvc.perform(MockMvcRequestBuilders.get("/instance")
                        .param("instanceType", vo.getInstanceType())
                        .param("instanceIp", vo.getInstanceIp())
                        .param("instancePort", vo.getInstancePort())
                        .param("namespaceId", vo.getNamespaceId())
                        .param("currentPage", String.valueOf(pageParameter.getCurrentPage()))
                        .param("pageSize", String.valueOf(pageParameter.getPageSize())))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.data.dataList[0].instanceState", is(2)))
                .andExpect(jsonPath("$.data.dataList[0].lastHeartBeatTime", is(123)))
                .andExpect(jsonPath("$.data.dataList[1].instanceState", is(3)))
                .andExpect(jsonPath("$.data.dataList[1].lastHeartBeatTime", is(456)));
        assertEquals(dateUpdated, vo.getDateUpdated());
    }

    @Test
    public void testRuleApplicationRequiresNamespaceMembership() throws Exception {
        SessionUtil.setLocalVisitor(UserInfo.builder().userId("user").userName("operator").build());
        try (MockedStatic<WebsocketCollector> collector = mockStatic(WebsocketCollector.class)) {
            given(namespaceUserService.listNamespaceIdByUserId("user")).willReturn(List.of("shop"));
            assertThrows(UnauthorizedException.class, () -> instanceController.ruleApplication("other"));
            collector.verifyNoInteractions();

            collector.when(() -> WebsocketCollector.latestRuleApplication("shop"))
                    .thenReturn(new RuleApplicationTracker.Snapshot("update-1", "rule-1", List.of()));
            mockMvc.perform(MockMvcRequestBuilders.get("/instance/rule-application").param("namespaceId", "shop"))
                    .andExpect(status().isOk())
                    .andExpect(jsonPath("$.data.updateId", is("update-1")))
                    .andExpect(jsonPath("$.data.ruleId", is("rule-1")));
        } finally {
            SessionUtil.clean();
        }
    }

    @Test
    public void testDetailInstanceInfo() throws Exception {
        InstanceInfoVO health = buildVO();
        health.setInstanceState(2);
        health.setBootId("boot-uuid-detail");
        health.setReadinessStatus("ready");
        health.setReasonCode("HEALTHY");
        health.setObservationTime(2000L);
        health.setLastObservationAge(100L);
        given(this.instanceInfoService.findById("123")).willReturn(vo);
        given(this.instanceCheckService.getInstanceKey(vo)).willReturn("key");
        given(this.instanceCheckService.getInstanceHealthBeatInfo("key")).willReturn(health);

        this.mockMvc.perform(MockMvcRequestBuilders.get("/instance/{id}", "123"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.DETAIL_SUCCESS)))
                .andExpect(jsonPath("$.data.instanceIp", is(vo.getInstanceIp())))
                .andExpect(jsonPath("$.data.id", is("instance-1")))
                .andExpect(jsonPath("$.data.instanceState", is(2)))
                .andExpect(jsonPath("$.data.bootId", is("boot-uuid-detail")))
                .andExpect(jsonPath("$.data.readinessStatus", is("ready")))
                .andExpect(jsonPath("$.data.reasonCode", is("HEALTHY")))
                .andExpect(jsonPath("$.data.observationTime", is(2000)))
                .andExpect(jsonPath("$.data.lastObservationAge").isNumber());
    }

    @Test
    public void testSearchEnrichedWithTelemetry() throws Exception {
        InstanceInfoVO health = buildVO();
        health.setInstanceState(1);
        health.setBootId("boot-uuid-search");
        health.setReadinessStatus("ready");
        health.setReasonCode("SYNC_OK");
        health.setObservationTime(3000L);
        PageInfo<InstanceInfoVO> pageInfo = new PageInfo<>(List.of(vo));
        given(this.instanceInfoService.searchByPage(any())).willReturn(pageInfo);
        given(this.instanceCheckService.getInstanceKey(vo)).willReturn("key");
        given(this.instanceCheckService.getInstanceHealthBeatInfo("key")).willReturn(health);

        final PageCondition<InstanceQueryCondition> pageCondition = buildPageCondition();
        this.mockMvc.perform(MockMvcRequestBuilders.post("/instance/list/search")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(pageCondition)))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.QUERY_SUCCESS)))
                .andExpect(jsonPath("$.data.list[0].bootId", is("boot-uuid-search")))
                .andExpect(jsonPath("$.data.list[0].readinessStatus", is("ready")))
                .andExpect(jsonPath("$.data.list[0].reasonCode", is("SYNC_OK")))
                .andExpect(jsonPath("$.data.list[0].instanceState", is(1)))
                .andExpect(jsonPath("$.data.list[0].lastObservationAge").isNumber());
    }

    @Test
    public void testSearchAdaptorEnrichedWithTelemetry() throws Exception {
        InstanceInfoVO health = buildVO();
        health.setInstanceState(1);
        health.setBootId("boot-uuid-adaptor");
        health.setReadinessStatus("ready");
        health.setReasonCode("SYNC_OK");
        health.setObservationTime(4000L);
        CommonPager<InstanceInfoVO> pager = new CommonPager<>(new PageParameter(1, 10), List.of(vo));
        given(this.instanceInfoService.searchByPageToPager(any())).willReturn(pager);
        given(this.instanceCheckService.getInstanceKey(vo)).willReturn("key");
        given(this.instanceCheckService.getInstanceHealthBeatInfo("key")).willReturn(health);

        final PageCondition<InstanceQueryCondition> pageCondition = buildPageCondition();
        this.mockMvc.perform(MockMvcRequestBuilders.post("/instance/list/search/adaptor")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(pageCondition)))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.QUERY_SUCCESS)))
                .andExpect(jsonPath("$.data.dataList[0].bootId", is("boot-uuid-adaptor")))
                .andExpect(jsonPath("$.data.dataList[0].readinessStatus", is("ready")))
                .andExpect(jsonPath("$.data.dataList[0].reasonCode", is("SYNC_OK")))
                .andExpect(jsonPath("$.data.dataList[0].instanceState", is(1)))
                .andExpect(jsonPath("$.data.dataList[0].lastObservationAge").isNumber());
    }

    @Test
    public void testInstanceDiagnostics() throws Exception {
        InstanceDiagnosticsVO diagnosticsVO = new InstanceDiagnosticsVO();
        diagnosticsVO.setInstanceId("123");
        diagnosticsVO.setNamespaceId("ns");
        diagnosticsVO.setLinks(List.of(new InstanceDiagnosticsVO.ObservabilityLink(
                InstanceDiagnosticsVO.ObservabilityLink.TYPE_METRICS,
                InstanceDiagnosticsVO.ObservabilityLink.STATE_NOT_CONFIGURED,
                null)));
        given(this.instanceDiagnosticsService.getInstanceDiagnostics("123", null, null)).willReturn(diagnosticsVO);
        this.mockMvc.perform(MockMvcRequestBuilders.get("/instance/{id}/diagnostics", "123"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.QUERY_SUCCESS)))
                .andExpect(jsonPath("$.data.instanceId", is("123")))
                .andExpect(jsonPath("$.data.links[0].type", is("METRICS")))
                .andExpect(jsonPath("$.data.links[0].state", is("NOT_CONFIGURED")));
    }

    @Test
    public void testInstanceDiagnosticsWithTimeRange() throws Exception {
        InstanceDiagnosticsVO diagnosticsVO = new InstanceDiagnosticsVO();
        diagnosticsVO.setInstanceId("123");
        diagnosticsVO.setStartTime(1000L);
        diagnosticsVO.setEndTime(2000L);
        given(this.instanceDiagnosticsService.getInstanceDiagnostics("123", 1000L, 2000L)).willReturn(diagnosticsVO);
        this.mockMvc.perform(MockMvcRequestBuilders.get("/instance/{id}/diagnostics", "123")
                        .param("startTime", "1000")
                        .param("endTime", "2000"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.data.startTime", is(1000)))
                .andExpect(jsonPath("$.data.endTime", is(2000)));
    }

    @Test
    public void testInstanceDiagnosticsNotFound() throws Exception {
        given(this.instanceDiagnosticsService.getInstanceDiagnostics("404", null, null)).willReturn(null);
        this.mockMvc.perform(MockMvcRequestBuilders.get("/instance/{id}/diagnostics", "404"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.NOT_FOUND_EXCEPTION)));
    }

    @Test
    public void testBeat() throws Exception {
        String json = "{\"instanceIp\":\"127.0.0.1\",\"instancePort\":\"8080\",\"instanceType\":\"grpc\",\"instanceInfo\":\"info\",\"namespaceId\":\"ns\"}";
        given(this.instanceCheckService.handleBeatInfo(any())).willReturn(true);
        this.mockMvc.perform(MockMvcRequestBuilders.post("/instance/beat")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(json))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$", is(ShenyuResultMessage.SUCCESS)));
        verify(instanceCheckService).handleBeatInfo(any());
    }

    @Test
    public void testBeatRejectedReportSignalsError() throws Exception {
        String json = "{\"instanceIp\":\"\",\"instancePort\":\"8080\",\"instanceType\":\"grpc\",\"instanceInfo\":\"info\",\"namespaceId\":\"ns\"}";
        given(this.instanceCheckService.handleBeatInfo(any())).willReturn(false);
        this.mockMvc.perform(MockMvcRequestBuilders.post("/instance/beat")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(json))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$", is(ShenyuResultMessage.PARAMETER_ERROR)));
    }

    @Test
    public void testGetInstanceDataVisual() throws Exception {
        given(this.instanceCheckService.getInstanceDataVisual("ns")).willReturn(new InstanceDataVisualVO());
        this.mockMvc.perform(MockMvcRequestBuilders.get("/instance/analysis/{namespaceId}", "ns"))
                .andExpect(status().isOk());
    }

    private InstanceInfoVO buildVO() {
        InstanceInfoVO v = new InstanceInfoVO();
        v.setId("instance-1");
        v.setInstanceIp("127.0.0.1");
        v.setInstancePort("8080");
        v.setInstanceType("grpc");
        v.setInstanceInfo("info");
        v.setNamespaceId("ns");
        v.setInstanceState(1);
        v.setLastHeartBeatTime(System.currentTimeMillis());
        v.setDateCreated(new Timestamp(System.currentTimeMillis()));
        v.setDateUpdated(new Timestamp(System.currentTimeMillis()));
        return v;
    }

    private PageCondition<InstanceQueryCondition> buildPageCondition() {
        final PageCondition<InstanceQueryCondition> pageCondition = new PageCondition<>();
        pageCondition.setPageNum(1);
        pageCondition.setPageSize(10);
        final InstanceQueryCondition condition = new InstanceQueryCondition();
        condition.setNamespaceId("ns");
        pageCondition.setCondition(condition);
        return pageCondition;
    }
}
