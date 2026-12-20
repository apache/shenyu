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

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.discovery.DiscoveryProcessor;
import org.apache.shenyu.admin.discovery.DiscoveryProcessorHolder;
import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.exception.ShenyuAdminException;
import org.apache.shenyu.admin.mapper.DataPermissionMapper;
import org.apache.shenyu.admin.mapper.DiscoveryHandlerMapper;
import org.apache.shenyu.admin.mapper.DiscoveryMapper;
import org.apache.shenyu.admin.mapper.DiscoveryRelMapper;
import org.apache.shenyu.admin.mapper.DiscoveryUpstreamMapper;
import org.apache.shenyu.admin.mapper.NamespacePluginRelMapper;
import org.apache.shenyu.admin.mapper.PluginMapper;
import org.apache.shenyu.admin.mapper.RuleMapper;
import org.apache.shenyu.admin.mapper.SelectorConditionMapper;
import org.apache.shenyu.admin.mapper.SelectorMapper;
import org.apache.shenyu.admin.model.custom.UserInfo;
import org.apache.shenyu.admin.model.dto.DataPermissionDTO;
import org.apache.shenyu.admin.model.query.SelectorConditionQuery;
import org.apache.shenyu.admin.model.dto.SelectorConditionDTO;
import org.apache.shenyu.admin.model.dto.SelectorDTO;
import org.apache.shenyu.admin.model.entity.DataPermissionDO;
import org.apache.shenyu.admin.model.entity.DiscoveryDO;
import org.apache.shenyu.admin.model.entity.DiscoveryHandlerDO;
import org.apache.shenyu.admin.model.entity.PluginDO;
import org.apache.shenyu.admin.model.entity.RuleDO;
import org.apache.shenyu.admin.model.entity.SelectorConditionDO;
import org.apache.shenyu.admin.model.entity.SelectorDO;
import org.apache.shenyu.admin.model.page.CommonPager;
import org.apache.shenyu.admin.model.page.PageParameter;
import org.apache.shenyu.admin.model.query.SelectorQuery;
import org.apache.shenyu.admin.model.result.ConfigImportResult;
import org.apache.shenyu.admin.model.vo.SelectorConditionVO;
import org.apache.shenyu.admin.model.vo.SelectorVO;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingGuard;
import org.apache.shenyu.admin.service.impl.SelectorServiceImpl;
import org.apache.shenyu.admin.service.permission.PluginDataPermissionChecker;
import org.apache.shenyu.admin.service.publish.SelectorEventPublisher;
import org.apache.shenyu.admin.utils.JwtUtils;
import org.apache.shenyu.admin.validation.MatchingConditionEnforcement;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.SelectorTypeEnum;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.apache.shiro.authz.UnauthorizedException;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.mockito.ArgumentCaptor;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.MockedStatic;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;
import org.mockito.stubbing.Answer;
import org.springframework.context.ApplicationEventPublisher;

import java.sql.Timestamp;
import java.time.LocalDateTime;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Random;
import java.util.TreeSet;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.greaterThan;
import static org.hamcrest.Matchers.notNullValue;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.BDDMockito.given;
import static org.mockito.Mockito.atLeastOnce;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Test cases for SelectorService.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class SelectorServiceTest {

    @InjectMocks
    private SelectorServiceImpl selectorService;

    @Mock
    private SelectorMapper selectorMapper;

    @Mock
    private SelectorConditionMapper selectorConditionMapper;

    @Mock
    private PluginMapper pluginMapper;

    @Mock
    private RuleMapper ruleMapper;

    @Mock
    private DataPermissionMapper dataPermissionMapper;

    @Mock
    private ApplicationEventPublisher eventPublisher;

    @Mock
    private DiscoveryMapper discoveryMapper;

    @Mock
    private DiscoveryHandlerMapper discoveryHandlerMapper;

    @Mock
    private DiscoveryRelMapper discoveryRelMapper;

    @Mock
    private DiscoveryUpstreamMapper discoveryUpstreamMapper;

    @Mock
    private DiscoveryProcessorHolder discoveryProcessorHolder;

    @Mock
    private DiscoveryProcessor discoveryProcessor;

    @Mock
    private SelectorEventPublisher selectorEventPublisher;

    @Mock
    private NamespacePluginRelMapper namespacePluginRelMapper;

    @Mock
    private RegistrationFencingGuard registrationFencingGuard;

    @Mock
    private DataPermissionChecker dataPermissionChecker;

    @Mock
    private PluginDataPermissionChecker pluginDataPermissionChecker;

    @BeforeEach
    public void setUp() {
        when(dataPermissionMapper.listByUserId("1")).thenReturn(Collections.singletonList(DataPermissionDO.buildPermissionDO(new DataPermissionDTO())));
        when(discoveryRelMapper.deleteByDiscoveryHandlerId(anyString())).thenReturn(1);
        DiscoveryDO discoveryDO = new DiscoveryDO();
        discoveryDO.setId("1");
        discoveryDO.setDiscoveryType("local");
        when(discoveryMapper.selectById(anyString())).thenReturn(discoveryDO);
        DiscoveryHandlerDO discoveryHandlerDO = new DiscoveryHandlerDO();
        discoveryHandlerDO.setDiscoveryId("1");
        when(discoveryHandlerMapper.selectBySelectorId(anyString())).thenReturn(discoveryHandlerDO);
        doNothing().when(discoveryProcessor).removeDiscovery(any(DiscoveryDO.class));
        when(discoveryProcessorHolder.chooseProcessor(anyString())).thenReturn(discoveryProcessor);
        selectorService = new SelectorServiceImpl(selectorMapper, selectorConditionMapper, pluginMapper, eventPublisher, discoveryMapper, discoveryHandlerMapper, discoveryRelMapper,
                discoveryUpstreamMapper, discoveryProcessorHolder, selectorEventPublisher, dataPermissionChecker, registrationFencingGuard,
                pluginDataPermissionChecker);
    }

    @Test
    public void testRegister() {
        publishEvent();
        testRegisterCreate();
        testRegisterUpdate();
    }

    @Test
    public void testCreateOrUpdate() {
        publishEvent();
        testUpdate();
        testCreate();
    }

    @Test
    public void testStrictMatchingConditionValidationRejectsBeforeWrite() {
        SelectorDTO selectorDTO = buildSelectorDTO("");
        selectorDTO.setType(SelectorTypeEnum.CUSTOM_FLOW.getCode());
        SelectorConditionDTO condition = new SelectorConditionDTO();
        condition.setParamType("header");
        condition.setOperator("=");
        condition.setParamName("X-Tenant");
        condition.setParamValue("");
        selectorDTO.setSelectorConditions(Collections.singletonList(condition));
        MatchingConditionEnforcement.setStrictValidation(true);
        try {
            ShenyuAdminException exception = assertThrows(ShenyuAdminException.class,
                    () -> selectorService.createOrUpdate(selectorDTO));
            assertTrue(exception.getMessage().contains("conditions[0].paramValue=VALUE_REQUIRED"));
            verify(selectorMapper, never()).insertSelective(any());
        } finally {
            MatchingConditionEnforcement.setStrictValidation(false);
        }
    }

    @ParameterizedTest
    @CsvSource({
        "false,header,=,X-Tenant,''",
        "true,header,=,X-Tenant,''",
        "false,query,=,'',legacy",
        "true,query,=,'',legacy",
        "false,customSource,=,key,North West",
        "true,customSource,=,key,North West",
        "false,header,customOperator,X-Route,Team/A",
        "true,header,customOperator,X-Route,Team/A"
    })
    public void testGlobalImportPreservesLegacyConditions(final boolean strict, final String source, final String operator,
                                                         final String name, final String value) {
        SelectorDTO selector = buildSelectorDTO("123");
        selector.setType(SelectorTypeEnum.CUSTOM_FLOW.getCode());
        SelectorConditionDTO input = new SelectorConditionDTO();
        input.setParamType(source);
        input.setOperator(operator);
        input.setParamName(name);
        input.setParamValue(value);
        selector.setSelectorConditions(Collections.singletonList(input));
        given(selectorMapper.insertSelective(any())).willReturn(1);
        given(pluginMapper.selectById("789")).willReturn(buildPluginDO());
        boolean previous = MatchingConditionEnforcement.isStrictValidation();
        try {
            MatchingConditionEnforcement.setStrictValidation(strict);
            ConfigImportResult result = selectorService.importData(Collections.singletonList(selector));
            assertEquals(1, result.getSuccessCount());
        } finally {
            MatchingConditionEnforcement.setStrictValidation(previous);
        }

        ArgumentCaptor<SelectorConditionDO> saved = ArgumentCaptor.forClass(SelectorConditionDO.class);
        verify(selectorConditionMapper).insertSelective(saved.capture());
        SelectorConditionDO condition = saved.getValue();
        assertEquals("123", condition.getSelectorId());
        assertEquals(source, condition.getParamType());
        assertEquals(operator, condition.getOperator());
        assertEquals(name, condition.getParamName());
        assertEquals(value, condition.getParamValue());
    }

    @Test
    public void testUpdateRejectsChangingSelectorPlugin() {
        publishEvent();
        SelectorDTO selectorDTO = buildSelectorDTO("456");
        selectorDTO.setPluginId("other-plugin");
        given(selectorMapper.selectById("456")).willReturn(buildSelectorDO());
        ShenyuAdminException exception = assertThrows(ShenyuAdminException.class, () -> selectorService.createOrUpdate(selectorDTO));
        assertEquals("the plugin of an existing selector cannot be changed", exception.getMessage());
        verify(selectorMapper, never()).updateSelective(any());
    }

    @Test
    public void testUpdateRejectsMissingSelector() {
        publishEvent();
        SelectorDTO selectorDTO = buildSelectorDTO("456");
        given(selectorMapper.selectById("456")).willReturn(null);
        ShenyuAdminException exception = assertThrows(ShenyuAdminException.class, () -> selectorService.createOrUpdate(selectorDTO));
        assertEquals("the updated selector is not found", exception.getMessage());
        verify(selectorMapper, never()).updateSelective(any());
    }

    @Test
    public void testCreateAcceptsAFullFlowSelectorWithoutConditions() {
        publishEvent();
        SelectorDTO selectorDTO = buildSelectorDTO("");
        selectorDTO.setSelectorConditions(null);
        given(selectorMapper.insertSelective(any())).willReturn(1);
        try (MockedStatic<JwtUtils> mocked = mockStatic(JwtUtils.class)) {
            mocked.when(JwtUtils::getUserInfo)
                    .thenAnswer((Answer<UserInfo>) invocation -> UserInfo.builder().userId("1").userName("admin").build());
            assertThat(selectorService.create(selectorDTO), greaterThan(0));
        }
        verify(selectorConditionMapper, never()).insertSelective(any());
    }

    @Test
    public void testUpdateAcceptsAFullFlowSelectorWithoutConditions() {
        publishEvent();
        SelectorDTO selectorDTO = buildSelectorDTO("456");
        selectorDTO.setSelectorConditions(null);
        given(selectorMapper.selectById("456")).willReturn(buildSelectorDO());
        given(selectorMapper.updateSelective(any())).willReturn(1);
        assertThat(selectorService.update(selectorDTO), greaterThan(0));
        verify(selectorConditionMapper, never()).insertSelective(any());
    }

    @Test
    public void testCustomFlowSelectorWithoutConditionsIsStillRejected() {
        SelectorDTO selectorDTO = buildSelectorDTO("");
        selectorDTO.setSelectorConditions(null);
        selectorDTO.setType(SelectorTypeEnum.CUSTOM_FLOW.getCode());
        assertThrows(ShenyuAdminException.class, () -> selectorService.createOrUpdate(selectorDTO));
        verify(selectorMapper, never()).insertSelective(any());
    }

    @Test
    public void testImportAcceptsAFullFlowSelectorWithoutConditions() {
        SelectorDTO selector = buildSelectorDTO("123");
        selector.setSelectorConditions(null);
        selector.setMatchRestful(null);
        selector.setMatchMode(null);
        given(selectorMapper.insertSelective(any())).willReturn(1);
        given(pluginMapper.selectById("789")).willReturn(buildPluginDO());
        ConfigImportResult result = selectorService.importData(Collections.singletonList(selector));
        assertEquals(1, result.getSuccessCount());
        verify(selectorConditionMapper, never()).insertSelective(any());
    }

    @Test
    public void testRegistrationMemberUpdateUsesAddressGuardInsteadOfSelectorWideGuard() {
        SelectorDO selector = new SelectorDO();
        selector.setId("selector-1");
        when(selectorMapper.selectByIdForUpdate("selector-1")).thenReturn(selector);
        when(selectorMapper.updateSelective(selector)).thenReturn(1);

        assertEquals(1, selectorService.updateSelectiveForRegistration(selector));

        verify(registrationFencingGuard, never()).assertSelectorWriteAllowed("selector-1");
    }

    @Test
    public void testDelete() {
        final String correctId = "456";

        // mock basic objects for delete.
        SelectorDO mockedSelectorDO = buildSelectorDO();
        PluginDO mockedPluginDO = buildPluginDO();
        given(pluginMapper.selectByIds(Collections.singletonList(mockedSelectorDO.getPluginId()))).willReturn(Collections.singletonList(mockedPluginDO));
        given(selectorMapper.selectByIdSetAndNamespaceId(Stream.of(correctId).collect(Collectors.toSet()), SYS_DEFAULT_NAMESPACE_ID))
                .willReturn(Collections.singletonList(mockedSelectorDO));

        // mock for test if divide selector delete.
//        when(mockedPluginDO.getName()).thenReturn(PluginEnum.DIVIDE.getName());
//        when(mockedSelectorDO.getName()).thenReturn("anyString");

        // mock objects for test delete rule and ruleCondition.
        List<RuleDO> mockedRuleDOList = mock(List.class);
        given(ruleMapper.findBySelectorIds(Collections.singletonList(correctId))).willReturn(mockedRuleDOList);

        // mock for test for-each statement.
//        RuleDO mockedRuleDo = mock(RuleDO.class);
//        when(ruleMapper.deleteByIdsAndNamespaceId(Collections.singletonList(mockedRuleDo.getId()))).thenReturn(1);
//        when(ruleConditionMapper.deleteByRuleIds(Collections.singletonList(mockedRuleDo.getId()))).thenReturn(1);

        final List<String> ids = Collections.singletonList(correctId);
        given(selectorMapper.deleteByIdsAndNamespaceId(ids, SYS_DEFAULT_NAMESPACE_ID)).willReturn(ids.size());
        assertEquals(selectorService.deleteByNamespaceId(ids, SYS_DEFAULT_NAMESPACE_ID), ids.size());
    }

    @Test
    public void testDeleteByNamespaceIdFiltersSelectorsFromOtherNamespaces() {
        final SelectorDO selector = buildSelectorDO();
        final List<String> ids = Arrays.asList(selector.getId(), "foreign-selector");
        given(selectorMapper.selectByIdSetAndNamespaceId(new TreeSet<>(ids), SYS_DEFAULT_NAMESPACE_ID))
                .willReturn(Collections.singletonList(selector));
        given(pluginMapper.selectByIds(Collections.singletonList(selector.getPluginId())))
                .willReturn(Collections.singletonList(buildPluginDO()));
        given(selectorMapper.deleteByIdsAndNamespaceId(Collections.singletonList(selector.getId()), SYS_DEFAULT_NAMESPACE_ID))
                .willReturn(1);

        assertEquals(1, selectorService.deleteByNamespaceId(ids, SYS_DEFAULT_NAMESPACE_ID));

        verify(selectorMapper).selectByIdSetAndNamespaceId(new TreeSet<>(ids), SYS_DEFAULT_NAMESPACE_ID);
        verify(selectorMapper).deleteByIdsAndNamespaceId(Collections.singletonList(selector.getId()), SYS_DEFAULT_NAMESPACE_ID);
        verify(selectorMapper, never()).deleteByIds(any());
    }

    @Test
    public void testEmptyBatchDeletionShortCircuitsWithoutSql() {
        assertEquals(0, selectorService.deleteByNamespaceId(Collections.emptyList(), SYS_DEFAULT_NAMESPACE_ID));
        assertEquals(0, selectorService.deleteForRegistration(Collections.emptyList(), SYS_DEFAULT_NAMESPACE_ID));

        verifyNoInteractions(pluginDataPermissionChecker, selectorMapper, pluginMapper, selectorEventPublisher);
    }

    @Test
    public void testForeignOnlyBatchDeletionIsAuthorizedThenSilentlySkipped() {
        final List<String> ids = Collections.singletonList("foreign-selector");
        given(selectorMapper.selectByIdSetAndNamespaceId(new TreeSet<>(ids), SYS_DEFAULT_NAMESPACE_ID))
                .willReturn(Collections.emptyList());

        assertEquals(0, selectorService.deleteByNamespaceId(ids, SYS_DEFAULT_NAMESPACE_ID));

        verify(pluginDataPermissionChecker).checkDeleteSelectors(ids);
        verify(selectorMapper, never()).deleteByIdsAndNamespaceId(any(), any());
        verify(selectorEventPublisher, never()).onDeleted(any(), any());
        // an empty scoped result must not reach pluginMapper, or the mapper renders an empty IN clause
        verify(pluginMapper, never()).selectByIds(Collections.emptyList());
    }

    @Test
    public void testNullBatchDeletionShortCircuitsWithoutSql() {
        assertEquals(0, selectorService.deleteByNamespaceId(null, SYS_DEFAULT_NAMESPACE_ID));
        assertEquals(0, selectorService.deleteForRegistration(null, SYS_DEFAULT_NAMESPACE_ID));

        verifyNoInteractions(pluginDataPermissionChecker, selectorMapper, pluginMapper, selectorEventPublisher);
    }

    @Test
    public void testMixedBatchDeletionSkipsTheForeignNamespaceSelector() {
        final SelectorDO scopedSelector = buildSelectorDO();
        final PluginDO scopedPlugin = buildPluginDO();
        final List<String> ids = Arrays.asList(scopedSelector.getId(), "foreign-selector");
        given(selectorMapper.selectByIdSetAndNamespaceId(new TreeSet<>(ids), SYS_DEFAULT_NAMESPACE_ID))
                .willReturn(Collections.singletonList(scopedSelector));
        given(pluginMapper.selectByIds(Collections.singletonList(scopedSelector.getPluginId())))
                .willReturn(Collections.singletonList(scopedPlugin));
        given(selectorMapper.deleteByIdsAndNamespaceId(Collections.singletonList(scopedSelector.getId()), SYS_DEFAULT_NAMESPACE_ID))
                .willReturn(1);

        assertEquals(1, selectorService.deleteByNamespaceId(ids, SYS_DEFAULT_NAMESPACE_ID));

        verify(pluginDataPermissionChecker).checkDeleteSelectors(ids);
        verify(selectorMapper).deleteByIdsAndNamespaceId(Collections.singletonList(scopedSelector.getId()), SYS_DEFAULT_NAMESPACE_ID);
        verify(selectorEventPublisher).onDeleted(Collections.singletonList(scopedSelector), Collections.singletonList(scopedPlugin));
    }

    @Test
    public void testWritesWithoutPluginDataPermissionAreRejectedBeforeWrite() {
        final SelectorDTO createDTO = buildSelectorDTO(null);
        final SelectorDTO updateDTO = buildSelectorDTO("456");
        final List<String> ids = Collections.singletonList("456");
        doThrow(new UnauthorizedException()).when(pluginDataPermissionChecker).checkCreateSelector(createDTO);
        doThrow(new UnauthorizedException()).when(pluginDataPermissionChecker).checkCreateSelector(updateDTO);
        doThrow(new UnauthorizedException()).when(pluginDataPermissionChecker).checkEnableSelectors(ids);
        doThrow(new UnauthorizedException()).when(pluginDataPermissionChecker).checkDeleteSelectors(ids);

        assertThrows(UnauthorizedException.class, () -> selectorService.createOrUpdate(createDTO));
        assertThrows(UnauthorizedException.class, () -> selectorService.createOrUpdate(updateDTO));
        assertThrows(UnauthorizedException.class, () -> selectorService.enabledByIdsAndNamespaceId(ids, false, SYS_DEFAULT_NAMESPACE_ID));
        assertThrows(UnauthorizedException.class, () -> selectorService.deleteByNamespaceId(ids, SYS_DEFAULT_NAMESPACE_ID));

        verify(selectorMapper, never()).insertSelective(any());
        verify(selectorMapper, never()).updateSelective(any());
        verify(selectorMapper, never()).updateEnable(anyString(), any());
        verify(selectorMapper, never()).deleteByIdsAndNamespaceId(any(), any());
    }

    @Test
    public void testDeleteForRegistrationSkipsPluginDataPermissionCheck() {
        final SelectorDO selector = buildSelectorDO();
        final List<String> ids = Collections.singletonList(selector.getId());
        given(selectorMapper.selectByIdSetAndNamespaceId(new TreeSet<>(ids), SYS_DEFAULT_NAMESPACE_ID))
                .willReturn(Collections.singletonList(selector));
        given(pluginMapper.selectByIds(Collections.singletonList(selector.getPluginId()))).willReturn(Collections.singletonList(buildPluginDO()));
        given(selectorMapper.deleteByIdsAndNamespaceId(ids, SYS_DEFAULT_NAMESPACE_ID)).willReturn(1);

        assertEquals(1, selectorService.deleteForRegistration(ids, SYS_DEFAULT_NAMESPACE_ID));

        verify(registrationFencingGuard, atLeastOnce()).assertSelectorWriteAllowed(selector.getId());
        verifyNoInteractions(pluginDataPermissionChecker);
    }

    @Test
    public void testDeleteResolvesDiscoveryPluginNameWhenBatchLookupMisses() {
        SelectorDO selector = buildSelectorDO();
        given(selectorMapper.selectByIdSetAndNamespaceId(Collections.singleton(selector.getId()), SYS_DEFAULT_NAMESPACE_ID))
                .willReturn(Collections.singletonList(selector));
        given(pluginMapper.selectByIds(Collections.singletonList(selector.getPluginId()))).willReturn(Collections.emptyList());
        given(pluginMapper.selectById(selector.getPluginId())).willReturn(buildPluginDO());
        given(selectorMapper.deleteByIdsAndNamespaceId(Collections.singletonList(selector.getId()), SYS_DEFAULT_NAMESPACE_ID)).willReturn(1);

        selectorService.deleteByNamespaceId(Collections.singletonList(selector.getId()), SYS_DEFAULT_NAMESPACE_ID);

        verify(discoveryProcessor).removeProxySelector(any(), argThat(data -> "test".equals(data.getPluginName())));
        verify(selectorEventPublisher).onDeleted(any(), argThat(plugins -> "test".equals(plugins.get(0).getName())));
    }

    @Test
    public void testDeleteUsesDiscoveryPluginNameWhenPluginRowIsMissing() {
        DiscoveryDO discovery = new DiscoveryDO();
        discovery.setId("1");
        discovery.setDiscoveryType("local");
        discovery.setPluginName("test");
        SelectorDO selector = buildSelectorDO();
        given(selectorMapper.selectByIdSetAndNamespaceId(Collections.singleton(selector.getId()), SYS_DEFAULT_NAMESPACE_ID))
                .willReturn(Collections.singletonList(selector));
        given(pluginMapper.selectByIds(Collections.singletonList(selector.getPluginId()))).willReturn(Collections.emptyList());
        given(discoveryMapper.selectById("1")).willReturn(discovery);
        given(selectorMapper.deleteByIdsAndNamespaceId(Collections.singletonList(selector.getId()), SYS_DEFAULT_NAMESPACE_ID)).willReturn(1);

        assertEquals(1, selectorService.deleteByNamespaceId(Collections.singletonList(selector.getId()), SYS_DEFAULT_NAMESPACE_ID));

        verify(discoveryProcessor).removeProxySelector(any(), argThat(data -> "test".equals(data.getPluginName())));
        verify(selectorEventPublisher).onDeleted(any(), argThat(plugins -> "test".equals(plugins.get(0).getName())));
    }

    @Test
    public void testDeleteRejectsDiscoveryWithoutPluginName() {
        SelectorDO selector = buildSelectorDO();
        given(selectorMapper.selectByIdSetAndNamespaceId(Collections.singleton(selector.getId()), SYS_DEFAULT_NAMESPACE_ID))
                .willReturn(Collections.singletonList(selector));
        given(pluginMapper.selectByIds(Collections.singletonList(selector.getPluginId()))).willReturn(Collections.emptyList());

        ShenyuAdminException exception = assertThrows(ShenyuAdminException.class,
                () -> selectorService.deleteByNamespaceId(Collections.singletonList(selector.getId()), SYS_DEFAULT_NAMESPACE_ID));
        assertTrue(exception.getMessage().contains("Cannot delete selector batch"));
        assertTrue(exception.getMessage().contains(selector.getId()));
        assertTrue(exception.getMessage().contains("No selectors in this batch were deleted"));
        verifyNoInteractions(discoveryProcessor, selectorEventPublisher);
        verify(discoveryHandlerMapper, never()).delete(any());
        verify(selectorMapper, never()).deleteByIdsAndNamespaceId(any(), any());
    }

    @Test
    public void testDeleteValidatesWholeBatchBeforeUnbindingDiscovery() {
        SelectorDO first = buildSelectorDO();
        SelectorDO second = buildSelectorDO();
        second.setId("other-selector");
        second.setPluginId("missing-plugin");
        List<String> ids = Arrays.asList(first.getId(), second.getId());
        given(selectorMapper.selectByIdSetAndNamespaceId(new TreeSet<>(ids), SYS_DEFAULT_NAMESPACE_ID))
                .willReturn(Arrays.asList(first, second));
        given(pluginMapper.selectByIds(Arrays.asList(first.getPluginId(), second.getPluginId()))).willReturn(Collections.singletonList(buildPluginDO()));

        ShenyuAdminException exception = assertThrows(ShenyuAdminException.class, () -> selectorService.deleteByNamespaceId(ids, SYS_DEFAULT_NAMESPACE_ID));
        assertTrue(exception.getMessage().contains(second.getId()));
        assertTrue(exception.getMessage().contains("No selectors in this batch were deleted"));

        verifyNoInteractions(discoveryProcessor, selectorEventPublisher);
        verify(discoveryHandlerMapper, never()).delete(any());
        verify(selectorMapper, never()).deleteByIdsAndNamespaceId(any(), any());
    }

    @Test
    public void testFindById() {
        SelectorDO selectorDO = buildSelectorDO();
        given(this.selectorMapper.selectNamespaceIdById(eq("123"))).willReturn(SYS_DEFAULT_NAMESPACE_ID);
        given(this.selectorMapper.selectById(eq("123"))).willReturn(selectorDO);
        SelectorVO selectorVO = this.selectorService.findById("123");
        assertNotNull(selectorDO);
        assertEquals(selectorVO.getId(), selectorDO.getId());

        List<SelectorConditionVO> selectorConditions = selectorVO.getSelectorConditions();
        selectorConditions.forEach(selectorConditionVO -> assertEquals(selectorConditionVO.getSelectorId(), selectorDO.getId()));
    }

    @Test
    public void testFindByIdReturnsNullForUnknownIdentifier() {
        given(this.selectorMapper.selectNamespaceIdById("missing")).willReturn(null);
        assertNull(this.selectorService.findById("missing"));
        verifyNoInteractions(dataPermissionChecker, selectorConditionMapper);
        verify(this.selectorMapper, never()).selectById("missing");
    }

    @Test
    public void testFindByIdDeniedDoesNotReadSelectorConfiguration() {
        given(this.selectorMapper.selectNamespaceIdById("denied")).willReturn(SYS_DEFAULT_NAMESPACE_ID);
        doThrow(new UnauthorizedException("denied")).when(dataPermissionChecker)
                .requireSelectorReadable("denied", SYS_DEFAULT_NAMESPACE_ID);

        assertThrows(UnauthorizedException.class, () -> this.selectorService.findById("denied"));
        verify(dataPermissionChecker).requireSelectorReadable("denied", SYS_DEFAULT_NAMESPACE_ID);
        verifyNoInteractions(selectorConditionMapper);
        verify(this.selectorMapper, never()).selectById("denied");
    }

    @Test
    public void testFindByName() {
        List<SelectorDO> selectorDO1List = Collections.singletonList(buildSelectorDO());
        given(this.selectorMapper.selectByNameAndNamespaceId(eq("kuan"), eq(SYS_DEFAULT_NAMESPACE_ID))).willReturn(selectorDO1List);
        SelectorDO selectorDO2 = this.selectorService.findByNameAndNamespaceId("kuan", SYS_DEFAULT_NAMESPACE_ID);
        assertNotNull(selectorDO2);
        assertEquals(selectorDO1List.size(), 1);
        assertEquals(selectorDO1List.get(0).getId(), selectorDO2.getId());
    }

    @Test
    public void testListByPage() {
        final List<SelectorDO> selectorDOs = buildSelectorDOList();
        given(this.selectorMapper.selectByQuery(any())).willReturn(selectorDOs);
        SelectorQuery params = buildSelectorQuery();
        final CommonPager<SelectorVO> result = this.selectorService.listByPageWithPermission(params);
        assertThat(result, notNullValue());
        assertEquals(selectorDOs.size(), result.getDataList().size());
    }

    @Test
    public void testFindByPluginId() {

        List<SelectorData> res = this.selectorService.findByPluginIdAndNamespaceId("789", SYS_DEFAULT_NAMESPACE_ID);
        res.forEach(selectorData -> assertEquals("789", selectorData.getPluginId()));
    }

    @Test
    public void testListAll() {
        final List<SelectorDO> selectorDOs = buildSelectorDOList();
        given(this.selectorMapper.selectAll()).willReturn(selectorDOs);
        given(this.pluginMapper.selectByIds(any())).willReturn(Collections.singletonList(buildPluginDO()));
        List<SelectorData> dataList = this.selectorService.listAll();
        assertNotNull(dataList);
        assertEquals(selectorDOs.size(), dataList.size());
    }

    @Test
    public void testHandlerSelectorNeedUpstreamCheck() {
        publishEvent();

        // Test the situation where the selector cannot be found based on the contextPath.
        given(pluginMapper.selectByNameForUpdate("test")).willReturn(buildPluginDO());
        assertNotNull(selectorService.registerDefault(buildMetaDataRegisterDTO(), "test", ""));
    }

    @Test
    public void testListAllData() {
        final List<SelectorDO> selectorDOs = buildSelectorDOList();
        given(this.selectorMapper.selectAll()).willReturn(selectorDOs);
        given(this.pluginMapper.selectByIds(any())).willReturn(Collections.singletonList(buildPluginDO()));
        List<SelectorVO> dataList = this.selectorService.listAllData();
        assertNotNull(dataList);
        assertEquals(selectorDOs.size(), dataList.size());
    }

    @Test
    public void testImportData() {
        final List<SelectorDO> selectorDOs = buildSelectorDOList();
        given(this.selectorMapper.selectAll()).willReturn(selectorDOs);

        final List<SelectorDTO> selectorDTOs = Arrays.asList(buildSelectorDTO("456"), buildSelectorDTO("457"));
        given(this.selectorMapper.insertSelective(any())).willReturn(1);

        given(this.pluginMapper.selectById(any())).willReturn(buildPluginDO());

        ConfigImportResult configImportResult = this.selectorService.importData(selectorDTOs);

        assertNotNull(configImportResult);
        assertEquals(configImportResult.getSuccessCount(), selectorDTOs.size());
        ArgumentCaptor<DataChangedEvent> eventCaptor = ArgumentCaptor.forClass(DataChangedEvent.class);
        verify(eventPublisher, times(1)).publishEvent(eventCaptor.capture());
        assertEquals(selectorDTOs.size(), eventCaptor.getValue().getSource().size());
    }

    @Test
    public void testImportRequiresMatchingFieldsForCustomFlow() {
        SelectorDTO selector = buildSelectorDTO("123");
        selector.setType(SelectorTypeEnum.CUSTOM_FLOW.getCode());
        selector.setMatchRestful(null);
        assertThrows(ShenyuAdminException.class, () -> selectorService.importData(Collections.singletonList(selector)));

        selector.setMatchRestful(false);
        selector.setSelectorConditions(null);
        assertThrows(ShenyuAdminException.class, () -> selectorService.importData(Collections.singletonList(selector)));
        verify(selectorMapper, never()).insertSelective(any());
    }

    @Test
    public void testImportRejectsInvalidSelectorBeforeWrite() {
        SelectorDTO invalid = new SelectorDTO();
        invalid.setName("invalid-selector");

        assertThrows(ShenyuAdminException.class, () -> selectorService.importData(Collections.singletonList(invalid)));

        verify(selectorMapper, never()).insertSelective(any());
    }

    @Test
    public void testGlobalImportPublishesOneEventPerNamespace() {
        SelectorDTO first = buildSelectorDTO("first");
        first.setNamespaceId("namespace-a");
        SelectorDTO second = buildSelectorDTO("second");
        second.setNamespaceId("namespace-b");
        SelectorDTO third = buildSelectorDTO("third");
        third.setNamespaceId("namespace-a");
        SelectorDTO defaultSelector = buildSelectorDTO("default");
        defaultSelector.setNamespaceId(null);
        SelectorDTO emptyNamespace = buildSelectorDTO("empty");
        emptyNamespace.setNamespaceId("");
        given(selectorMapper.selectAll()).willReturn(Collections.emptyList());
        given(selectorMapper.insertSelective(any())).willReturn(1);
        given(pluginMapper.selectById(any())).willReturn(buildPluginDO());

        ConfigImportResult result = selectorService.importData(Arrays.asList(first, second, third, defaultSelector, emptyNamespace));

        assertEquals(5, result.getSuccessCount());
        verify(selectorEventPublisher, times(5)).onCreated(any(SelectorDO.class));
        ArgumentCaptor<DataChangedEvent> events = ArgumentCaptor.forClass(DataChangedEvent.class);
        verify(eventPublisher, times(3)).publishEvent(events.capture());
        List<DataChangedEvent> published = events.getAllValues();
        assertEquals(Arrays.asList(2, 1, 2), published.stream().map(event -> event.getSource().size()).toList());
        List<String> namespaces = Arrays.asList("namespace-a", "namespace-b", SYS_DEFAULT_NAMESPACE_ID);
        for (int index = 0; index < published.size(); index++) {
            assertEquals(ConfigGroupEnum.SELECTOR, published.get(index).getGroupKey());
            for (Object data : published.get(index).getSource()) {
                assertEquals(namespaces.get(index), ((SelectorData) data).getNamespaceId());
            }
        }
    }


    @Test
    public void updateWithForeignNamespaceLeavesConditionsUntouched() {
        when(selectorMapper.selectById("sel-1")).thenReturn(new SelectorDO());
        when(selectorMapper.updateSelective(any())).thenReturn(0);

        final SelectorDTO dto = new SelectorDTO();
        dto.setId("sel-1");
        dto.setType(1);
        dto.setName("orders");
        final SelectorConditionDTO condition = new SelectorConditionDTO();
        condition.setSelectorId("sel-1");
        condition.setOperator("=");
        condition.setParamName("path");
        condition.setParamType("uri");
        condition.setParamValue("/x");
        dto.setSelectorConditions(Collections.singletonList(condition));
        final int count = selectorService.update(dto);

        assertEquals(0, count);
        verify(selectorConditionMapper, never()).deleteByQuery(org.mockito.ArgumentMatchers.any(SelectorConditionQuery.class));
        org.mockito.Mockito.verifyNoInteractions(selectorEventPublisher);
    }

    private void testUpdate() {
        SelectorDTO selectorDTO = buildSelectorDTO("456");
        selectorDTO.setPluginId("789");
        given(this.selectorMapper.selectById("456")).willReturn(buildSelectorDO());
        given(this.selectorMapper.updateSelective(any())).willReturn(1);
        assertThat(this.selectorService.createOrUpdate(selectorDTO), greaterThan(0));
    }

    private void testCreate() {
        try (MockedStatic<JwtUtils> mocked = mockStatic(JwtUtils.class)) {
            mocked.when(JwtUtils::getUserInfo)
                    .thenAnswer((Answer<UserInfo>) invocation -> UserInfo.builder().userId("1").userName("admin").build());
            SelectorDTO selectorDTO = buildSelectorDTO("");
            given(this.selectorMapper.insertSelective(any())).willReturn(1);
            // Because of the lack of shiro configuration, there would be a NullPointerException here.
            assertThat(this.selectorService.createOrUpdate(selectorDTO), greaterThan(0));
        }
    }

    private void testRegisterCreate() {
        SelectorDTO selectorDTO = buildSelectorDTO("");
        SelectorDO selectorDO = SelectorDO.buildSelectorDO(selectorDTO);
        String selectorId = this.selectorService.registerDefault(selectorDTO);
        assertNotNull(selectorId);
        assertEquals(selectorId.length(), selectorDO.getId().length());
    }

    private void testRegisterUpdate() {
        SelectorDTO selectorDTO = buildSelectorDTO("456");
        String selectorId = this.selectorService.registerDefault(selectorDTO);
        assertNotNull(selectorId);
        assertEquals(selectorId, selectorDTO.getId());
    }

    private void publishEvent() {
        PluginDO pluginDO = buildPluginDO();
        given(this.pluginMapper.selectById(anyString())).willReturn(pluginDO);
    }

    private PluginDO buildPluginDO() {
        PluginDO pluginDO = new PluginDO();
        pluginDO.setName("test");
        pluginDO.setId("789");
        return pluginDO;
    }

    private SelectorDO buildSelectorDO() {
        SelectorDTO selectorDTO = new SelectorDTO();
        selectorDTO.setId("456");
        selectorDTO.setPluginId("789");
        selectorDTO.setName("kuan");
        selectorDTO.setType(SelectorTypeEnum.FULL_FLOW.getCode());
        selectorDTO.setHandle("[{\"upstreamHost\": \"127.0.0.1\", \"protocol\": \"http://\", \"upstreamUrl\": \"anotherUrl\"}]");
        SelectorConditionDTO selectorConditionDTO1 = new SelectorConditionDTO();
        selectorConditionDTO1.setId("111");
        selectorConditionDTO1.setSelectorId("456");
        SelectorConditionDTO selectorConditionDTO2 = new SelectorConditionDTO();
        selectorConditionDTO2.setId("222");
        selectorConditionDTO2.setSelectorId("456");
        selectorDTO.setSelectorConditions(Arrays.asList(selectorConditionDTO1, selectorConditionDTO2));
        SelectorDO selectorDO = SelectorDO.buildSelectorDO(selectorDTO);
        Timestamp now = Timestamp.valueOf(LocalDateTime.now());
        selectorDO.setDateCreated(now);
        selectorDO.setDateUpdated(now);
        return selectorDO;
    }

    private SelectorDTO buildSelectorDTO(final String id) {
        SelectorDTO selectorDTO = new SelectorDTO();
        if (StringUtils.isNotBlank(id)) {
            selectorDTO.setId(id);
        }
        selectorDTO.setName("test-name-" + new Random().nextInt());
        selectorDTO.setEnabled(true);
        selectorDTO.setHandle("[{\"upstreamHost\": \"127.0.0.1\", \"protocol\": \"http://\", \"upstreamUrl\": \"anotherUrl\"}]");
        selectorDTO.setPluginId("789");
        selectorDTO.setType(SelectorTypeEnum.FULL_FLOW.getCode());
        selectorDTO.setLogged(true);
        selectorDTO.setMatchMode(1);
        selectorDTO.setContinued(true);
        selectorDTO.setSort(1);
        selectorDTO.setMatchRestful(false);
        selectorDTO.setLogged(true);
        SelectorConditionDTO selectorConditionDTO1 = new SelectorConditionDTO();
        selectorConditionDTO1.setId("111");
        SelectorConditionDTO selectorConditionDTO2 = new SelectorConditionDTO();
        selectorConditionDTO2.setId("222");
        SelectorConditionDTO selectorConditionDTO3 = new SelectorConditionDTO();
        selectorConditionDTO3.setId("");
        selectorDTO.setSelectorConditions(Arrays.asList(selectorConditionDTO1, selectorConditionDTO2, selectorConditionDTO3));
        return selectorDTO;
    }

    private List<SelectorDO> buildSelectorDOList() {
        return Collections.singletonList(buildSelectorDO());
    }

    private SelectorQuery buildSelectorQuery() {
        SelectorQuery selectorQuery = new SelectorQuery();
        selectorQuery.setPluginId("789");
        selectorQuery.setPageParameter(new PageParameter());
        return selectorQuery;
    }

    private MetaDataRegisterDTO buildMetaDataRegisterDTO() {
        MetaDataRegisterDTO metaDataRegisterDTO = new MetaDataRegisterDTO();
        metaDataRegisterDTO.setAppName("test");
        metaDataRegisterDTO.setPath("/test");
        metaDataRegisterDTO.setHost("127.0.0.1");
        metaDataRegisterDTO.setPort(13307);
        metaDataRegisterDTO.setRpcType("test");
        return metaDataRegisterDTO;
    }

    @Test
    public void enabledByIdsAndNamespaceIdSkipsForeignSelectors() {
        SelectorDO own = new SelectorDO();
        own.setId("sel-own");
        own.setNamespaceId("ns-a");
        own.setPluginId("plugin-1");
        SelectorDO foreign = new SelectorDO();
        foreign.setId("sel-foreign");
        foreign.setNamespaceId("ns-b");
        foreign.setPluginId("plugin-1");
        when(selectorMapper.selectById("sel-own")).thenReturn(own);
        when(selectorMapper.selectById("sel-foreign")).thenReturn(foreign);
        when(selectorMapper.updateEnable(anyString(), any())).thenReturn(1);
        when(selectorConditionMapper.selectByQuery(any())).thenReturn(Collections.emptyList());
        PluginDO pluginDO = new PluginDO();
        pluginDO.setId("plugin-1");
        pluginDO.setName("tcp");
        when(pluginMapper.selectById(anyString())).thenReturn(pluginDO);

        selectorService.enabledByIdsAndNamespaceId(Arrays.asList("sel-own", "sel-foreign"), false, "ns-a");

        verify(selectorMapper).updateEnable("sel-own", false);
        verify(selectorMapper, never()).updateEnable("sel-foreign", false);
    }
}
