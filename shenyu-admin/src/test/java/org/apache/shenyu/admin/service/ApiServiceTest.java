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

import org.apache.commons.codec.digest.DigestUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.mapper.ApiMapper;
import org.apache.shenyu.admin.mapper.TagMapper;
import org.apache.shenyu.admin.mapper.TagRelationMapper;
import org.apache.shenyu.admin.model.dto.ApiDTO;
import org.apache.shenyu.admin.model.entity.ApiDO;
import org.apache.shenyu.admin.model.entity.MetaDataDO;
import org.apache.shenyu.admin.model.entity.RuleDO;
import org.apache.shenyu.admin.model.entity.SelectorDO;
import org.apache.shenyu.admin.model.entity.TagDO;
import org.apache.shenyu.admin.model.entity.TagRelationDO;
import org.apache.shenyu.admin.model.page.CommonPager;
import org.apache.shenyu.admin.model.page.PageParameter;
import org.apache.shenyu.admin.model.query.ApiQuery;
import org.apache.shenyu.admin.model.vo.ApiVO;
import org.apache.shenyu.admin.service.impl.ApiServiceImpl;
import org.apache.shenyu.admin.utils.ShenyuResultMessage;
import org.apache.shenyu.common.constant.AdminConstants;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shiro.authz.UnauthorizedException;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.ArgumentCaptor;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;

import java.sql.Timestamp;
import java.time.LocalDateTime;
import java.util.Collections;
import java.util.Arrays;
import java.util.List;
import java.util.stream.Collectors;
import java.util.stream.IntStream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.BDDMockito.given;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test cases for ApiService.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class ApiServiceTest {

    @InjectMocks
    private ApiServiceImpl apiService;

    @Mock
    private SelectorService selectorService;
    
    @Mock
    private RuleService ruleService;
    
    @Mock
    private MetaDataService metaDataService;
    
    @Mock
    private ApiMapper apiMapper;

    @Mock
    private TagRelationMapper tagRelationMapper;

    @Mock
    private TagMapper tagMapper;

    @BeforeEach
    public void setUp() {
        apiService = new ApiServiceImpl(selectorService, ruleService,
                metaDataService, apiMapper, tagRelationMapper, tagMapper);
    }

    @Test
    public void testCreateOrUpdate() {
        testCreate();
        testUpdate("123");
    }

    @Test
    public void testUpdateWithEmptyTagIdsClearsRelations() {
        ApiDTO apiDTO = buildApiDTO("123");
        apiDTO.setTagIds(Collections.emptyList());
        when(apiMapper.updateByPrimaryKeySelective(any(ApiDO.class))).thenReturn(1);

        assertEquals(ShenyuResultMessage.UPDATE_SUCCESS, apiService.createOrUpdate(apiDTO));
        verify(tagRelationMapper).deleteByApiId("123");
        verify(tagRelationMapper, never()).batchInsert(anyList());
    }

    @Test
    public void testUpdateWithNullTagIdsKeepsRelations() {
        ApiDTO apiDTO = buildApiDTO("123");
        when(apiMapper.updateByPrimaryKeySelective(any(ApiDO.class))).thenReturn(1);

        assertEquals(ShenyuResultMessage.UPDATE_SUCCESS, apiService.createOrUpdate(apiDTO));
        verify(tagRelationMapper, never()).deleteByApiId("123");
        verify(tagRelationMapper, never()).batchInsert(anyList());
    }

    @Test
    public void testUpdateWithoutDocumentKeepsDocumentAndDigest() {
        ApiDTO apiDTO = buildApiDTO("123");
        apiDTO.setApiDesc("Updated description");
        apiDTO.setDocument(null);
        when(apiMapper.updateByPrimaryKeySelective(any(ApiDO.class))).thenReturn(1);

        assertEquals(ShenyuResultMessage.UPDATE_SUCCESS, apiService.createOrUpdate(apiDTO));

        ArgumentCaptor<ApiDO> captor = ArgumentCaptor.forClass(ApiDO.class);
        verify(apiMapper).updateByPrimaryKeySelective(captor.capture());
        ApiDO update = captor.getValue();
        assertEquals("Updated description", update.getApiDesc());
        assertNull(update.getDocument());
        assertNull(update.getDocumentMd5());
    }

    @Test
    public void testUpdateWithDocumentUpdatesItsDigest() {
        ApiDTO apiDTO = buildApiDTO("123");
        String document = "{\"summary\":\"Replacement\"}";
        apiDTO.setDocument(document);
        when(apiMapper.updateByPrimaryKeySelective(any(ApiDO.class))).thenReturn(1);

        assertEquals(ShenyuResultMessage.UPDATE_SUCCESS, apiService.createOrUpdate(apiDTO));

        ArgumentCaptor<ApiDO> captor = ArgumentCaptor.forClass(ApiDO.class);
        verify(apiMapper).updateByPrimaryKeySelective(captor.capture());
        assertEquals(document, captor.getValue().getDocument());
        assertEquals(DigestUtils.md5Hex(document), captor.getValue().getDocumentMd5());
    }

    @Test
    public void testDelete() {
        List<ApiDO> apis = Collections.singletonList(buildApiDO("123"));
        when(apiMapper.selectByIds(Collections.singletonList("123"))).thenReturn(apis);
        when(apiMapper.deleteByIds(Collections.singletonList("123"))).thenReturn(1);
        assertEquals(StringUtils.EMPTY, apiService.delete(Collections.singletonList("123")));
    }

    @Test
    public void testDeleteCleansRegisteredResources() {
        SelectorDO selector = new SelectorDO();
        selector.setId("selector-1");
        MetaDataDO metadata = new MetaDataDO();
        metadata.setId("metadata-1");
        ApiDO apiDO = buildApiDO("123");
        RuleDO rule = RuleDO.builder().id("rule-1").ruleName(apiDO.getApiPath()).build();
        when(apiMapper.selectByIds(Collections.singletonList("123"))).thenReturn(Collections.singletonList(apiDO));
        when(apiMapper.deleteByIds(Collections.singletonList("123"))).thenReturn(1);
        when(selectorService.findByNameAndPluginNameAndNamespaceId("/string", PluginEnum.DIVIDE.getName(), SYS_DEFAULT_NAMESPACE_ID))
                .thenReturn(selector);
        when(ruleService.listBySelectorIdAndName("selector-1", apiDO.getApiPath())).thenReturn(List.of(rule));
        when(ruleService.hasRulesForSelector("selector-1")).thenReturn(false);
        when(metaDataService.findByPathAndNamespaceId(apiDO.getApiPath(), SYS_DEFAULT_NAMESPACE_ID)).thenReturn(metadata);

        apiService.delete(Collections.singletonList("123"));

        verify(ruleService, times(1)).deleteByIdsAndNamespaceId(Collections.singletonList("rule-1"), SYS_DEFAULT_NAMESPACE_ID);
        verify(selectorService, times(1)).deleteByNamespaceId(Collections.singletonList("selector-1"), SYS_DEFAULT_NAMESPACE_ID);
        verify(metaDataService, times(1)).deleteByIdsAndNamespaceId(Collections.singletonList("metadata-1"), SYS_DEFAULT_NAMESPACE_ID);
        verify(ruleService, never()).deleteForRegistration(anyList(), anyString());
        verify(selectorService, never()).deleteForRegistration(anyList(), anyString());
    }

    @Test
    public void testDeleteIsRejectedWhenRuleCleanupIsDenied() {
        ApiDO apiDO = buildApiDO("123");
        RuleDO rule = RuleDO.builder().id("rule-1").ruleName(apiDO.getApiPath()).build();
        when(apiMapper.selectByIds(Collections.singletonList("123"))).thenReturn(Collections.singletonList(apiDO));
        when(apiMapper.deleteByIds(Collections.singletonList("123"))).thenReturn(1);
        when(selectorService.findByNameAndPluginNameAndNamespaceId("/string", PluginEnum.DIVIDE.getName(), SYS_DEFAULT_NAMESPACE_ID))
                .thenReturn(SelectorDO.builder().id("selector-1").build());
        when(ruleService.listBySelectorIdAndName("selector-1", apiDO.getApiPath())).thenReturn(List.of(rule));
        doThrow(new UnauthorizedException()).when(ruleService)
                .deleteByIdsAndNamespaceId(Collections.singletonList("rule-1"), SYS_DEFAULT_NAMESPACE_ID);

        assertThrows(UnauthorizedException.class, () -> apiService.delete(Collections.singletonList("123")));

        verify(selectorService, never()).deleteByNamespaceId(anyList(), anyString());
        verify(metaDataService, never()).deleteByIdsAndNamespaceId(anyList(), anyString());
    }

    @Test
    public void testRegistrationDeleteUsesUncheckedRegistrationDeletes() {
        SelectorDO selector = new SelectorDO();
        selector.setId("selector-1");
        ApiDO apiDO = buildApiDO("123");
        RuleDO rule = RuleDO.builder().id("rule-1").ruleName(apiDO.getApiPath()).build();
        when(apiMapper.selectByApiPathHttpMethodRpcType(apiDO.getApiPath(), apiDO.getHttpMethod(), apiDO.getRpcType()))
                .thenReturn(Collections.singletonList(apiDO));
        when(apiMapper.deleteByIds(Collections.singletonList("123"))).thenReturn(1);
        when(selectorService.findByNameAndPluginNameAndNamespaceId("/string", PluginEnum.DIVIDE.getName(), SYS_DEFAULT_NAMESPACE_ID))
                .thenReturn(selector);
        when(ruleService.listBySelectorIdAndName("selector-1", apiDO.getApiPath())).thenReturn(List.of(rule));
        when(ruleService.hasRulesForSelector("selector-1")).thenReturn(false);

        assertEquals(1, apiService.deleteByApiPathHttpMethodRpcType(apiDO.getApiPath(), apiDO.getHttpMethod(), apiDO.getRpcType()));

        verify(ruleService).deleteForRegistration(Collections.singletonList("rule-1"), SYS_DEFAULT_NAMESPACE_ID);
        verify(selectorService).deleteForRegistration(Collections.singletonList("selector-1"), SYS_DEFAULT_NAMESPACE_ID);
        verify(ruleService, never()).deleteByIdsAndNamespaceId(anyList(), anyString());
        verify(selectorService, never()).deleteByNamespaceId(anyList(), anyString());
    }

    @Test
    public void testDeleteWhenApiDoesNotExist() {
        when(apiMapper.selectByIds(Collections.singletonList("missing"))).thenReturn(Collections.emptyList());

        assertEquals(AdminConstants.SYS_API_ID_NOT_EXIST, apiService.delete(Collections.singletonList("missing")));
    }

    @Test
    public void testFindById() {
        String id = "123";
        final ApiDO apiDO = buildApiDO(id);
        given(this.apiMapper.selectByPrimaryKey(eq(id))).willReturn(apiDO);
        ApiVO byId = this.apiService.findById(id);
        assertNotNull(byId);
    }

    @Test
    public void testFindByIdWithDocumentNotBlank() {
        String id = "456";
        ApiDTO apiDTO = new ApiDTO();
        apiDTO.setId(id);
        apiDTO.setContextPath("string");
        apiDTO.setApiPath("string");
        apiDTO.setHttpMethod(0);
        apiDTO.setConsume("string");
        apiDTO.setProduce("string");
        apiDTO.setVersion("string");
        apiDTO.setRpcType("string");
        apiDTO.setState(0);
        apiDTO.setApiOwner("string");
        apiDTO.setApiDesc("string");
        apiDTO.setApiSource(0);
        apiDTO.setDocument("{\"module\":\"test-module\",\"requestParameters\":[],\"responseParameters\":[]}");
        ApiDO apiDO = ApiDO.buildApiDO(apiDTO);
        Timestamp now = Timestamp.valueOf(LocalDateTime.now());
        apiDO.setDateCreated(now);
        apiDO.setDateUpdated(now);
        given(this.apiMapper.selectByPrimaryKey(eq(id))).willReturn(apiDO);
        ApiVO byId = this.apiService.findById(id);
        assertNotNull(byId);
        assertNotNull(byId.getRequestParameters());
        assertNotNull(byId.getResponseParameters());
    }

    @Test
    public void testFindByIdWithBlankDocument() {
        String id = "789";
        ApiDTO apiDTO = new ApiDTO();
        apiDTO.setId(id);
        apiDTO.setContextPath("string");
        apiDTO.setApiPath("string");
        apiDTO.setHttpMethod(0);
        apiDTO.setConsume("string");
        apiDTO.setProduce("string");
        apiDTO.setVersion("string");
        apiDTO.setRpcType("string");
        apiDTO.setState(0);
        apiDTO.setApiOwner("string");
        apiDTO.setApiDesc("string");
        apiDTO.setApiSource(0);
        apiDTO.setDocument("");
        ApiDO apiDO = ApiDO.buildApiDO(apiDTO);
        Timestamp now = Timestamp.valueOf(LocalDateTime.now());
        apiDO.setDateCreated(now);
        apiDO.setDateUpdated(now);
        given(this.apiMapper.selectByPrimaryKey(eq(id))).willReturn(apiDO);
        ApiVO byId = this.apiService.findById(id);
        assertNotNull(byId);
    }

    @Test
    public void testListByPage() {
        PageParameter pageParameter = new PageParameter();
        pageParameter.setPageSize(5);
        pageParameter.setTotalCount(10);
        pageParameter.setTotalPage(pageParameter.getTotalCount() / pageParameter.getPageSize());
        ApiQuery apiQuery = new ApiQuery(null, 0, "", pageParameter);
        List<ApiDO> apiDOList = IntStream.range(0, 10).mapToObj(i -> buildApiDO(String.valueOf(i))).collect(Collectors.toList());
        given(this.apiMapper.selectByQuery(apiQuery)).willReturn(apiDOList);
        final CommonPager<ApiVO> apiDOCommonPager = this.apiService.listByPage(apiQuery);
        assertEquals(apiDOCommonPager.getDataList().size(), apiDOList.size());
        verify(tagRelationMapper).selectByApiIds(apiDOList.stream().map(ApiDO::getId).collect(Collectors.toList()));
        verify(tagRelationMapper, never()).selectByQuery(any());
        verify(tagMapper, never()).selectByIds(any());
    }

    @Test
    public void testListByPageBatchesTags() {
        ApiQuery query = new ApiQuery(null, 0, "", new PageParameter());
        given(apiMapper.selectByQuery(query)).willReturn(Arrays.asList(buildApiDO("first"), buildApiDO("second")));
        given(tagRelationMapper.selectByApiIds(Arrays.asList("first", "second"))).willReturn(Arrays.asList(
                TagRelationDO.builder().apiId("first").tagId("tag").build(), TagRelationDO.builder().apiId("second").tagId("tag").build()));
        TagDO tag = new TagDO();
        tag.setId("tag");
        tag.setDateCreated(new Timestamp(0));
        tag.setDateUpdated(new Timestamp(0));
        given(tagMapper.selectByIds(Collections.singletonList("tag"))).willReturn(Collections.singletonList(tag));
        List<ApiVO> result = apiService.listByPage(query).getDataList();
        assertEquals("tag", result.get(0).getTags().get(0).getId());
        assertEquals("tag", result.get(1).getTags().get(0).getId());
        verify(tagMapper).selectByIds(Collections.singletonList("tag"));
        verify(tagRelationMapper, never()).selectByQuery(any());
    }

    private ApiDO buildApiDO(final String id) {
        ApiDO apiDO = ApiDO.buildApiDO(buildApiDTO(id));
        Timestamp now = Timestamp.valueOf(LocalDateTime.now());
        apiDO.setDateCreated(now);
        apiDO.setDateUpdated(now);
        return apiDO;
    }

    private void testCreate() {
        ApiDTO apiDTO = buildApiDTO("");
        assertEquals(ShenyuResultMessage.CREATE_SUCCESS, this.apiService.createOrUpdate(apiDTO));
    }

    private ApiDTO buildApiDTO(final String id) {
        ApiDTO apiDTO = new ApiDTO();
        if (StringUtils.isNotBlank(id)) {
            apiDTO.setId(id);
        }
        apiDTO.setContextPath("string");
        apiDTO.setApiPath("string");
        apiDTO.setHttpMethod(0);
        apiDTO.setConsume("string");
        apiDTO.setProduce("string");
        apiDTO.setVersion("string");
        apiDTO.setRpcType(RpcTypeEnum.HTTP.getName());
        apiDTO.setState(0);
        apiDTO.setApiOwner("string");
        apiDTO.setApiDesc("string");
        apiDTO.setApiSource(0);
        apiDTO.setDocument("{}");
        return apiDTO;
    }

    private void testUpdate(final String id) {
        ApiDTO apiDTO = new ApiDTO();
        apiDTO.setId(id);
        apiDTO.setApiPath("test");
        apiDTO.setDocument("{\n"
            + "    \"module\":\"http-test-controller\"\n"
            + "}");
        assertEquals(ShenyuResultMessage.UPDATE_SUCCESS, this.apiService.createOrUpdate(apiDTO));
    }
}
