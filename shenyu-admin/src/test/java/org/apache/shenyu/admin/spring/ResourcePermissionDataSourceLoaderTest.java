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

package org.apache.shenyu.admin.spring;

import org.apache.shenyu.admin.model.dto.ShenyuDictDTO;
import org.apache.shenyu.admin.model.entity.ResourceDO;
import org.apache.shenyu.admin.model.vo.ShenyuDictVO;
import org.apache.shenyu.admin.service.PluginService;
import org.apache.shenyu.admin.service.ResourceService;
import org.apache.shenyu.admin.service.ShenyuDictService;
import org.apache.shenyu.common.constant.AdminConstants;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.AdminResourceEnum;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.mockito.InOrder;

import java.util.Arrays;
import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

class ResourcePermissionDataSourceLoaderTest {

    private final PluginService plugins = mock(PluginService.class);

    private final ResourceService resources = mock(ResourceService.class);

    private final ShenyuDictService dictionary = mock(ShenyuDictService.class);

    private final ResourcePermissionDataSourceLoader loader = new ResourcePermissionDataSourceLoader(plugins, resources, dictionary);

    @Test
    void skipsPluginLookupWhenAlreadyInitialized() throws Exception {
        givenFlag("true");
        loader.run(null);
        verifyNoInteractions(plugins, resources);
        verify(dictionary, never()).createOrUpdate(any());
    }

    @Test
    void leavesResetFlagUntouchedWhenNoPluginsAreMissing() throws Exception {
        givenFlag("false");
        when(plugins.listAllNotInResource()).thenReturn(List.of());
        loader.run(null);
        verify(plugins).listAllNotInResource();
        verifyNoInteractions(resources);
        verify(dictionary, never()).createOrUpdate(any());
    }

    @Test
    void createsMenusAndTheirPermissionsBeforeMarkingInitializationComplete() throws Exception {
        when(plugins.listAllNotInResource()).thenReturn(Arrays.asList(plugin("divide"), null, plugin(""), plugin("sign")));
        loader.run(null);

        InOrder order = inOrder(resources, dictionary);
        ArgumentCaptor<List<ResourceDO>> batches = ArgumentCaptor.captor();
        order.verify(resources, times(2)).createResourceBatch(batches.capture());
        ArgumentCaptor<ShenyuDictDTO> flag = ArgumentCaptor.forClass(ShenyuDictDTO.class);
        order.verify(dictionary).createOrUpdate(flag.capture());
        List<ResourceDO> menus = batches.getAllValues().get(0);
        List<ResourceDO> children = batches.getAllValues().get(1);
        assertThat(menus).extracting(ResourceDO::getName).containsExactlyInAnyOrder("divide", "sign");
        assertThat(menus).extracting(ResourceDO::getId).doesNotHaveDuplicates();
        assertThat(children).hasSize(18);
        for (ResourceDO menu : menus) {
            assertThat(menu.getId()).isNotBlank();
            assertThat(menu.getParentId()).isEqualTo(AdminConstants.RESOURCE_PLUGIN_ID);
            assertThat(menu.getResourceType()).isEqualTo(AdminResourceEnum.SECOND_MENU.getCode());
            assertThat(menu.getUrl()).isEqualTo("/plug/" + menu.getName());
            String prefix = "plugin:" + menu.getName();
            assertThat(children).filteredOn(child -> menu.getId().equals(child.getParentId()))
                    .allMatch(child -> child.getIsLeaf() && child.getResourceType() == AdminResourceEnum.THREE_MENU.getCode())
                    .extracting(ResourceDO::getPerms).containsExactlyInAnyOrder(
                            prefix + "Selector:add", prefix + "Selector:query", prefix + "Selector:edit", prefix + "Selector:delete",
                            prefix + "Rule:add", prefix + "Rule:query", prefix + "Rule:edit", prefix + "Rule:delete", prefix + ":modify");
        }
        assertThat(flag.getValue().getId()).isNull();
        assertThat(flag.getValue().getDictCode()).isEqualTo(AdminConstants.DICT_TABLE_FLAG_DICTCODE);
        assertThat(flag.getValue().getDictName()).isEqualTo(AdminConstants.DICT_TABLE_FLAG_DICTNAME);
        assertThat(flag.getValue().getDictValue()).isEqualTo("true");
    }

    @Test
    void updatesExistingFlagAfterReset() throws Exception {
        givenFlag("false");
        when(plugins.listAllNotInResource()).thenReturn(List.of(plugin("divide")));
        loader.run(null);
        ArgumentCaptor<ShenyuDictDTO> flag = ArgumentCaptor.forClass(ShenyuDictDTO.class);
        verify(dictionary).createOrUpdate(flag.capture());
        assertThat(flag.getValue().getId()).isEqualTo("existing");
        assertThat(flag.getValue().getDictValue()).isEqualTo("true");
    }

    @Test
    void propagatesChildInsertFailureWithoutMarkingInitializationComplete() {
        when(plugins.listAllNotInResource()).thenReturn(List.of(plugin("divide")));
        IllegalStateException failure = new IllegalStateException("child insert failed");
        when(resources.createResourceBatch(anyList())).thenReturn(1).thenThrow(failure);
        assertThat(assertThrows(IllegalStateException.class, () -> loader.run(null))).isSameAs(failure);
        verify(dictionary, never()).createOrUpdate(any());
    }

    private void givenFlag(final String value) {
        ShenyuDictVO flag = new ShenyuDictVO();
        flag.setId("existing");
        flag.setDictValue(value);
        when(dictionary.findByDictCodeName(AdminConstants.DICT_TABLE_FLAG_DICTCODE, AdminConstants.DICT_TABLE_FLAG_DICTNAME)).thenReturn(flag);
    }

    private PluginData plugin(final String name) {
        PluginData plugin = new PluginData();
        plugin.setName(name);
        return plugin;
    }
}
