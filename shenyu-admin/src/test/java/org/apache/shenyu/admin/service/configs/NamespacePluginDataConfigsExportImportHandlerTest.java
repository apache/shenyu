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

package org.apache.shenyu.admin.service.configs;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.model.dto.NamespacePluginDTO;
import org.apache.shenyu.admin.model.result.ConfigImportResult;
import org.apache.shenyu.admin.model.vo.NamespacePluginVO;
import org.apache.shenyu.admin.service.NamespacePluginService;
import org.apache.shenyu.common.constant.ExportImportConstants;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.same;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class NamespacePluginDataConfigsExportImportHandlerTest {

    private final NamespacePluginService service = mock(NamespacePluginService.class);

    private final NamespacePluginDataConfigsExportImportHandler handler = new NamespacePluginDataConfigsExportImportHandler(service);

    @Test
    void skipsEmptyNamespace() {
        when(service.listAllData("source")).thenReturn(List.of());
        assertTrue(handler.configsExport("source").isEmpty());
    }

    @Test
    void transfersPluginConfigurationWithoutSourceNamespace() {
        NamespacePluginVO plugin = new NamespacePluginVO();
        plugin.setNamespaceId("source");
        plugin.setPluginId("plugin-1");
        plugin.setName("divide");
        plugin.setConfig("{\"timeout\":3000}");
        plugin.setEnabled(false);
        when(service.listAllData("source")).thenReturn(List.of(plugin));
        ConfigsImportContext context = new ConfigsImportContext();
        when(service.importData(eq("target"), anyList(), same(context))).thenReturn(ConfigImportResult.success(1));

        handler.configsImport("target", handler.configsExport("source").orElseThrow(), context);

        ArgumentCaptor<List<NamespacePluginDTO>> plugins = ArgumentCaptor.captor();
        verify(service).importData(eq("target"), plugins.capture(), same(context));
        assertEquals(1, plugins.getValue().size());
        NamespacePluginDTO imported = plugins.getValue().get(0);
        assertTrue(StringUtils.isEmpty(imported.getNamespaceId()));
        assertEquals("plugin-1", imported.getPluginId());
        assertEquals("divide", imported.getName());
        assertEquals("{\"timeout\":3000}", imported.getConfig());
        assertEquals(Boolean.FALSE, imported.getEnabled());
        assertEquals(Map.of(ExportImportConstants.NAMESPACE_PLUGIN_IMPORT_SUCCESS_COUNT, 1), context.getResult());
    }
}
