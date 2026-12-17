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

import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import com.google.gson.JsonSyntaxException;
import org.apache.shenyu.admin.model.result.ConfigImportResult;
import org.apache.shenyu.admin.model.vo.AppAuthVO;
import org.apache.shenyu.admin.model.vo.DiscoveryUpstreamVO;
import org.apache.shenyu.admin.model.vo.DiscoveryVO;
import org.apache.shenyu.admin.model.vo.MetaDataVO;
import org.apache.shenyu.admin.model.vo.PluginHandleVO;
import org.apache.shenyu.admin.model.vo.PluginVO;
import org.apache.shenyu.admin.model.vo.RuleVO;
import org.apache.shenyu.admin.model.vo.SelectorVO;
import org.apache.shenyu.admin.model.vo.ShenyuDictVO;
import org.apache.shenyu.admin.service.AppAuthService;
import org.apache.shenyu.admin.service.DiscoveryService;
import org.apache.shenyu.admin.service.DiscoveryUpstreamService;
import org.apache.shenyu.admin.service.MetaDataService;
import org.apache.shenyu.admin.service.PluginHandleService;
import org.apache.shenyu.admin.service.PluginService;
import org.apache.shenyu.admin.service.ProxySelectorService;
import org.apache.shenyu.admin.service.RuleService;
import org.apache.shenyu.admin.service.SelectorService;
import org.apache.shenyu.admin.service.ShenyuDictService;
import org.apache.shenyu.common.constant.ExportImportConstants;
import org.apache.shenyu.common.dto.ProxySelectorData;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.same;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Tests the JSON exchanged between configuration export and import handlers.
 */
public final class ConfigsExportImportHandlerTest {

    private static final String SOURCE = "source";

    private static final String TARGET = "target";

    private static final ConfigImportResult SUCCESS = ConfigImportResult.success(1);

    private static final ConfigImportResult FAILURE = ConfigImportResult.fail(0, "duplicate");

    private final ConfigsImportContext context = new ConfigsImportContext();

    @Test
    public void testAuthRoundTrip() {
        AppAuthVO record = new AppAuthVO();
        record.setAppKey("client");
        record.setUserId("owner");
        record.setNamespaceId(SOURCE);
        AppAuthService service = mock(AppAuthService.class);
        when(service.listAllDataByNamespace(SOURCE)).thenReturn(List.of()).thenReturn(List.of(record));
        when(service.importData(eq(TARGET), anyList())).thenReturn(SUCCESS, FAILURE);

        assertRoundTrip(new AuthConfigsExportImportHandler(service), ConfigsExportImportEnum.Auth,
                ExportImportConstants.AUTH_IMPORT_SUCCESS_COUNT, ExportImportConstants.AUTH_IMPORT_FAIL_MESSAGE);

        verify(service, times(2)).importData(eq(TARGET), argThat(items -> items.size() == 1
                && "client".equals(items.get(0).getAppKey()) && "owner".equals(items.get(0).getUserId())));
    }

    @Test
    public void testDictRoundTrip() {
        ShenyuDictVO record = new ShenyuDictVO();
        record.setDictCode("method");
        record.setDictValue("GET");
        ShenyuDictService service = mock(ShenyuDictService.class);
        when(service.listAllData()).thenReturn(List.of()).thenReturn(List.of(record));
        when(service.importData(anyList())).thenReturn(SUCCESS, FAILURE);

        assertRoundTrip(new DictDataConfigsExportImportHandler(service), ConfigsExportImportEnum.Dict,
                ExportImportConstants.DICT_IMPORT_SUCCESS_COUNT, ExportImportConstants.DICT_IMPORT_FAIL_MESSAGE);

        verify(service, times(2)).importData(argThat(items -> items.size() == 1
                && "method".equals(items.get(0).getDictCode()) && "GET".equals(items.get(0).getDictValue())));
    }

    @Test
    public void testSelectorRoundTrip() {
        SelectorVO record = new SelectorVO();
        record.setPluginId("plugin-1");
        record.setName("orders");
        record.setNamespaceId(SOURCE);
        SelectorService service = mock(SelectorService.class);
        when(service.listAllDataByNamespaceId(SOURCE)).thenReturn(List.of()).thenReturn(List.of(record));
        when(service.importData(eq(TARGET), anyList(), same(context))).thenReturn(SUCCESS, FAILURE);

        assertRoundTrip(new SelectorDataConfigsExportImportHandler(service), ConfigsExportImportEnum.Selector,
                ExportImportConstants.SELECTOR_IMPORT_SUCCESS_COUNT, ExportImportConstants.SELECTOR_IMPORT_FAIL_MESSAGE);

        verify(service, times(2)).importData(eq(TARGET), argThat(items -> items.size() == 1
                && "plugin-1".equals(items.get(0).getPluginId()) && "orders".equals(items.get(0).getName())), same(context));
    }

    @Test
    public void testMetaRoundTrip() {
        MetaDataVO record = new MetaDataVO();
        record.setPath("/orders/**");
        record.setRpcType("http");
        record.setNamespaceId(SOURCE);
        MetaDataService service = mock(MetaDataService.class);
        when(service.listAllDataByNamespaceId(SOURCE)).thenReturn(List.of()).thenReturn(List.of(record));
        when(service.importData(eq(TARGET), anyList())).thenReturn(SUCCESS, FAILURE);

        assertRoundTrip(new MetadataConfigsExportImportHandler(service), ConfigsExportImportEnum.Meta,
                ExportImportConstants.META_IMPORT_SUCCESS_COUNT, ExportImportConstants.META_IMPORT_FAIL_MESSAGE);

        verify(service, times(2)).importData(eq(TARGET), argThat(items -> items.size() == 1
                && "/orders/**".equals(items.get(0).getPath()) && "http".equals(items.get(0).getRpcType())));
    }

    @Test
    public void testDiscoveryRoundTrip() {
        DiscoveryVO record = new DiscoveryVO();
        record.setDiscoveryName("registry");
        record.setDiscoveryType("zookeeper");
        record.setNamespaceId(SOURCE);
        DiscoveryService service = mock(DiscoveryService.class);
        when(service.listAllDataByNamespaceId(SOURCE)).thenReturn(List.of()).thenReturn(List.of(record));
        when(service.importData(eq(TARGET), anyList(), same(context))).thenReturn(SUCCESS, FAILURE);

        assertRoundTrip(new DiscoveryDataConfigsExportImportHandler(service), ConfigsExportImportEnum.Discovery,
                ExportImportConstants.DISCOVERY_IMPORT_SUCCESS_COUNT, ExportImportConstants.DISCOVERY_IMPORT_FAIL_MESSAGE);

        verify(service, times(2)).importData(eq(TARGET), argThat(items -> items.size() == 1
                && "registry".equals(items.get(0).getName()) && "zookeeper".equals(items.get(0).getType())), same(context));
    }

    @Test
    public void testRuleRoundTrip() {
        RuleVO record = new RuleVO();
        record.setSelectorId("selector-1");
        record.setHandle("{\"timeout\":500}");
        RuleService service = mock(RuleService.class);
        when(service.listAllDataByNamespaceId(SOURCE)).thenReturn(List.of()).thenReturn(List.of(record));
        when(service.importData(eq(TARGET), anyList(), same(context))).thenReturn(SUCCESS, FAILURE);

        assertRoundTrip(new RuleDataConfigsExportImportHandler(service), ConfigsExportImportEnum.Rule,
                ExportImportConstants.RULE_IMPORT_SUCCESS_COUNT, ExportImportConstants.RULE_IMPORT_FAIL_MESSAGE);

        verify(service, times(2)).importData(eq(TARGET), argThat(items -> items.size() == 1
                && "selector-1".equals(items.get(0).getSelectorId()) && "{\"timeout\":500}".equals(items.get(0).getHandle())), same(context));
    }

    @Test
    public void testProxySelectorRoundTrip() {
        ProxySelectorData record = new ProxySelectorData();
        record.setPluginName("tcp");
        record.setForwardPort(8080);
        record.setNamespaceId(SOURCE);
        ProxySelectorService service = mock(ProxySelectorService.class);
        when(service.listAllByNamespaceId(SOURCE)).thenReturn(List.of()).thenReturn(List.of(record));
        when(service.importData(eq(TARGET), anyList(), same(context))).thenReturn(SUCCESS, FAILURE);

        assertRoundTrip(new ProxySelectorDataConfigsExportImportHandler(service), ConfigsExportImportEnum.ProxySelector,
                ExportImportConstants.PROXY_SELECTOR_IMPORT_SUCCESS_COUNT, ExportImportConstants.PROXY_SELECTOR_IMPORT_FAIL_MESSAGE);

        verify(service, times(2)).importData(eq(TARGET), argThat(items -> items.size() == 1
                && "tcp".equals(items.get(0).getPluginName()) && Integer.valueOf(8080).equals(items.get(0).getForwardPort())), same(context));
    }

    @Test
    public void testPluginTemplateRoundTrip() {
        PluginVO record = new PluginVO();
        record.setName("divide");
        record.setConfig("{\"enabled\":true}");
        PluginService service = mock(PluginService.class);
        when(service.listAllData()).thenReturn(List.of()).thenReturn(List.of(record));
        when(service.importData(anyList(), same(context))).thenReturn(SUCCESS, FAILURE);

        assertRoundTrip(new PluginTemplateDataConfigsExportImportHandler(service), ConfigsExportImportEnum.PluginTemplate,
                ExportImportConstants.PLUGIN_IMPORT_SUCCESS_COUNT, ExportImportConstants.PLUGIN_IMPORT_FAIL_MESSAGE);

        verify(service, times(2)).importData(argThat(items -> items.size() == 1
                && "divide".equals(items.get(0).getName()) && "{\"enabled\":true}".equals(items.get(0).getConfig())), same(context));
    }

    @Test
    public void testPluginHandleRoundTrip() {
        PluginHandleVO record = new PluginHandleVO();
        record.setPluginId("plugin-1");
        record.setField("timeout");
        PluginHandleService service = mock(PluginHandleService.class);
        when(service.listAllData()).thenReturn(List.of()).thenReturn(List.of(record));
        when(service.importData(anyList(), same(context))).thenReturn(SUCCESS, FAILURE);

        assertRoundTrip(new PluginHandleDataConfigsExportImportHandler(service), ConfigsExportImportEnum.PluginHandle,
                ExportImportConstants.PLUGIN_HANDLE_IMPORT_SUCCESS_COUNT, ExportImportConstants.PLUGIN_HANDLE_IMPORT_FAIL_MESSAGE);

        verify(service, times(2)).importData(argThat(items -> items.size() == 1
                && "plugin-1".equals(items.get(0).getPluginId()) && "timeout".equals(items.get(0).getField())), same(context));
    }

    @Test
    public void testDiscoveryUpstreamRoundTrip() {
        DiscoveryUpstreamVO record = new DiscoveryUpstreamVO();
        record.setDiscoveryHandlerId("handler-1");
        record.setWeight(35);
        DiscoveryUpstreamService service = mock(DiscoveryUpstreamService.class);
        when(service.listAllDataByNamespaceId(SOURCE)).thenReturn(List.of()).thenReturn(List.of(record));
        when(service.importData(eq(TARGET), anyList(), same(context))).thenReturn(SUCCESS, FAILURE);

        assertRoundTrip(new DiscoveryUpstreamDataConfigsExportImportHandler(service), ConfigsExportImportEnum.DiscoveryUpstream,
                ExportImportConstants.DISCOVERY_UPSTREAM_IMPORT_SUCCESS_COUNT, ExportImportConstants.DISCOVERY_UPSTREAM_IMPORT_FAIL_MESSAGE);

        verify(service, times(2)).importData(eq(TARGET), argThat(items -> items.size() == 1
                && "handler-1".equals(items.get(0).getDiscoveryHandlerId()) && Integer.valueOf(35).equals(items.get(0).getWeight())), same(context));
    }

    @Test
    public void testPartialSelectorImportPreservesNestedRulesAndPreviousResults() {
        SelectorService service = mock(SelectorService.class);
        SelectorDataConfigsExportImportHandler handler = new SelectorDataConfigsExportImportHandler(service);
        context.getResult().put(ExportImportConstants.PLUGIN_IMPORT_SUCCESS_COUNT, 3);
        when(service.importData(eq(TARGET), anyList(), same(context))).thenReturn(ConfigImportResult.fail(1, "duplicate orders"));
        String json = """
                [{"name":"payments","selectorRules":[{"name":"refund"}]}, {"name":"orders"}]
                """;

        handler.configsImport(TARGET, json, context);

        verify(service).importData(eq(TARGET), argThat(items -> items.size() == 2
                && "refund".equals(items.get(0).getSelectorRules().get(0).getName())
                && "orders".equals(items.get(1).getName())), same(context));
        assertEquals(Map.of(ExportImportConstants.PLUGIN_IMPORT_SUCCESS_COUNT, 3,
                ExportImportConstants.SELECTOR_IMPORT_SUCCESS_COUNT, 1,
                ExportImportConstants.SELECTOR_IMPORT_FAIL_MESSAGE, "duplicate orders"), context.getResult());
    }

    @Test
    public void testMalformedDictionaryDoesNotReachService() {
        ShenyuDictService service = mock(ShenyuDictService.class);
        DictDataConfigsExportImportHandler handler = new DictDataConfigsExportImportHandler(service);

        assertThrows(JsonSyntaxException.class, () -> handler.configsImport(TARGET, "[{", context));
        verifyNoInteractions(service);
        assertTrue(context.getResult().isEmpty());
    }

    private void assertRoundTrip(final ConfigsExportImportHandler handler, final ConfigsExportImportEnum type,
                                 final String countKey, final String failureKey) {
        assertEquals(type, handler.configsEnum());
        assertTrue(handler.configsExport(SOURCE).isEmpty());
        String json = handler.configsExport(SOURCE).orElseThrow();
        JsonObject item = JsonParser.parseString(json).getAsJsonArray().get(0).getAsJsonObject();
        assertTrue(!item.has("namespaceId") || item.get("namespaceId").isJsonNull());

        handler.configsImport(TARGET, json, context);
        assertEquals(Map.of(countKey, 1), context.getResult());

        handler.configsImport(TARGET, json, context);
        assertEquals(Map.of(countKey, 0, failureKey, "duplicate"), context.getResult());
    }
}
