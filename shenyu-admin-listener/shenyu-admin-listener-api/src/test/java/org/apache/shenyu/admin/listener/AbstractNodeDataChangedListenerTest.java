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

package org.apache.shenyu.admin.listener;

import org.apache.shenyu.common.constant.DefaultNodeConstants;
import org.apache.shenyu.common.dto.AppAuthData;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.ProxySelectorData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.junit.jupiter.api.Test;

import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.Map;
import java.util.Optional;
import java.util.Set;

import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

public final class AbstractNodeDataChangedListenerTest {

    private static final String NAMESPACE_ID = "namespace";

    private static final String SECOND_NAMESPACE_ID = "namespace-b";

    private static final String FIRST_PLUGIN = "firstPlugin";

    private static final String SECOND_PLUGIN = "secondPlugin";

    private static final String RETAINED_ID = "retained";

    private static final String ADDED_ID = "added";

    private static final String STALE_ID = "stale";

    @Test
    public void testOnSelectorChangedRefreshReplacesPluginSelectorIds() {
        TestNodeDataChangedListener listener = new TestNodeDataChangedListener();
        listener.putConfig(selectorListKey(FIRST_PLUGIN), Arrays.asList(RETAINED_ID, STALE_ID));
        listener.putConfig(selectorListKey(SECOND_PLUGIN), Arrays.asList(RETAINED_ID, STALE_ID));
        listener.putConfig(selectorDataKey(FIRST_PLUGIN, STALE_ID), new SelectorData());
        listener.putConfig(selectorDataKey(SECOND_PLUGIN, STALE_ID), new SelectorData());

        listener.onSelectorChanged(Arrays.asList(
                selectorData(FIRST_PLUGIN, RETAINED_ID),
                selectorData(SECOND_PLUGIN, RETAINED_ID),
                selectorData(FIRST_PLUGIN, ADDED_ID)), DataEventTypeEnum.REFRESH);

        assertEquals(Arrays.asList(RETAINED_ID, ADDED_ID), listener.config(selectorListKey(FIRST_PLUGIN)));
        assertEquals(Arrays.asList(RETAINED_ID), listener.config(selectorListKey(SECOND_PLUGIN)));
        assertNull(listener.config(selectorDataKey(FIRST_PLUGIN, STALE_ID)));
        assertNull(listener.config(selectorDataKey(SECOND_PLUGIN, STALE_ID)));
        assertTrue(listener.wasDeleted(selectorDataKey(FIRST_PLUGIN, STALE_ID)));
        assertTrue(listener.wasDeleted(selectorDataKey(SECOND_PLUGIN, STALE_ID)));
    }

    @Test
    public void testOnPluginChangedRefreshWithEqualCardinalityRemovesStaleEntries() {
        TestNodeDataChangedListener listener = new TestNodeDataChangedListener();
        final String configKeyPrefix = NAMESPACE_ID + DefaultNodeConstants.JOIN_POINT + "plugin" + DefaultNodeConstants.JOIN_POINT;
        listener.putConfig(configKeyPrefix + DefaultNodeConstants.LIST_STR, Arrays.asList("A", "B", "C", "D"));
        listener.putConfig(configKeyPrefix + "A", pluginData("A"));
        listener.putConfig(configKeyPrefix + "B", pluginData("B"));

        listener.onPluginChanged(Arrays.asList(
                pluginData("C"), pluginData("D"), pluginData("E"), pluginData("F")), DataEventTypeEnum.REFRESH);

        assertNull(listener.config(configKeyPrefix + "A"));
        assertNull(listener.config(configKeyPrefix + "B"));
        assertTrue(listener.wasDeleted(configKeyPrefix + "A"));
        assertTrue(listener.wasDeleted(configKeyPrefix + "B"));
    }

    @Test
    public void testOnSelectorChangedWithNullNamespaceUsesDefaultNamespace() {
        TestNodeDataChangedListener listener = new TestNodeDataChangedListener();
        SelectorData selectorData = SelectorData.builder()
                .pluginName(FIRST_PLUGIN)
                .id(ADDED_ID)
                .build();

        listener.onSelectorChanged(Collections.singletonList(selectorData), DataEventTypeEnum.UPDATE);

        final String configKeyPrefix = SYS_DEFAULT_NAMESPACE_ID + DefaultNodeConstants.JOIN_POINT + "selector" + DefaultNodeConstants.JOIN_POINT;
        assertEquals(Collections.singletonList(ADDED_ID),
                listener.config(configKeyPrefix + FIRST_PLUGIN + DefaultNodeConstants.POINT_LIST));
        assertEquals(selectorData,
                listener.config(configKeyPrefix + FIRST_PLUGIN + DefaultNodeConstants.JOIN_POINT + ADDED_ID));
    }

    @Test
    public void testOnCommonChangedIsolatesEntriesByNamespace() {
        TestNodeDataChangedListener listener = new TestNodeDataChangedListener();
        AppAuthData authA = AppAuthData.builder().namespaceId(NAMESPACE_ID).appKey("app-a").appSecret("secret-a").build();
        AppAuthData authB = AppAuthData.builder().namespaceId(SECOND_NAMESPACE_ID).appKey("app-b").appSecret("secret-b").build();

        listener.onAppAuthChanged(Arrays.asList(authA, authB), DataEventTypeEnum.UPDATE);

        assertEquals(Collections.singletonList("app-a"), listener.config(NAMESPACE_ID + ".auth.list"));
        assertEquals(authA, listener.config(NAMESPACE_ID + ".auth.app-a"));
        assertNull(listener.config(NAMESPACE_ID + ".auth.app-b"));
        assertEquals(Collections.singletonList("app-b"), listener.config(SECOND_NAMESPACE_ID + ".auth.list"));
        assertEquals(authB, listener.config(SECOND_NAMESPACE_ID + ".auth.app-b"));

        listener.putConfig(NAMESPACE_ID + ".plugin.list", Arrays.asList("divide", "sign"));
        listener.putConfig(NAMESPACE_ID + ".plugin.divide", pluginData(NAMESPACE_ID, "divide"));
        listener.putConfig(NAMESPACE_ID + ".plugin.sign", pluginData(NAMESPACE_ID, "sign"));
        listener.putConfig(SECOND_NAMESPACE_ID + ".plugin.list", Collections.singletonList("sign"));
        listener.putConfig(SECOND_NAMESPACE_ID + ".plugin.sign", pluginData(SECOND_NAMESPACE_ID, "sign"));

        listener.onPluginChanged(Arrays.asList(
                pluginData(NAMESPACE_ID, "divide"),
                pluginData(SECOND_NAMESPACE_ID, "sign")), DataEventTypeEnum.DELETE);

        assertNull(listener.config(NAMESPACE_ID + ".plugin.divide"));
        assertEquals(Collections.singletonList("sign"), listener.config(NAMESPACE_ID + ".plugin.list"));
        assertEquals(pluginData(NAMESPACE_ID, "sign"), listener.config(NAMESPACE_ID + ".plugin.sign"));
        assertFalse(listener.wasDeleted(NAMESPACE_ID + ".plugin.sign"));
        assertNull(listener.config(SECOND_NAMESPACE_ID + ".plugin.sign"));
        assertEquals(Collections.emptyList(), listener.config(SECOND_NAMESPACE_ID + ".plugin.list"));
        assertTrue(listener.wasDeleted(SECOND_NAMESPACE_ID + ".plugin.sign"));

        listener.putConfig(NAMESPACE_ID + ".meta.list", Collections.singletonList("m-1"));
        listener.putConfig(NAMESPACE_ID + ".meta.m-1", metaData(NAMESPACE_ID, "m-1"));
        listener.putConfig(SECOND_NAMESPACE_ID + ".meta.list", Collections.singletonList("m-2"));
        listener.putConfig(SECOND_NAMESPACE_ID + ".meta.m-2", metaData(SECOND_NAMESPACE_ID, "m-2"));

        listener.onMetaDataChanged(Arrays.asList(
                metaData(NAMESPACE_ID, "m-1"),
                metaData(SECOND_NAMESPACE_ID, "m-2")), DataEventTypeEnum.DELETE);

        assertNull(listener.config(NAMESPACE_ID + ".meta.m-1"));
        assertEquals(Collections.emptyList(), listener.config(NAMESPACE_ID + ".meta.list"));
        assertFalse(listener.wasDeleted(NAMESPACE_ID + ".meta.m-2"));
        assertNull(listener.config(SECOND_NAMESPACE_ID + ".meta.m-2"));
        assertEquals(Collections.emptyList(), listener.config(SECOND_NAMESPACE_ID + ".meta.list"));
        assertTrue(listener.wasDeleted(SECOND_NAMESPACE_ID + ".meta.m-2"));
    }

    @Test
    public void testOnCommonMultiChangedIsolatesEntriesByNamespace() {
        TestNodeDataChangedListener listener = new TestNodeDataChangedListener();
        listener.putConfig(NAMESPACE_ID + ".selector.divide.list", Collections.singletonList("sel-1"));
        listener.putConfig(NAMESPACE_ID + ".selector.divide.sel-1", selectorData(NAMESPACE_ID, "divide", "sel-1"));
        listener.putConfig(SECOND_NAMESPACE_ID + ".selector.divide.list", Collections.singletonList("sel-2"));
        listener.putConfig(SECOND_NAMESPACE_ID + ".selector.divide.sel-2", selectorData(SECOND_NAMESPACE_ID, "divide", "sel-2"));

        listener.onSelectorChanged(Arrays.asList(
                selectorData(NAMESPACE_ID, "divide", "sel-1"),
                selectorData(SECOND_NAMESPACE_ID, "divide", "sel-2")), DataEventTypeEnum.DELETE);

        assertNull(listener.config(NAMESPACE_ID + ".selector.divide.sel-1"));
        assertNull(listener.config(NAMESPACE_ID + ".selector.divide.list"));
        assertFalse(listener.wasDeleted(NAMESPACE_ID + ".selector.divide.sel-2"));
        assertNull(listener.config(SECOND_NAMESPACE_ID + ".selector.divide.sel-2"));
        assertNull(listener.config(SECOND_NAMESPACE_ID + ".selector.divide.list"));
        assertTrue(listener.wasDeleted(SECOND_NAMESPACE_ID + ".selector.divide.sel-2"));

        listener.putConfig(NAMESPACE_ID + ".rule.divide.sel-1.list", Collections.singletonList("r-1"));
        listener.putConfig(NAMESPACE_ID + ".rule.divide.sel-1.r-1", ruleData(NAMESPACE_ID, "divide", "sel-1", "r-1"));
        listener.putConfig(SECOND_NAMESPACE_ID + ".rule.divide.sel-2.list", Collections.singletonList("r-2"));
        listener.putConfig(SECOND_NAMESPACE_ID + ".rule.divide.sel-2.r-2", ruleData(SECOND_NAMESPACE_ID, "divide", "sel-2", "r-2"));

        listener.onRuleChanged(Arrays.asList(
                ruleData(NAMESPACE_ID, "divide", "sel-1", "r-1"),
                ruleData(SECOND_NAMESPACE_ID, "divide", "sel-2", "r-2")), DataEventTypeEnum.DELETE);

        assertNull(listener.config(NAMESPACE_ID + ".rule.divide.sel-1.r-1"));
        assertNull(listener.config(SECOND_NAMESPACE_ID + ".rule.divide.sel-2.r-2"));
        assertTrue(listener.wasDeleted(SECOND_NAMESPACE_ID + ".rule.divide.sel-2.r-2"));
        assertFalse(listener.wasDeleted(NAMESPACE_ID + ".rule.divide.sel-2.r-2"));

        ProxySelectorData proxyA = proxySelectorData(NAMESPACE_ID, "tcp", "ps-1");
        ProxySelectorData proxyB = proxySelectorData(SECOND_NAMESPACE_ID, "tcp", "ps-2");
        listener.onProxySelectorChanged(Arrays.asList(proxyA, proxyB), DataEventTypeEnum.UPDATE);

        assertEquals(Collections.singletonList("ps-1"), listener.config(NAMESPACE_ID + ".proxy.selector.tcp.list"));
        assertEquals(proxyA, listener.config(NAMESPACE_ID + ".proxy.selector.tcp.ps-1"));
        assertNull(listener.config(NAMESPACE_ID + ".proxy.selector.tcp.ps-2"));
        assertEquals(Collections.singletonList("ps-2"), listener.config(SECOND_NAMESPACE_ID + ".proxy.selector.tcp.list"));
        assertEquals(proxyB, listener.config(SECOND_NAMESPACE_ID + ".proxy.selector.tcp.ps-2"));

        DiscoverySyncData discA = discoverySyncData(NAMESPACE_ID, "divide", "sel-1");
        DiscoverySyncData discB = discoverySyncData(SECOND_NAMESPACE_ID, "divide", "sel-2");
        listener.onDiscoveryUpstreamChanged(Arrays.asList(discA, discB), DataEventTypeEnum.UPDATE);

        assertEquals(Collections.singletonList("sel-1"), listener.config(NAMESPACE_ID + ".discovery.divide.list"));
        assertEquals(discA, listener.config(NAMESPACE_ID + ".discovery.divide.sel-1"));
        assertNull(listener.config(NAMESPACE_ID + ".discovery.divide.sel-2"));
        assertEquals(Collections.singletonList("sel-2"), listener.config(SECOND_NAMESPACE_ID + ".discovery.divide.list"));
        assertEquals(discB, listener.config(SECOND_NAMESPACE_ID + ".discovery.divide.sel-2"));
    }

    @Test
    public void testNullEntriesSkippedAndBlankNamespaceUsesDefault() {
        TestNodeDataChangedListener listener = new TestNodeDataChangedListener();
        SelectorData blankNamespaceSelector = selectorData("", FIRST_PLUGIN, ADDED_ID);
        SelectorData secondNamespaceSelector = selectorData(SECOND_NAMESPACE_ID, FIRST_PLUGIN, RETAINED_ID);

        listener.onSelectorChanged(Arrays.asList(null, blankNamespaceSelector, secondNamespaceSelector), DataEventTypeEnum.UPDATE);

        assertEquals(Collections.singletonList(ADDED_ID),
                listener.config(SYS_DEFAULT_NAMESPACE_ID + ".selector." + FIRST_PLUGIN + DefaultNodeConstants.POINT_LIST));
        assertEquals(blankNamespaceSelector,
                listener.config(SYS_DEFAULT_NAMESPACE_ID + ".selector." + FIRST_PLUGIN + DefaultNodeConstants.JOIN_POINT + ADDED_ID));
        assertEquals(Collections.singletonList(RETAINED_ID),
                listener.config(SECOND_NAMESPACE_ID + ".selector." + FIRST_PLUGIN + DefaultNodeConstants.POINT_LIST));
        assertEquals(secondNamespaceSelector,
                listener.config(SECOND_NAMESPACE_ID + ".selector." + FIRST_PLUGIN + DefaultNodeConstants.JOIN_POINT + RETAINED_ID));
    }

    private static PluginData pluginData(final String name) {
        return pluginData(NAMESPACE_ID, name);
    }

    private static PluginData pluginData(final String namespaceId, final String name) {
        return PluginData.builder()
                .namespaceId(namespaceId)
                .name(name)
                .build();
    }

    private static MetaData metaData(final String namespaceId, final String id) {
        return MetaData.builder()
                .namespaceId(namespaceId)
                .id(id)
                .build();
    }

    private static SelectorData selectorData(final String pluginName, final String selectorId) {
        return selectorData(NAMESPACE_ID, pluginName, selectorId);
    }

    private static SelectorData selectorData(final String namespaceId, final String pluginName, final String selectorId) {
        return SelectorData.builder()
                .namespaceId(namespaceId)
                .pluginName(pluginName)
                .id(selectorId)
                .build();
    }

    private static RuleData ruleData(final String namespaceId, final String pluginName,
                                     final String selectorId, final String ruleId) {
        return RuleData.builder()
                .namespaceId(namespaceId)
                .pluginName(pluginName)
                .selectorId(selectorId)
                .id(ruleId)
                .build();
    }

    private static ProxySelectorData proxySelectorData(final String namespaceId, final String pluginName, final String id) {
        ProxySelectorData data = new ProxySelectorData();
        data.setNamespaceId(namespaceId);
        data.setPluginName(pluginName);
        data.setId(id);
        return data;
    }

    private static DiscoverySyncData discoverySyncData(final String namespaceId, final String pluginName, final String selectorId) {
        DiscoverySyncData data = new DiscoverySyncData();
        data.setNamespaceId(namespaceId);
        data.setPluginName(pluginName);
        data.setSelectorId(selectorId);
        return data;
    }

    private static String selectorListKey(final String pluginName) {
        return NAMESPACE_ID + ".selector." + pluginName + DefaultNodeConstants.POINT_LIST;
    }

    private static String selectorDataKey(final String pluginName, final String selectorId) {
        return NAMESPACE_ID + ".selector." + pluginName + DefaultNodeConstants.JOIN_POINT + selectorId;
    }

    private static final class TestNodeDataChangedListener extends AbstractNodeDataChangedListener {

        private final Map<String, Object> configs = new HashMap<>();

        private final Set<String> deletedDataIds = new HashSet<>();

        private TestNodeDataChangedListener() {
            super(new ChangeData("plugin", "selector", "rule", "auth", "meta", "proxy.selector", "discovery"));
        }

        @Override
        public void doPublishConfig(final String dataId, final Object data) {
            configs.put(dataId, data);
        }

        @Override
        protected void doDelConfig(final String dataId) {
            configs.remove(dataId);
            deletedDataIds.add(dataId);
        }

        @Override
        public String getConfig(final String dataId) {
            return Optional.ofNullable(configs.get(dataId))
                    .map(GsonUtils.getInstance()::toJson)
                    .orElse(null);
        }

        private void putConfig(final String dataId, final Object data) {
            configs.put(dataId, data);
        }

        private Object config(final String dataId) {
            return configs.get(dataId);
        }

        private boolean wasDeleted(final String dataId) {
            return deletedDataIds.contains(dataId);
        }
    }
}
