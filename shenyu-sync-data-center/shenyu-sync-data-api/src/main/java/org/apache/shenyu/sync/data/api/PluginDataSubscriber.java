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

package org.apache.shenyu.sync.data.api;

import java.util.List;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;

/**
 * The interface Plugin data subscriber.
 */
public interface PluginDataSubscriber {
    
    /**
     * On  subscribe.
     *
     * @param pluginData the plugin data
     */
    default void onSubscribe(PluginData pluginData) {
    }
    
    /**
     * Un subscribe plugin data.
     *
     * @param pluginData the plugin data
     */
    default void unSubscribe(PluginData pluginData) {
    }
    
    /**
     * Refresh  all plugin data.
     */
    default void refreshPluginDataAll() {
    }
    
    /**
     * Clear plugin data before a legacy complete-refresh payload is applied. The payload
     * lets subscribers retire resources for missing plugins while preserving retained ones.
     * @param retained plugins in the replacement group
     */
    default void refreshPluginDataAll(final List<PluginData> retained) {
        refreshPluginDataAll();
    }

    /**
     * Refresh plugin data self.
     *
     * @param pluginDataList the plugin data list
     */
    default void refreshPluginDataSelf(List<PluginData> pluginDataList) {
    }
    
    /**
     * On selector subscribe.
     *
     * @param selectorData the selector data
     */
    default void onSelectorSubscribe(SelectorData selectorData) {
    }
    
    /**
     * Un selector subscribe.
     *
     * @param selectorData the selector data
     */
    default void unSelectorSubscribe(SelectorData selectorData) {
    }
    
    /**
     * Refresh all selector data.
     */
    default void refreshSelectorDataAll() {
    }
    
    /**
     * Refresh selector data.
     *
     * @param selectorDataList the selector data list
     */
    default void refreshSelectorDataSelf(List<SelectorData> selectorDataList) {
    }

    /**
     * Authoritatively replace the selector rows of the namespaces and plugins present
     * in the payload. The default keeps the legacy whole-cache clear for custom subscribers.
     *
     * @param selectorDataList the received data
     */
    default void refreshSelectorDataScoped(List<SelectorData> selectorDataList) {
        refreshSelectorDataAll();
        onSelectorRefresh(selectorDataList);
    }
    
    /**
     * On rule subscribe.
     *
     * @param ruleData the rule data
     */
    default void onRuleSubscribe(RuleData ruleData) {
    }
    
    /**
     * On rule subscribe.
     *
     * @param ruleData the rule data
     */
    default void unRuleSubscribe(RuleData ruleData) {
    }
    
    /**
     * Refresh rule data.
     */
    default void refreshRuleDataAll() {
    }
    
    /**
     * Refresh rule data self.
     *
     * @param ruleDataList the rule data list
     */
    default void refreshRuleDataSelf(List<RuleData> ruleDataList) {
    }

    /**
     * Authoritatively replace the rule rows of the namespaces and plugins present
     * in the payload. The default keeps the legacy whole-cache clear for custom subscribers.
     *
     * @param ruleDataList the received data
     */
    default void refreshRuleDataScoped(List<RuleData> ruleDataList) {
        refreshRuleDataAll();
        onRuleRefresh(ruleDataList);
    }

    /**
     * Refresh a batch, retaining the legacy behavior for custom subscribers.
     *
     * @param dataList the received data
     */
    default void onPluginRefresh(List<PluginData> dataList) {
        refreshPluginDataSelf(dataList);
        dataList.forEach(this::onSubscribe);
    }

    /**
     * Refresh a batch, retaining the legacy behavior for custom subscribers.
     *
     * @param dataList the received data
     */
    default void onSelectorRefresh(List<SelectorData> dataList) {
        refreshSelectorDataSelf(dataList);
        dataList.forEach(this::onSelectorSubscribe);
    }

    /**
     * Refresh a batch, retaining the legacy behavior for custom subscribers.
     *
     * @param dataList the received data
     */
    default void onRuleRefresh(List<RuleData> dataList) {
        refreshRuleDataSelf(dataList);
        dataList.forEach(this::onRuleSubscribe);
    }

    /**
     * Remove cached plugin rows belonging to one namespace before applying a snapshot.
     * The default keeps the legacy whole-cache clear for custom subscribers; override
     * for namespace-scoped cleanup before enabling reconciliation.
     *
     * @param namespaceId namespace to replace
     */
    default void refreshPluginDataNamespace(final String namespaceId) {
        refreshPluginDataAll();
    }

    /**
     * Remove cached selector rows belonging to one namespace before applying a snapshot.
     * The default keeps the legacy whole-cache clear for custom subscribers; override
     * for namespace-scoped cleanup before enabling reconciliation.
     *
     * @param namespaceId namespace to replace
     */
    default void refreshSelectorDataNamespace(final String namespaceId) {
        refreshSelectorDataAll();
    }

    /**
     * Remove cached rule rows belonging to one namespace before applying a snapshot.
     * The default keeps the legacy whole-cache clear for custom subscribers; override
     * for namespace-scoped cleanup before enabling reconciliation.
     *
     * @param namespaceId namespace to replace
     */
    default void refreshRuleDataNamespace(final String namespaceId) {
        refreshRuleDataAll();
    }

    /**
     * Apply an authoritative plugin snapshot while retaining cached rows present in the snapshot.
     * The default equals the legacy whole-group refresh for custom subscribers.
     *
     * @param namespaceId namespace to reconcile
     * @param dataList complete plugin snapshot for the namespace
     */
    default void applyPluginDataSnapshot(final String namespaceId, final List<PluginData> dataList) {
        refreshPluginDataNamespace(namespaceId);
        onPluginRefresh(dataList);
    }

    /**
     * Apply an authoritative selector snapshot while retaining cached rows present in the snapshot.
     * The default equals the legacy whole-group refresh for custom subscribers.
     *
     * @param namespaceId namespace to reconcile
     * @param dataList complete selector snapshot for the namespace
     */
    default void applySelectorDataSnapshot(final String namespaceId, final List<SelectorData> dataList) {
        refreshSelectorDataNamespace(namespaceId);
        onSelectorRefresh(dataList);
    }

    /**
     * Apply an authoritative rule snapshot while retaining cached rows present in the snapshot.
     * The default equals the legacy whole-group refresh for custom subscribers.
     *
     * @param namespaceId namespace to reconcile
     * @param dataList complete rule snapshot for the namespace
     */
    default void applyRuleDataSnapshot(final String namespaceId, final List<RuleData> dataList) {
        refreshRuleDataNamespace(namespaceId);
        onRuleRefresh(dataList);
    }

}
