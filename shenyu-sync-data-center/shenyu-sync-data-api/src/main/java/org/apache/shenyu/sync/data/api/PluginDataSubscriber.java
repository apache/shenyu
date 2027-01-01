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
import java.util.Objects;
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
     * Reject a foreign row before applying any part of a namespace-addressed plugin delivery.
     * Legacy senders may omit row namespaces. Such rows cannot establish an authoritative absence.
     *
     * @param namespaceId trusted receiving namespace
     * @param plugins plugin rows received from Admin
     */
    static void verifyPluginNamespaces(final String namespaceId, final List<PluginData> plugins) {
        if (Objects.nonNull(plugins) && plugins.stream().anyMatch(row -> Objects.isNull(row)
                || Objects.nonNull(row.getNamespaceId()) && !namespaceId.equals(row.getNamespaceId()))) {
            throw new IllegalArgumentException("Plugin row namespace does not match the receiving namespace");
        }
    }

    /**
     * Notify interested resource owners about plugins absent from an authoritative namespace snapshot.
     * The transport supplies its trusted namespace and the complete, explicitly present array.
     * Existing cache publication and custom subscriber callbacks retain their usual ordering.
     *
     * @param namespaceId receiving namespace
     * @param plugins complete plugin rows
     */
    default void reconcilePluginResources(String namespaceId, List<PluginData> plugins) {
    }

    /**
     * Notify an optional resource owner that the local management API explicitly removed its plugin.
     * @param namespaceId namespace configured on this gateway
     * @param pluginName removed plugin
     */
    default void removePluginResources(String namespaceId, String pluginName) {
    }

    /**
     * Begin a legacy whole-group refresh. A resource-aware subscriber can keep its usable plugin
     * rows visible while preparing a replacement. Other subscribers retain their original clear.
     * @param namespaceId receiving namespace
     * @param plugins full array, or null when missing
     */
    default void preparePluginRefresh(String namespaceId, List<PluginData> plugins) {
        reconcilePluginResources(namespaceId, plugins);
        refreshPluginDataAll();
    }

    /**
     * Apply a received row and report whether its resource owner accepted it. A later explicit
     * delivery of the same desired configuration can retry only those rows that were rejected.
     * @param pluginData received plugin row
     * @return true unless an opted-in resource owner rejected the candidate
     */
    default boolean trySubscribePlugin(PluginData pluginData) {
        onSubscribe(pluginData);
        return true;
    }

    /**
     * Refresh all selector data.
     */
    default void refreshSelectorDataAll() {
    }

    /**
     * Clear the selector group before a legacy replay. Resource owners can distinguish
     * omitted rows from rows about to be republished by onSelectorRefresh.
     * @param rows complete replacement group
     */
    default void prepareSelectorRefresh(List<SelectorData> rows) {
        refreshSelectorDataAll();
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
     * Clear the rule group before a legacy replay. Resource owners can distinguish
     * omitted rows from rows about to be republished by onRuleRefresh.
     * @param rows complete replacement group
     */
    default void prepareRuleRefresh(List<RuleData> rows) {
        refreshRuleDataAll();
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
