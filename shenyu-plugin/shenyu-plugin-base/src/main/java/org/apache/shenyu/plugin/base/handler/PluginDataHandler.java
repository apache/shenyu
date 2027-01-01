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

package org.apache.shenyu.plugin.base.handler;

import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;

import java.util.List;

/**
 * The interface Plugin data handler.
 */
public interface PluginDataHandler {
    
    /**
     * Handler plugin.
     *
     * @param pluginData the plugin data
     */
    default void handlerPlugin(PluginData pluginData) {
    }
    
    /**
     * Remove plugin.
     *
     * @param pluginData the plugin data
     */
    default void removePlugin(PluginData pluginData) {
    }
    
    /**
     * Release owned resources when a complete snapshot omits this plugin. Legacy handlers
     * retain their original update and deletion callbacks.
     *
     * @param namespaceId receiving namespace
     */
    default void onPluginSnapshotAbsent(String namespaceId) {
    }

    /**
     * Keep this plugin's previous metadata available until candidate resource preparation succeeds.
     * @param pluginData synchronized plugin row
     * @return whether this namespace and configuration opt into resource ownership
     */
    default boolean retainsPluginDuringRefresh(PluginData pluginData) {
        return false;
    }

    /**
     * Handler selector.
     *
     * @param selectorData the selector data
     */
    default void handlerSelector(SelectorData selectorData) {
    }
    
    /**
     * Remove selector.
     *
     * @param selectorData the selector data
     */
    default void removeSelector(SelectorData selectorData) {
    }

    /**
     * Reconcile resources when a legacy selector clear also drops the rule cache.
     * @param selectors complete selector group to replay, empty for a clear without replay
     */
    default void reconcileSelectorRefresh(List<SelectorData> selectors) {
    }

    /**
     * Reconcile owned rules against an entire legacy replacement, including rules
     * already evicted from the cache by the preceding selector clear.
     * @param rules complete rule group to replay, empty for a clear without replay
     * @return true if the handler performed its own cleanup and needs no per-row removals
     */
    default boolean reconcileRuleRefresh(List<RuleData> rules) {
        return false;
    }
    
    /**
     * Handler rule.
     *
     * @param ruleData the rule data
     */
    default void handlerRule(RuleData ruleData) {
    }
    
    /**
     * Remove rule.
     *
     * @param ruleData the rule data
     */
    default void removeRule(RuleData ruleData) {
    }
    
    /**
     * Plugin named string.
     *
     * @return the string
     */
    String pluginNamed();
}
