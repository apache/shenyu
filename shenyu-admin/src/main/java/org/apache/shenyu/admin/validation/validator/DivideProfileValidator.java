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

package org.apache.shenyu.admin.validation.validator;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.exception.ShenyuAdminException;
import org.apache.shenyu.admin.mapper.NamespacePluginRelMapper;
import org.apache.shenyu.admin.mapper.RuleMapper;
import org.apache.shenyu.admin.mapper.SelectorMapper;
import org.apache.shenyu.admin.model.entity.SelectorDO;
import org.apache.shenyu.admin.model.vo.NamespacePluginVO;
import org.apache.shenyu.admin.service.DataPermissionChecker;
import org.apache.shenyu.common.dto.convert.plugin.DivideDeveloperProfiles;
import org.apache.shenyu.common.dto.convert.rule.canary.CanaryConfig;
import org.apache.shenyu.common.dto.convert.rule.canary.CanaryConfigValidator;
import org.apache.shenyu.common.enums.PluginEnum;
import org.springframework.stereotype.Component;

import java.util.List;
import java.util.Objects;

/** Validate both directions of the namespace Divide profile to rule contract before publishing. */
@Component
public final class DivideProfileValidator {

    private static final String CANARY_CONFLICT = "Enabled canary conflicts with developer profiles on this Divide selector";

    private final NamespacePluginRelMapper namespacePlugins;

    private final SelectorMapper selectors;

    private final RuleMapper rules;

    private final DataPermissionChecker permissions;

    public DivideProfileValidator(final NamespacePluginRelMapper namespacePlugins, final SelectorMapper selectors,
                                  final RuleMapper rules, final DataPermissionChecker permissions) {
        this.namespacePlugins = namespacePlugins;
        this.selectors = selectors;
        this.rules = rules;
        this.permissions = permissions;
    }

    /**
     * Templates can be installed into any namespace and cannot hold namespace-local selector IDs.
     * @param name plugin name
     * @param config template configuration
     */
    public static void validateTemplate(final String name, final String config) {
        if (PluginEnum.DIVIDE.getName().equals(name) && Objects.nonNull(parse(config))) {
            throw new ShenyuAdminException("Configure Divide developer profiles on the namespace plugin");
        }
    }

    /**
     * Check a policy against the stored namespace plugin, its selectors and their current rules.
     * @param name stored plugin name
     * @param pluginId stored plugin ID
     * @param namespaceId stored namespace ID
     * @param config proposed namespace configuration
     */
    public void validateConfig(final String name, final String pluginId, final String namespaceId, final String config) {
        if (!PluginEnum.DIVIDE.getName().equals(name)) {
            return;
        }
        DivideDeveloperProfiles profiles = parse(config);
        lockAndAuthorize(pluginId, namespaceId, Objects.nonNull(profiles));
        if (Objects.isNull(profiles)) {
            return;
        }
        List<String> participating = profiles.getSelectors().keySet().stream().sorted().toList();
        for (String id : participating) {
            SelectorDO selector = selectors.selectByIdForUpdate(id);
            if (Objects.isNull(selector) || !namespaceId.equals(selector.getNamespaceId()) || !pluginId.equals(selector.getPluginId())) {
                throw new ShenyuAdminException("Developer profiles require an existing Divide selector in this namespace");
            }
        }
        for (String handle : rules.findHandlesBySelectorIdsForUpdate(participating)) {
            if (StringUtils.isNotBlank(handle) && hasEnabledCanary(handle)) {
                throw new ShenyuAdminException(CANARY_CONFLICT);
            }
        }
    }

    /**
     * Check a namespace plugin toggle or removal that would disable or restore a policy.
     * @param plugin stored namespace plugin
     */
    public void authorizeLifecycle(final NamespacePluginVO plugin) {
        if (PluginEnum.DIVIDE.getName().equals(plugin.getName())) {
            lockAndAuthorize(plugin.getPluginId(), plugin.getNamespaceId(), false);
        }
    }

    private void lockAndAuthorize(final String pluginId, final String namespaceId, final boolean enabling) {
        // Serialize policy and enabled-canary writes across Admin nodes until commit. Check the latest
        // stored configuration so a stale concurrent update cannot remove another operator's policy.
        String previous = namespacePlugins.selectConfigForUpdate(pluginId, namespaceId);
        if (enabling || requiresMembership(previous)) {
            permissions.requireNamespaceMember(namespaceId);
        }
    }

    private boolean requiresMembership(final String previous) {
        try {
            return Objects.nonNull(DivideDeveloperProfiles.parse(previous));
        } catch (IllegalArgumentException ex) {
            // A namespace operator can still replace invalid data persisted by an older gateway deployment.
            return true;
        }
    }

    /**
     * Lock the namespace configuration before locking a rule whose Canary status is unknown.
     * @param selector stored target selector
     * @return the current configuration
     */
    public String lockConfiguration(final SelectorDO selector) {
        return namespacePlugins.selectConfigForUpdate(selector.getPluginId(), selector.getNamespaceId());
    }

    /**
     * Check an enabled canary on a rule before saving it.
     * @param selector stored target selector
     * @param config locked namespace configuration
     */
    public void validateEnabledCanary(final SelectorDO selector, final String config) {
        DivideDeveloperProfiles profiles = parse(config);
        if (Objects.nonNull(profiles) && profiles.getSelectors().containsKey(selector.getId())) {
            throw new ShenyuAdminException(CANARY_CONFLICT);
        }
    }

    private static boolean hasEnabledCanary(final String handle) {
        try {
            CanaryConfig canary = CanaryConfigValidator.parseHandle(handle).getCanary();
            return Objects.nonNull(canary) && canary.isEnabled();
        } catch (IllegalArgumentException ex) {
            throw new ShenyuAdminException("Invalid existing Divide rule on a developer profile selector", ex);
        }
    }

    private static DivideDeveloperProfiles parse(final String config) {
        try {
            return DivideDeveloperProfiles.parse(config);
        } catch (IllegalArgumentException ex) {
            throw new ShenyuAdminException(ex.getMessage(), ex);
        }
    }
}
