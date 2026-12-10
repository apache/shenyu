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

package org.apache.shenyu.admin.service.permission;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.mapper.PluginMapper;
import org.apache.shenyu.admin.mapper.RuleMapper;
import org.apache.shenyu.admin.mapper.SelectorMapper;
import org.apache.shenyu.admin.model.dto.RuleDTO;
import org.apache.shenyu.admin.model.dto.SelectorDTO;
import org.apache.shenyu.admin.model.entity.PluginDO;
import org.apache.shenyu.admin.model.entity.RuleDO;
import org.apache.shenyu.admin.model.entity.SelectorDO;
import org.apache.shenyu.admin.utils.ResourceUtil;
import org.apache.shenyu.common.constant.AdminConstants;
import org.apache.shiro.SecurityUtils;
import org.apache.shiro.authz.UnauthorizedException;
import org.apache.shiro.subject.Subject;
import org.springframework.stereotype.Service;

import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.Supplier;
import java.util.stream.Collectors;

/**
 * Authorizes selector and rule writes.
 *
 * <p>A write is allowed when the user holds the global {@code system:plugin:*} grant of the action,
 * or the plugin-specific {@code plugin:<name><Selector|Rule>:<action>} grant of every plugin it touches.
 * The grants are those of the global roles of the user, united per object with those of the roles bound
 * to the user in the namespace of that object, so a batch is refused as a whole when one object is not covered.
 * The plugin and the namespace come from the persisted object when one exists, and an object that cannot
 * be resolved is only permitted through the global grant of a global role.
 */
@Service
public class PluginDataPermissionChecker {

    private static final String GLOBAL_EDIT = "system:plugin:edit";

    private static final String GLOBAL_DISABLE = "system:plugin:disable";

    private static final String GLOBAL_DELETE = "system:plugin:delete";

    private final SelectorMapper selectorMapper;

    private final RuleMapper ruleMapper;

    private final PluginMapper pluginMapper;

    private final NamespacePermissionResolver namespacePermissionResolver;

    public PluginDataPermissionChecker(final SelectorMapper selectorMapper,
                                       final RuleMapper ruleMapper,
                                       final PluginMapper pluginMapper,
                                       final NamespacePermissionResolver namespacePermissionResolver) {
        this.selectorMapper = selectorMapper;
        this.ruleMapper = ruleMapper;
        this.pluginMapper = pluginMapper;
        this.namespacePermissionResolver = namespacePermissionResolver;
    }

    /**
     * Check the create selector request.
     *
     * @param selectorDTO selector
     */
    public void checkCreateSelector(final SelectorDTO selectorDTO) {
        // createOrUpdate turns a request carrying an id into an update of the persisted selector
        if (!StringUtils.isEmpty(selectorDTO.getId())) {
            checkUpdateSelector(selectorDTO.getId());
            return;
        }
        check(GLOBAL_EDIT, AdminConstants.PLUGIN_TYPE_SELECTOR_ADD, () -> targetOfNewSelector(selectorDTO));
    }

    /**
     * Check the update selector request.
     *
     * @param id selector id
     */
    public void checkUpdateSelector(final String id) {
        check(GLOBAL_EDIT, AdminConstants.PLUGIN_TYPE_SELECTOR_EDIT, () -> targetsOfSelectors(Collections.singleton(id)));
    }

    /**
     * Check the batch enable selector request.
     *
     * @param ids selector ids
     */
    public void checkEnableSelectors(final List<String> ids) {
        check(GLOBAL_DISABLE, AdminConstants.PLUGIN_TYPE_SELECTOR_EDIT, () -> targetsOfSelectors(ids));
    }

    /**
     * Check the batch delete selector request.
     *
     * @param ids selector ids
     */
    public void checkDeleteSelectors(final List<String> ids) {
        check(GLOBAL_DELETE, AdminConstants.PLUGIN_TYPE_SELECTOR_DELETE, () -> targetsOfSelectors(ids));
    }

    /**
     * Check the create rule request.
     *
     * @param ruleDTO rule
     */
    public void checkCreateRule(final RuleDTO ruleDTO) {
        // createOrUpdate turns a request carrying an id into an update of the persisted rule
        if (!StringUtils.isBlank(ruleDTO.getId())) {
            checkUpdateRule(ruleDTO.getId());
            return;
        }
        check(GLOBAL_EDIT, AdminConstants.PLUGIN_TYPE_RULE_ADD, () -> targetsOfSelectors(Collections.singleton(ruleDTO.getSelectorId())));
    }

    /**
     * Check the update rule request.
     *
     * @param id rule id
     */
    public void checkUpdateRule(final String id) {
        check(GLOBAL_EDIT, AdminConstants.PLUGIN_TYPE_RULE_EDIT, () -> targetsOfRules(Collections.singleton(id)));
    }

    /**
     * Check the batch enable rule request.
     *
     * @param ids rule ids
     */
    public void checkEnableRules(final List<String> ids) {
        check(GLOBAL_DISABLE, AdminConstants.PLUGIN_TYPE_RULE_EDIT, () -> targetsOfRules(ids));
    }

    /**
     * Check the batch delete rule request.
     *
     * @param ids rule ids
     */
    public void checkDeleteRules(final List<String> ids) {
        check(GLOBAL_DELETE, AdminConstants.PLUGIN_TYPE_RULE_DELETE, () -> targetsOfRules(ids));
    }

    /**
     * Check the grants against the targets, which map a namespace to the names of the plugins written in it.
     */
    private void check(final String globalPermission, final String pluginAction, final Supplier<Map<String, Set<String>>> targets) {
        final Subject subject = SecurityUtils.getSubject();
        if (subject.isPermitted(globalPermission)) {
            return;
        }
        final Map<String, Set<String>> pluginNamesByNamespace = targets.get();
        final Map<String, Boolean> globalGrants = new HashMap<>();
        boolean permitted = !pluginNamesByNamespace.isEmpty();
        for (Map.Entry<String, Set<String>> target : pluginNamesByNamespace.entrySet()) {
            // what the global roles do not grant has to come from the roles bound in the namespace
            final Set<String> required = target.getValue().stream()
                    .map(name -> ResourceUtil.buildPluginPermission(name, pluginAction))
                    .filter(permission -> !globalGrants.computeIfAbsent(permission, key -> subject.isPermitted(key)))
                    .collect(Collectors.toSet());
            permitted = permitted && (required.isEmpty() || isPermittedInNamespace(target.getKey(), globalPermission, required));
        }
        if (!permitted) {
            throw new UnauthorizedException("Subject does not have the permission of the plugin data: " + pluginAction);
        }
    }

    private boolean isPermittedInNamespace(final String namespaceId, final String globalPermission, final Set<String> pluginPermissions) {
        // resolved once for the namespace, however many objects of the call belong to it
        final Set<String> granted = namespacePermissionResolver.getEffectivePermissions(namespaceId);
        return NamespacePermissionResolver.implies(granted, globalPermission)
                || pluginPermissions.stream().allMatch(permission -> NamespacePermissionResolver.implies(granted, permission));
    }

    private Map<String, Set<String>> targetOfNewSelector(final SelectorDTO selectorDTO) {
        final Map<String, String> pluginNames = pluginNamesById(Collections.singleton(selectorDTO.getPluginId()));
        if (pluginNames.isEmpty()) {
            return Collections.emptyMap();
        }
        // nothing is persisted yet, so the namespace is the one the selector is created in
        return Collections.singletonMap(selectorDTO.getNamespaceId(), new HashSet<>(pluginNames.values()));
    }

    private Map<String, Set<String>> targetsOfRules(final Collection<String> ruleIds) {
        final List<String> ids = new ArrayList<>(new HashSet<>(ruleIds));
        if (ids.isEmpty()) {
            return Collections.emptyMap();
        }
        final List<RuleDO> rules = ruleMapper.selectByIds(ids);
        if (rules.size() != ids.size()) {
            return Collections.emptyMap();
        }
        final Map<String, String> pluginNames = pluginNamesBySelectorId(selectorsOf(rules.stream().map(RuleDO::getSelectorId).collect(Collectors.toSet())));
        if (pluginNames.isEmpty()) {
            return Collections.emptyMap();
        }
        final Map<String, Set<String>> targets = new HashMap<>();
        rules.forEach(rule -> targets.computeIfAbsent(rule.getNamespaceId(), namespaceId -> new HashSet<>()).add(pluginNames.get(rule.getSelectorId())));
        return targets;
    }

    private Map<String, Set<String>> targetsOfSelectors(final Collection<String> selectorIds) {
        final List<SelectorDO> selectors = selectorsOf(selectorIds);
        final Map<String, String> pluginNames = pluginNamesBySelectorId(selectors);
        if (pluginNames.isEmpty()) {
            return Collections.emptyMap();
        }
        final Map<String, Set<String>> targets = new HashMap<>();
        selectors.forEach(selector -> targets.computeIfAbsent(selector.getNamespaceId(), namespaceId -> new HashSet<>()).add(pluginNames.get(selector.getId())));
        return targets;
    }

    /**
     * Find the selectors, or none of them when one is missing.
     */
    private List<SelectorDO> selectorsOf(final Collection<String> selectorIds) {
        final Set<String> ids = new HashSet<>(selectorIds);
        if (ids.isEmpty()) {
            return Collections.emptyList();
        }
        final List<SelectorDO> selectors = selectorMapper.selectByIdSet(ids);
        return selectors.size() == ids.size() ? selectors : Collections.emptyList();
    }

    /**
     * Map the selector ids to their plugin names, or to nothing when one plugin is missing.
     */
    private Map<String, String> pluginNamesBySelectorId(final List<SelectorDO> selectors) {
        final Map<String, String> pluginNames = pluginNamesById(selectors.stream().map(SelectorDO::getPluginId).collect(Collectors.toSet()));
        if (pluginNames.isEmpty()) {
            return Collections.emptyMap();
        }
        final Map<String, String> pluginNamesBySelectorId = new HashMap<>();
        selectors.forEach(selector -> pluginNamesBySelectorId.put(selector.getId(), pluginNames.get(selector.getPluginId())));
        return pluginNamesBySelectorId;
    }

    /**
     * Map the plugin ids to their names, or to nothing when one plugin is missing.
     */
    private Map<String, String> pluginNamesById(final Set<String> pluginIds) {
        if (pluginIds.isEmpty()) {
            return Collections.emptyMap();
        }
        final List<PluginDO> plugins = pluginMapper.selectByIds(new ArrayList<>(pluginIds));
        if (plugins.size() != pluginIds.size()) {
            return Collections.emptyMap();
        }
        final Map<String, String> pluginNames = new HashMap<>();
        plugins.forEach(plugin -> pluginNames.put(plugin.getId(), plugin.getName()));
        return pluginNames;
    }
}
