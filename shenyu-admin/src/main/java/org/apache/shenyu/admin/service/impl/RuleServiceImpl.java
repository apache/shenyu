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

package org.apache.shenyu.admin.service.impl;

import com.github.pagehelper.Page;
import com.github.pagehelper.PageHelper;
import com.github.pagehelper.PageInfo;
import com.google.common.collect.Lists;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.aspect.annotation.DataPermission;
import org.apache.shenyu.admin.aspect.annotation.Pageable;
import org.apache.shenyu.admin.exception.ShenyuAdminException;
import org.apache.shenyu.admin.mapper.AgentGatewayImportMapper;
import org.apache.shenyu.admin.mapper.PluginMapper;
import org.apache.shenyu.admin.mapper.RuleConditionMapper;
import org.apache.shenyu.admin.mapper.RuleMapper;
import org.apache.shenyu.admin.mapper.SelectorMapper;
import org.apache.shenyu.admin.mapper.ShenyuDictMapper;
import org.apache.shenyu.admin.model.dto.RuleConditionDTO;
import org.apache.shenyu.admin.model.dto.RuleDTO;
import org.apache.shenyu.admin.model.entity.PluginDO;
import org.apache.shenyu.admin.model.entity.RuleConditionDO;
import org.apache.shenyu.admin.model.entity.RuleDO;
import org.apache.shenyu.admin.model.entity.SelectorDO;
import org.apache.shenyu.admin.model.event.rule.RuleCreatedEvent;
import org.apache.shenyu.admin.model.event.selector.BatchSelectorDeletedEvent;
import org.apache.shenyu.admin.model.page.CommonPager;
import org.apache.shenyu.admin.model.page.PageCondition;
import org.apache.shenyu.admin.model.page.PageResultUtils;
import org.apache.shenyu.admin.model.query.RuleConditionQuery;
import org.apache.shenyu.admin.model.query.RuleQuery;
import org.apache.shenyu.admin.model.query.RuleQueryCondition;
import org.apache.shenyu.admin.model.result.ConfigImportResult;
import org.apache.shenyu.admin.model.vo.RuleConditionVO;
import org.apache.shenyu.admin.model.vo.RuleVO;
import org.apache.shenyu.admin.service.DataPermissionChecker;
import org.apache.shenyu.admin.service.RuleService;
import org.apache.shenyu.admin.service.configs.ConfigsImportContext;
import org.apache.shenyu.admin.service.configs.plan.ConfigsImportInputValidator;
import org.apache.shenyu.admin.service.configs.plan.RuleImportResolver;
import org.apache.shenyu.admin.service.configs.plan.RuleImportValidator;
import org.apache.shenyu.admin.service.permission.PluginDataPermissionChecker;
import org.apache.shenyu.admin.service.publish.RuleEventPublisher;
import org.apache.shenyu.admin.transfer.ConditionTransfer;
import org.apache.shenyu.admin.utils.Assert;
import org.apache.shenyu.admin.utils.SessionUtil;
import org.apache.shenyu.admin.validation.validator.DivideProfileValidator;
import org.apache.shenyu.common.config.contract.ConfigurationContractRegistry;
import org.apache.shenyu.common.config.contract.ConfigurationScope;
import org.apache.shenyu.common.config.contract.ConfigurationValidation;
import org.apache.shenyu.common.config.contract.ConfigurationValidationException;
import org.apache.shenyu.common.constant.AdminConstants;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.enums.MatchModeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.JsonUtils;
import org.apache.shenyu.common.utils.ListUtil;
import org.apache.shenyu.common.utils.UUIDUtils;
import org.springframework.context.event.EventListener;
import org.springframework.data.util.CastUtils;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.function.Function;
import java.util.function.Supplier;
import java.util.stream.Collectors;

import static org.apache.shenyu.common.utils.ListUtil.map;

/**
 * Implementation of the {@link org.apache.shenyu.admin.service.RuleService}.
 */
@Service
public class RuleServiceImpl implements RuleService {

    private final RuleMapper ruleMapper;

    private final RuleConditionMapper ruleConditionMapper;

    private final SelectorMapper selectorMapper;

    private final PluginMapper pluginMapper;

    private final RuleEventPublisher ruleEventPublisher;

    private final ShenyuDictMapper shenyuDictMapper;

    private final AgentGatewayImportMapper agentGatewayImportMapper;

    private final DataPermissionChecker dataPermissionChecker;

    private final PluginDataPermissionChecker pluginDataPermissionChecker;

    private final DivideProfileValidator divideProfiles;

    public RuleServiceImpl(final RuleMapper ruleMapper,
                           final RuleConditionMapper ruleConditionMapper,
                           final SelectorMapper selectorMapper,
                           final PluginMapper pluginMapper,
                           final RuleEventPublisher ruleEventPublisher,
                           final ShenyuDictMapper shenyuDictMapper,
                           final AgentGatewayImportMapper agentGatewayImportMapper,
                           final DataPermissionChecker dataPermissionChecker,
                           final PluginDataPermissionChecker pluginDataPermissionChecker,
                           final DivideProfileValidator divideProfiles) {
        this.ruleMapper = ruleMapper;
        this.ruleConditionMapper = ruleConditionMapper;
        this.selectorMapper = selectorMapper;
        this.pluginMapper = pluginMapper;
        this.ruleEventPublisher = ruleEventPublisher;
        this.shenyuDictMapper = shenyuDictMapper;
        this.agentGatewayImportMapper = agentGatewayImportMapper;
        this.dataPermissionChecker = dataPermissionChecker;
        this.pluginDataPermissionChecker = pluginDataPermissionChecker;
        this.divideProfiles = divideProfiles;
    }

    @Override
    public void doConditionPreProcessing(final RuleQueryCondition condition) {
        if (SessionUtil.isAdmin()) {
            condition.setUserId(null);
        }
    }


    @Override
    public PageInfo<RuleVO> searchByPage(final PageCondition<RuleQueryCondition> pageCondition) {
        RuleQueryCondition condition = pageCondition.getCondition();
        doConditionPreProcessing(condition);
        condition.init();

        if (CollectionUtils.isEmpty(condition.getSelectors())) {
            // Populate selectors from the namespace only when condition selectors are null or empty.
            List<String> namespaceSelectors = Optional.ofNullable(selectorMapper.selectAllByNamespaceId(condition.getNamespaceId()))
                    .map(list -> list.stream().map(SelectorDO::getId).collect(Collectors.toList()))
                    .orElse(Collections.emptyList());
            condition.setSelectors(namespaceSelectors);
        }

        PageHelper.startPage(pageCondition.getPageNum(), pageCondition.getPageSize());
        final Page<RuleDO> doList = CastUtils.cast(ruleMapper.selectByCondition(condition));
        PageInfo<RuleVO> doPageInfo = doList.toPageInfo(RuleVO::buildRuleVO);
        for (RuleVO rule : doPageInfo.getList()) {
            rule.setMatchModeName(MatchModeEnum.getMatchModeByCode(rule.getMatchMode()));
        }
        return doPageInfo;
    }

    @Override
    public List<RuleVO> searchByCondition(final RuleQueryCondition condition) {
        condition.init();
        final List<RuleDO> ruleDOList = ruleMapper.selectByCondition(condition);
        List<RuleVO> rules = ruleDOList.stream().map(RuleVO::buildRuleVO).collect(Collectors.toList());
        for (RuleVO rule : rules) {
            rule.setMatchModeName(MatchModeEnum.getMatchModeByCode(rule.getMatchMode()));
        }
        return rules;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public String registerDefault(final RuleDTO ruleDTO) {
        if (Objects.nonNull(ruleMapper.findBySelectorIdAndName(ruleDTO.getSelectorId(), ruleDTO.getName()))) {
            return "";
        }
        validateRuleHandle(ruleDTO);
        RuleDO ruleDO = RuleDO.buildRuleDO(ruleDTO);
        if (StringUtils.isEmpty(ruleDTO.getId())) {
            ruleMapper.insertSelective(ruleDO);
            addCondition(ruleDO, ruleDTO.getRuleConditions());
        }
        ruleEventPublisher.onRegister(ruleDO, ruleDTO.getRuleConditions());
        ruleEventPublisher.publish(new RuleCreatedEvent(ruleDO, ruleDTO.getNamespaceId()));
        return ruleDO.getId();
    }

    /**
     * create or update rule.
     *
     * @param ruleDTO {@linkplain RuleDTO}
     * @return rows
     */
    @Override
    @Transactional(rollbackFor = Exception.class)
    public int createOrUpdate(final RuleDTO ruleDTO) {
        pluginDataPermissionChecker.checkCreateRule(ruleDTO);
        return RuleService.super.createOrUpdate(ruleDTO);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public int create(final RuleDTO ruleDTO) {
        validateRuleHandle(ruleDTO);
        validateRuleNamespaceMatchesSelector(ruleDTO);
        RuleDO ruleDO = RuleDO.buildRuleDO(ruleDTO);
        final int ruleCount = ruleMapper.insertSelective(ruleDO);
        addCondition(ruleDO, ruleDTO.getRuleConditions());
        if (ruleCount > 0) {
            ruleEventPublisher.onCreated(ruleDO, ruleDTO.getRuleConditions());
        }
        return ruleCount;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public int update(final RuleDTO ruleDTO) {
        RuleDO ruleDO = RuleDO.buildRuleDO(ruleDTO);
        final RuleDO before = prepareRuleUpdate(ruleDO);
        final int ruleCount = ruleMapper.updateSelective(ruleDO);
        if (ruleCount <= 0) {
            // the id matches but the stored namespace differs: the update intentionally
            // matched no rows, so the conditions and change event of this (foreign)
            // rule must be left untouched
            return 0;
        }

        // need old data for cleaning
        List<RuleConditionDO> beforeRuleCondition = ruleConditionMapper.selectByQuery(new RuleConditionQuery(ruleDO.getId()));
        List<RuleConditionDTO> beforeCondition = beforeRuleCondition.stream().map(ruleConditionDO ->
                RuleConditionDTO.builder()
                        .ruleId(ruleConditionDO.getRuleId())
                        .operator(ruleConditionDO.getOperator())
                        .paramName(ruleConditionDO.getParamName())
                        .paramType(ruleConditionDO.getParamType())
                        .paramValue(ruleConditionDO.getParamValue())
                        .build()).collect(Collectors.toList());
        List<RuleConditionDTO> currentCondition = ruleDTO.getRuleConditions().stream().map(ruleConditionDTO ->
                RuleConditionDTO.builder()
                        .ruleId(ruleConditionDTO.getRuleId())
                        .operator(ruleConditionDTO.getOperator())
                        .paramName(ruleConditionDTO.getParamName())
                        .paramType(ruleConditionDTO.getParamType())
                        .paramValue(ruleConditionDTO.getParamValue())
                        .build()).collect(Collectors.toList());
        if (CollectionUtils.isEqualCollection(beforeCondition, currentCondition)) {
            beforeRuleCondition = Collections.emptyList();
        }
        //delete rule condition then add
        ruleConditionMapper.deleteByQuery(new RuleConditionQuery(ruleDO.getId()));

        // insert new condition
        addCondition(ruleDO, ruleDTO.getRuleConditions());
        if (ruleCount > 0) {
            ruleEventPublisher.onUpdated(ruleDO, before, ruleDTO.getRuleConditions(), beforeRuleCondition);
        }
        return ruleCount;
    }

    private RuleDO prepareRuleUpdate(final RuleDO update) {
        SelectorDO selector = selectorMapper.selectById(update.getSelectorId());
        PluginDO plugin = findRulePlugin(selector);
        validateOtherPluginHandle(plugin, update.getHandle());
        boolean divide = PluginEnum.DIVIDE.getName().equals(plugin.getName());
        RuleDO stored;
        Supplier<String> profileConfig;
        if (Objects.isNull(update.getHandle())) {
            // An omitted handle may retain an enabled Canary. Take the same lock order as a profile edit
            // before reading the winning handle, including when the rule moves between selectors.
            String lockedConfig = divide ? divideProfiles.lockConfiguration(selector) : null;
            stored = ruleMapper.selectByIdForUpdate(update.getId());
            profileConfig = () -> lockedConfig;
        } else {
            stored = ruleMapper.selectById(update.getId());
            profileConfig = () -> divideProfiles.lockConfiguration(selector);
        }
        Assert.notNull(stored, "the updated rule is not found");
        validateRuleMove(stored, update.getSelectorId());
        if (Objects.equals(stored.getNamespaceId(), update.getNamespaceId())) {
            if (Objects.isNull(update.getHandle())) {
                update.setHandle(stored.getHandle());
            }
            if (divide) {
                validateDivideHandle(selector, update.getHandle(), profileConfig);
            }
        }
        return stored;
    }

    private void validateImportedDivideRule(final String selectorId, final String handle) {
        if (StringUtils.isBlank(handle)) {
            return;
        }
        SelectorDO selector = selectorMapper.selectById(selectorId);
        if (Objects.isNull(selector)) {
            return;
        }
        PluginDO plugin = pluginMapper.selectById(selector.getPluginId());
        if (Objects.isNull(plugin) || !PluginEnum.DIVIDE.getName().equals(plugin.getName())) {
            return;
        }
        validateRegisteredHandle(plugin.getName(), handle);
        validateDivideHandle(selector, handle, () -> divideProfiles.lockConfiguration(selector));
    }

    private void validateDivideHandle(final SelectorDO selector, final String handle, final Supplier<String> profileConfig) {
        if (RuleImportValidator.validateDivideHandle(shenyuDictMapper, handle)) {
            divideProfiles.validateEnabledCanary(selector, profileConfig.get());
        }
    }

    /**
     * The rule is authorized in the namespace of its selector, so it has to be stored in that namespace.
     */
    private void validateRuleNamespaceMatchesSelector(final RuleDTO ruleDTO) {
        final SelectorDO selector = selectorMapper.selectById(ruleDTO.getSelectorId());
        if (Objects.nonNull(selector) && !Objects.equals(selector.getNamespaceId(), ruleDTO.getNamespaceId())) {
            throw new ShenyuAdminException("a rule must belong to the namespace of its selector");
        }
    }

    /**
     * The rule is authorized in the namespace and plugin it is stored under, so its new selector has to keep both.
     */
    private void validateRuleMove(final RuleDO before, final String targetSelectorId) {
        if (Objects.equals(before.getSelectorId(), targetSelectorId)) {
            return;
        }
        final SelectorDO currentSelector = selectorMapper.selectById(before.getSelectorId());
        if (Objects.isNull(currentSelector)) {
            throw new ShenyuAdminException("rule selector is not found");
        }
        final SelectorDO targetSelector = selectorMapper.selectById(targetSelectorId);
        if (Objects.isNull(targetSelector)) {
            throw new ShenyuAdminException("the target selector of the rule is not found");
        }
        if (!Objects.equals(currentSelector.getPluginId(), targetSelector.getPluginId())) {
            throw new ShenyuAdminException("a rule cannot be moved to a selector of another plugin");
        }
        if (!Objects.equals(before.getNamespaceId(), targetSelector.getNamespaceId())) {
            throw new ShenyuAdminException("a rule cannot be moved to a selector of another namespace");
        }
    }

    /**
     * find rule by id and namespaceId.
     *
     * @param id primary key.
     * @return {@linkplain RuleVO}
     */
    @Override
    public RuleVO findById(final String id) {
        final String namespaceId = ruleMapper.selectNamespaceIdById(id);
        if (Objects.isNull(namespaceId)) {
            return null;
        }
        // Detail reads must apply the same data scope as the paged list queries, before loading configuration.
        dataPermissionChecker.requireRuleReadable(id, namespaceId);
        final RuleDO ruleDO = ruleMapper.selectById(id);
        if (Objects.isNull(ruleDO)) {
            return null;
        }
        return RuleVO.buildRuleVO(ruleDO,
                map(ruleConditionMapper.selectByQuery(new RuleConditionQuery(id)), RuleConditionVO::buildRuleConditionVO));
    }

    /**
     * find page of rule by query.
     *
     * @param ruleQuery {@linkplain RuleQuery}
     * @return {@linkplain CommonPager}
     */
    @Override
    @DataPermission(dataType = AdminConstants.DATA_PERMISSION_RULE)
    @Pageable
    public CommonPager<RuleVO> listByPage(final RuleQuery ruleQuery) {
        return PageResultUtils.result(ruleQuery.getPageParameter(), () -> map(ruleMapper.selectByQuery(ruleQuery), RuleVO::buildRuleVO));
    }

    @Override
    public List<RuleData> listAll() {
        return this.buildRuleDataList(ruleMapper.selectAll());
    }

    @Override
    public List<RuleData> listAllByNamespaceId(final String namespaceId) {
        return this.buildRuleDataList(ruleMapper.selectAllByNamespaceId(namespaceId));
    }

    @Override
    public List<RuleVO> listAllData() {
        return this.buildRuleVOList(ruleMapper.selectAll());
    }

    @Override
    public List<RuleVO> listAllDataByNamespaceId(final String namespaceId) {
        return this.buildRuleVOList(ruleMapper.selectAllByNamespaceId(namespaceId));
    }

    @Override
    public List<RuleData> findBySelectorId(final String selectorId) {
        return this.buildRuleDataList(ruleMapper.findBySelectorId(selectorId));
    }

    @Override
    public List<RuleData> findBySelectorIdList(final List<String> selectorIdList) {
        return this.buildRuleDataList(ruleMapper.findBySelectorIds(selectorIdList));
    }

    @Override
    public RuleDO findByName(final String name) {
        return ruleMapper.findByName(name);
    }

    @Override
    public RuleDO findBySelectorIdAndName(final String selectorId, final String name) {
        return ruleMapper.findBySelectorIdAndName(selectorId, name);
    }

    @Override
    public List<RuleDO> listBySelectorIdAndName(final String selectorId, final String name) {
        return ruleMapper.listBySelectorIdAndName(selectorId, name);
    }

    @Override
    public boolean hasRulesForSelector(final String selectorId) {
        return ruleMapper.countByQuery(new RuleQuery(selectorId, null, null)) > 0;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public ConfigImportResult importData(final List<RuleDTO> ruleList) {
        if (CollectionUtils.isEmpty(ruleList)) {
            return ConfigImportResult.success();
        }
        ruleList.forEach(ConfigsImportInputValidator::requireValidRule);
        ruleList.forEach(rule -> validateImportedDivideRule(rule.getSelectorId(), rule.getHandle()));
        Map<String, List<RuleDO>> selectorRuleMap = ruleMapper
                .selectAll()
                .stream()
                .collect(Collectors.groupingBy(RuleDO::getSelectorId));

        int successCount = 0;
        StringBuilder errorMsgBuilder = new StringBuilder();
        List<RuleData> importedRules = new ArrayList<>();
        for (RuleDTO ruleDTO : ruleList) {
            String selectorId = ruleDTO.getSelectorId();
            String ruleName = ruleDTO.getName();
            Set<String> existRuleNameSet = selectorRuleMap
                    .getOrDefault(selectorId, Lists.newArrayList())
                    .stream()
                    .map(RuleDO::getRuleName)
                    .collect(Collectors.toSet());

            if (existRuleNameSet.contains(ruleName)) {
                errorMsgBuilder
                        .append(ruleName)
                        .append(",");
                continue;
            }
            PluginDO plugin = findRulePlugin(selectorMapper.selectById(selectorId));
            validateOtherPluginHandle(plugin, ruleDTO.getHandle());
            RuleDO ruleDO = RuleDO.buildRuleDO(ruleDTO);
            final int ruleCount = ruleMapper.insertSelective(ruleDO);
            addCondition(ruleDO, ruleDTO.getRuleConditions());
            if (ruleCount > 0) {
                importedRules.add(buildImportedRuleData(ruleDO, plugin, ruleDTO.getRuleConditions()));
                ruleEventPublisher.onCreated(ruleDO);
                successCount++;
            }
        }
        if (CollectionUtils.isNotEmpty(importedRules)) {
            ruleEventPublisher.onImported(importedRules);
        }
        if (StringUtils.isNotEmpty(errorMsgBuilder)) {
            errorMsgBuilder.setLength(errorMsgBuilder.length() - 1);
            return ConfigImportResult
                    .fail(successCount, "import fail rule: " + errorMsgBuilder);
        }
        return ConfigImportResult.success(successCount);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public ConfigImportResult importData(final String namespace, final List<RuleDTO> ruleList, final ConfigsImportContext context) {
        if (CollectionUtils.isEmpty(ruleList)) {
            return ConfigImportResult.success();
        }
        ruleList.forEach(ConfigsImportInputValidator::requireValidRule);
        Map<String, String> selectorIdMapping = context.getSelectorIdMapping();
        ruleList.stream().filter(rule -> selectorIdMapping.containsKey(rule.getSelectorId()))
                .forEach(rule -> validateImportedDivideRule(selectorIdMapping.get(rule.getSelectorId()), rule.getHandle()));
        RuleImportResolver resolver = RuleImportResolver.from(ruleMapper, namespace, selectorIdMapping);

        int successCount = 0;
        StringBuilder errorMsgBuilder = new StringBuilder();
        List<RuleData> importedRules = new ArrayList<>();
        for (RuleDTO ruleDTO : ruleList) {
            String ruleName = ruleDTO.getName();
            RuleImportResolver.Resolution resolution = resolver.resolve(ruleDTO);
            if (resolution.missingSelector() || resolution.existing()) {
                errorMsgBuilder
                        .append(ruleName)
                        .append(",");
                continue;
            }
            String newSelectorId = resolution.selectorId();
            PluginDO plugin = findRulePlugin(selectorMapper.selectById(newSelectorId));
            validateOtherPluginHandle(plugin, ruleDTO.getHandle());
            ruleDTO.setNamespaceId(namespace);
            ruleDTO.setSelectorId(newSelectorId);
            String ruleId = UUIDUtils.getInstance().generateShortUuid();
            ruleDTO.setId(ruleId);
            RuleDO ruleDO = RuleDO.buildRuleDO(ruleDTO);
            final int ruleCount = ruleMapper.insertSelective(ruleDO);
            Optional.ofNullable(ruleDTO.getRuleConditions())
                    .orElse(Collections.emptyList()).forEach(c -> {
                        c.setRuleId(ruleId);
                        c.setId(null);
                    });
            addCondition(ruleDO, ruleDTO.getRuleConditions());
            if (ruleCount > 0) {
                resolver.reserve(newSelectorId, ruleName, ruleId);
                importedRules.add(buildImportedRuleData(ruleDO, plugin, ruleDTO.getRuleConditions()));
                ruleEventPublisher.onCreated(ruleDO);
                successCount++;
            }
        }
        if (CollectionUtils.isNotEmpty(importedRules)) {
            ruleEventPublisher.onImported(importedRules);
        }
        if (StringUtils.isNotEmpty(errorMsgBuilder)) {
            errorMsgBuilder.setLength(errorMsgBuilder.length() - 1);
            return ConfigImportResult
                    .fail(successCount, "import fail rule: " + errorMsgBuilder);
        }
        return ConfigImportResult.success(successCount);
    }

    private void validateRuleHandle(final RuleDTO ruleDTO) {
        final SelectorDO selector = selectorMapper.selectById(ruleDTO.getSelectorId());
        final PluginDO plugin = findRulePlugin(selector);
        if (PluginEnum.DIVIDE.getName().equals(plugin.getName())) {
            validateRegisteredHandle(plugin.getName(), ruleDTO.getHandle());
            validateDivideHandle(selector, ruleDTO.getHandle(), () -> divideProfiles.lockConfiguration(selector));
        } else {
            validateOtherPluginHandle(plugin, ruleDTO.getHandle());
        }
    }

    private RuleData buildImportedRuleData(final RuleDO ruleDO, final PluginDO plugin, final List<RuleConditionDTO> ruleConditions) {
        List<ConditionData> conditionDataList = Optional.ofNullable(ruleConditions).orElse(Collections.emptyList())
                .stream()
                .map(ConditionTransfer.INSTANCE::mapToRuleDTO)
                .collect(Collectors.toList());
        return RuleDO.transFrom(ruleDO, plugin.getName(), conditionDataList);
    }

    private PluginDO findRulePlugin(final SelectorDO selector) {
        if (Objects.isNull(selector)) {
            throw new ShenyuAdminException("rule selector is not found");
        }
        final PluginDO plugin = pluginMapper.selectById(selector.getPluginId());
        if (Objects.isNull(plugin)) {
            throw new ShenyuAdminException("rule plugin is not found");
        }
        return plugin;
    }

    private void validateOtherPluginHandle(final PluginDO plugin, final String handle) {
        RuleImportValidator.validateRuleHandle(plugin, handle);
        validateRegisteredHandle(plugin.getName(), handle);
    }

    private void validateRegisteredHandle(final String plugin, final String handle) {
        ConfigurationValidation validation = ConfigurationContractRegistry.shared().validate(plugin, ConfigurationScope.RULE, "1", handle);
        if (validation.status() == ConfigurationValidation.Status.INVALID) {
            throw new ShenyuAdminException(new ConfigurationValidationException(validation).getMessage());
        }
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public Boolean enabledByIdsAndNamespaceId(final List<String> ids, final Boolean enabled, final String namespaceId) {
        pluginDataPermissionChecker.checkEnableRules(ids);
        ids.forEach(id -> {
            RuleDO ruleDO = ruleMapper.selectById(id);
            if (Objects.isNull(ruleDO) || !Objects.equals(ruleDO.getNamespaceId(), namespaceId)) {
                // the rule does not belong to the request namespace; skip it
                return;
            }
            RuleDO before = JsonUtils.jsonToObject(JsonUtils.toJson(ruleDO), RuleDO.class);
            ruleDO.setEnabled(enabled);
            if (ruleMapper.updateEnable(id, enabled) > 0) {
                List<RuleConditionDO> conditionList = ruleConditionMapper.selectByQuery(new RuleConditionQuery(ruleDO.getId()));
                List<RuleConditionDTO> conditions = conditionList.stream().map(item ->
                        RuleConditionDTO.builder()
                                .ruleId(item.getRuleId())
                                .id(item.getId())
                                .operator(item.getOperator())
                                .paramName(item.getParamName())
                                .paramValue(item.getParamValue())
                                .paramType(item.getParamType())
                                .build()).toList();
                ruleEventPublisher.onUpdated(ruleDO, before, conditions, Collections.emptyList());
            }
        });
        return Boolean.TRUE;
    }

    /**
     * delete rules by ids and namespaceId.
     *
     * @param ids primary key.
     * @param namespaceId namespace id.
     * @return rows
     */
    @Override
    @Transactional(rollbackFor = Exception.class)
    public int deleteByIdsAndNamespaceId(final List<String> ids, final String namespaceId) {
        return deleteRules(ids, namespaceId, true);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public int deleteForRegistration(final List<String> ids, final String namespaceId) {
        return deleteRules(ids, namespaceId, false);
    }

    private int deleteRules(final List<String> ids, final String namespaceId, final boolean checkPermission) {
        List<RuleDO> rules = ruleMapper.selectByIdsAndNamespaceId(ids, namespaceId);
        if (CollectionUtils.isEmpty(rules)) {
            return 0;
        }
        final List<String> ruleIds = map(rules, RuleDO::getId);
        if (checkPermission) {
            // authorize the rules of the namespace that are actually deleted, not every requested id
            pluginDataPermissionChecker.checkDeleteRules(ruleIds);
        }
        final int deleteCount = ruleMapper.deleteByIdsAndNamespaceId(ruleIds, namespaceId);
        deleteImportProvenance(rules);
        if (deleteCount > 0) {
            ruleEventPublisher.onDeleted(rules);
            ruleConditionMapper.deleteByRuleIds(ruleIds);
        }
        return deleteCount;
    }

    /**
     * listen {@link BatchSelectorDeletedEvent} delete rule.
     *
     * @param event event
     */
    @EventListener(BatchSelectorDeletedEvent.class)
    @Transactional(rollbackFor = Exception.class)
    public void onSelectorDeleted(final BatchSelectorDeletedEvent event) {
        List<RuleDO> ruleDOList = ruleMapper.findBySelectorIds(event.getDeletedIds());
        final List<String> ruleIds = map(ruleDOList, RuleDO::getId);
        if (CollectionUtils.isNotEmpty(ruleDOList)) {
            final int deleteCount = ruleMapper.deleteByIds(ruleIds);
            ruleConditionMapper.deleteByRuleIds(ruleIds);
            deleteImportProvenance(ruleDOList);
            if (deleteCount > 0) {
                ruleEventPublisher.onDeleted(ruleDOList, event);
            }
        }
    }

    private void deleteImportProvenance(final List<RuleDO> rules) {
        rules.forEach(rule -> agentGatewayImportMapper.deleteByRuleId(rule.getId(), rule.getNamespaceId()));
    }

    private void addCondition(final RuleDO ruleDO, final List<RuleConditionDTO> ruleConditions) {
        for (RuleConditionDTO ruleCondition : ruleConditions) {
            ruleCondition.setRuleId(ruleDO.getId());
            ruleConditionMapper.insertSelective(RuleConditionDO.buildRuleConditionDO(ruleCondition));
        }
    }

    private List<RuleData> buildRuleDataList(final List<RuleDO> ruleDOList) {

        if (CollectionUtils.isEmpty(ruleDOList)) {
            return new ArrayList<>();
        }
        Map<String, String> ruleDOMap = ruleDOList.stream()
                .filter(Objects::nonNull)
                .collect(Collectors.toMap(RuleDO::getId, RuleDO::getSelectorId, (selectorId1, selectorId2) -> selectorId1));

        Map<String, String> pluginIdMap = Optional.ofNullable(selectorMapper.selectByIdSet(new HashSet<>(ruleDOMap.values()))).orElseGet(ArrayList::new)
                .stream()
                .filter(Objects::nonNull)
                .collect(Collectors.toMap(SelectorDO::getId, SelectorDO::getPluginId, (value1, value2) -> value1));

        Map<String, PluginDO> pluginDOMap = Optional.ofNullable(pluginMapper.selectByIds(new ArrayList<>(pluginIdMap.values())))
                .orElseGet(ArrayList::new)
                .stream()
                .filter(Objects::nonNull)
                .collect(Collectors.toMap(PluginDO::getId, Function.identity(), (value1, value2) -> value1));

        Map<String, List<ConditionData>> conditionMap = Optional.ofNullable(ruleConditionMapper.selectByRuleIdSet(ruleDOMap.keySet()))
                .orElseGet(ArrayList::new)
                .stream()
                .filter(Objects::nonNull)
                .collect(Collectors.toMap(RuleConditionDO::getRuleId, ruleConditionDO -> ListUtil.list(ConditionTransfer.INSTANCE.mapToRuleDO(ruleConditionDO)), ListUtil::merge));

        return ruleDOList.stream()
                .filter(Objects::nonNull)
                .map(ruleDO -> {
                    String ruleId = ruleDO.getId();
                    List<ConditionData> conditions = conditionMap.get(ruleId);
                    if (CollectionUtils.isNotEmpty(conditions)) {
                        String selectorId = ruleDO.getSelectorId();
                        String pluginId = pluginIdMap.get(selectorId);
                        if (StringUtils.isNotEmpty(pluginId)) {
                            PluginDO pluginDO = pluginDOMap.get(pluginId);
                            if (Objects.nonNull(pluginDO)) {
                                return RuleDO.transFrom(ruleDO, pluginDO.getName(), conditions);
                            }
                        }
                    }
                    return null;
                })
                .filter(Objects::nonNull)
                .collect(Collectors.toList());
    }

    private List<RuleVO> buildRuleVOList(final List<RuleDO> ruleDOList) {

        if (CollectionUtils.isEmpty(ruleDOList)) {
            return new ArrayList<>();
        }
        Map<String, String> ruleDOMap = ruleDOList.stream()
                .filter(Objects::nonNull)
                .collect(Collectors.toMap(RuleDO::getId, RuleDO::getSelectorId, (selectorId1, selectorId2) -> selectorId1));

        Map<String, String> pluginIdMap = Optional.ofNullable(selectorMapper.selectByIdSet(new HashSet<>(ruleDOMap.values()))).orElseGet(ArrayList::new)
                .stream()
                .filter(Objects::nonNull)
                .collect(Collectors.toMap(SelectorDO::getId, SelectorDO::getPluginId, (value1, value2) -> value1));

        Map<String, PluginDO> pluginDOMap = Optional.ofNullable(pluginMapper.selectByIds(new ArrayList<>(pluginIdMap.values())))
                .orElseGet(ArrayList::new)
                .stream()
                .filter(Objects::nonNull)
                .collect(Collectors.toMap(PluginDO::getId, Function.identity(), (value1, value2) -> value1));

        Map<String, List<RuleConditionVO>> conditionMap = Optional.ofNullable(ruleConditionMapper.selectByRuleIdSet(ruleDOMap.keySet()))
                .orElseGet(ArrayList::new)
                .stream()
                .filter(Objects::nonNull)
                .collect(Collectors.toMap(RuleConditionDO::getRuleId, ruleConditionDO -> ListUtil.list(RuleConditionVO.buildRuleConditionVO(ruleConditionDO)), ListUtil::merge));

        return ruleDOList.stream()
                .filter(Objects::nonNull)
                .map(ruleDO -> {
                    String ruleId = ruleDO.getId();
                    List<RuleConditionVO> conditions = conditionMap.get(ruleId);
                    if (CollectionUtils.isNotEmpty(conditions)) {
                        String selectorId = ruleDO.getSelectorId();
                        String pluginId = pluginIdMap.get(selectorId);
                        if (StringUtils.isNotEmpty(pluginId)) {
                            PluginDO pluginDO = pluginDOMap.get(pluginId);
                            if (Objects.nonNull(pluginDO)) {
                                return RuleVO.buildRuleVO(ruleDO, conditions);
                            }
                        }
                    }
                    return null;
                })
                .filter(Objects::nonNull)
                .collect(Collectors.toList());
    }
}
