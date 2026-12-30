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

package org.apache.shenyu.client.core.register.registrar;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.client.core.disruptor.ShenyuClientRegisterEventPublisher;
import org.apache.shenyu.client.core.register.ApiBean;
import org.apache.shenyu.client.core.register.ClientRegisterConfig;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.utils.PathUtils;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;

import java.util.List;

/**
 * Publishes metadata using the event's explicit RPC type. An extractor without an override
 * retains its client name on the wire, including custom names outside the built-in protocols.
 *
 * @see MetaDataRegisterDTO
 */
public class MateDataApiRegistrarImpl extends BaseApiRegistrarImpl {
    
    private final ShenyuClientRegisterEventPublisher publisher = ShenyuClientRegisterEventPublisher.getInstance();
    
    private final ProtocolClientConfigurations configurations;
    
    public MateDataApiRegistrarImpl(final ClientRegisterConfig clientRegisterConfig) {
        this(clientRegisterConfig, List.of());
    }

    /**
     * Construct a registrar using the settings of each enabled protocol.
     *
     * @param clientRegisterConfig primary configuration
     * @param protocolConfigurations configurations supplied by the starters
     */
    public MateDataApiRegistrarImpl(final ClientRegisterConfig clientRegisterConfig, final List<ClientRegisterConfig> protocolConfigurations) {
        this.configurations = new ProtocolClientConfigurations(clientRegisterConfig, protocolConfigurations);
    }
    
    @Override
    public Class<?> registerDataType() {
        return MetaDataRegisterDTO.class;
    }
    
    @Override
    protected void doRegisterApi(final ApiBean.ApiDefinition api) {
        String rpcType = StringUtils.defaultIfBlank(api.getPropertiesValue(Constants.RPC_TYPE), api.getApiBean().getClientName());
        ClientRegisterConfig config = configurations.forApi(rpcType);
        config.getNamespace().forEach(namespaceId -> registerApi(api, config, rpcType, namespaceId));
    }

    private void registerApi(final ApiBean.ApiDefinition api, final ClientRegisterConfig config, final String rpcType, final String namespaceId) {
        String path = PathUtils.pathJoin(config.getContextPath(), api.getApiBean().getBeanPath(), api.getMethodPath());
        final MetaDataRegisterDTO metaDataRegisterDTO = MetaDataRegisterDTO.builder()
                .namespaceId(namespaceId)
                .contextPath(config.getContextPath())
                .addPrefixed(config.getAddPrefixed())
                .appName(config.getAppName())
                .serviceName(api.getBeanClass().getName())
                .host(config.getHost())
                .port(config.getPort())
                .methodName(api.getApiMethodName())
                .path(path)
                .pathDesc(buildDesc(api))
                .parameterTypes(buildParameterTypes(api))
                .rpcType(rpcType)
                .registerMetaData(getRegisterMetaData(api))
                .enabled(getEnable(api))
                .ruleName(StringUtils.defaultIfBlank(api.getPropertiesValue("rule"), path))
                .build();
        
        register(metaDataRegisterDTO);
    }
    
    @Override
    protected void doRegisterBean(final ApiBean apiBean) {
        String rpcType = StringUtils.defaultIfBlank(apiBean.getPropertiesValue(Constants.RPC_TYPE), apiBean.getClientName());
        ClientRegisterConfig config = configurations.forApi(rpcType);
        config.getNamespace().forEach(namespaceId -> registerBean(apiBean, config, rpcType, namespaceId));
    }

    private void registerBean(final ApiBean apiBean, final ClientRegisterConfig config, final String rpcType, final String namespaceId) {
        String path = PathUtils.pathJoin(config.getContextPath(), apiBean.getBeanPath());
        final MetaDataRegisterDTO metaDataRegisterDTO = MetaDataRegisterDTO.builder()
                .namespaceId(namespaceId)
                .contextPath(config.getContextPath())
                .addPrefixed(config.getAddPrefixed())
                .appName(config.getAppName())
                .serviceName(apiBean.getBeanClass().getName())
                .host(config.getHost())
                .port(config.getPort())
                .methodName(apiBean.getBeanClass().getSimpleName())
                .path(path)
                .pathDesc(buildDesc(apiBean))
                .parameterTypes(buildParameterTypes(apiBean))
                .rpcType(rpcType)
                .enabled(getEnable(apiBean))
                .registerMetaData(getRegisterMetaData(apiBean))
                .ruleName(StringUtils.defaultIfBlank(apiBean.getPropertiesValue("rule"), path))
                .build();
        
        register(metaDataRegisterDTO);
    }
    
    private String buildParameterTypes(final ApiBean api) {
        final String parameterTypes = api.getPropertiesValue("parameterTypes");
        if (StringUtils.isNotBlank(parameterTypes)) {
            return parameterTypes;
        }
        return null;
    }
    
    private String buildParameterTypes(final ApiBean.ApiDefinition api) {
        final String parameterTypes = api.getPropertiesValue("parameterTypes");
        if (StringUtils.isNotBlank(parameterTypes)) {
            return parameterTypes;
        }
        return null;
    }
    
    private boolean getEnable(final ApiBean api) {
        return parseEnable(api.getPropertiesValue(ApiBean.ENABLED_PROPERTY), api.getPropertiesValue(ApiBean.LEGACY_ENABLED_PROPERTY));
    }
    
    private boolean getEnable(final ApiBean.ApiDefinition api) {
        return parseEnable(api.getPropertiesValue(ApiBean.ENABLED_PROPERTY), api.getPropertiesValue(ApiBean.LEGACY_ENABLED_PROPERTY));
    }

    /**
     * Reads the register switch. The annotation processors publish it under {@link ApiBean#ENABLED_PROPERTY}. A
     * processor written before that name publishes it under {@link ApiBean#LEGACY_ENABLED_PROPERTY}, which is read
     * only when the current name is absent. An absent switch keeps the API enabled.
     *
     * @param enabled the switch under its current name
     * @param legacyEnabled the switch under its legacy name
     * @return false only when the switch that applies is false
     */
    private static boolean parseEnable(final String enabled, final String legacyEnabled) {
        if (StringUtils.isNotBlank(enabled)) {
            return Boolean.parseBoolean(enabled);
        }
        if (StringUtils.isNotBlank(legacyEnabled)) {
            return Boolean.parseBoolean(legacyEnabled);
        }
        return true;
    }

    private boolean getRegisterMetaData(final ApiBean api) {
        final String enable = api.getPropertiesValue("registerMetaData");
        if (StringUtils.isNotBlank(enable)) {
            return Boolean.parseBoolean(enable);
        }
        return true;
    }

    private boolean getRegisterMetaData(final ApiBean.ApiDefinition api) {
        final String enable = api.getPropertiesValue("registerMetaData");
        if (StringUtils.isNotBlank(enable)) {
            return Boolean.parseBoolean(enable);
        }
        return true;
    }
    
    private String buildDesc(final ApiBean api) {
        final String desc = api.getPropertiesValue("desc");
        if (StringUtils.isNotBlank(desc)) {
            return desc;
        }
        return api.getClientName()
                + ":"
                + api.getBeanClass().getName()
                + "#*";
    }
    
    private String buildDesc(final ApiBean.ApiDefinition api) {
        final String desc = api.getPropertiesValue("desc");
        if (StringUtils.isNotBlank(desc)) {
            return desc;
        }
        return api.getApiBean().getClientName()
                + ":"
                + api.getApiBean().getBeanClass().getName()
                + "#"
                + api.getApiMethod().getName();
    }
    
    private void register(final MetaDataRegisterDTO metaDataRegisterDTO) {
        publisher.publishEvent(metaDataRegisterDTO);
    }
}
