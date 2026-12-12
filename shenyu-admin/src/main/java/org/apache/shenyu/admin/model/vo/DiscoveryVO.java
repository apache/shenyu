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

package org.apache.shenyu.admin.model.vo;

import com.fasterxml.jackson.annotation.JsonInclude;
import com.fasterxml.jackson.annotation.JsonInclude.Include;
import jakarta.validation.constraints.NotBlank;
import jakarta.validation.constraints.NotNull;
import org.apache.shenyu.admin.mapper.NamespaceMapper;
import org.apache.shenyu.admin.validation.annotation.Existed;

import java.io.Serializable;
import java.util.List;
import java.util.Objects;

/**
 * DiscoveryVO.
 */
public class DiscoveryVO implements Serializable {

    private static final long serialVersionUID = 6688267939899717881L;

    private String id;

    /**
     * name.
     */
    @NotNull(message = "discovery name not null")
    private String discoveryName;

    /**
     * discovery type.
     */
    @NotNull(message = "discovery type not null")
    private String discoveryType;

    /**
     * handler.
     */
    @NotNull(message = "level not null")
    private String level;

    /**
     * serviceList.
     */
    @NotNull(message = "serverList not null")
    private String serverList;

    /**
     * listenerNode.
     */
    @NotNull(message = "pluginName not null")
    private String pluginName;

    /**
     * props.
     */
    @NotNull(message = "props not null")
    private String props;

    /**
     * namespaceId.
     */
    @NotBlank
    @Existed(message = "namespaceId is not existed", provider = NamespaceMapper.class)
    private String namespaceId;

    /**
     * discoveryHandler.
     */
    private DiscoveryHandlerVO discoveryHandler;

    /**
     * discoveryRel.
     */
    private DiscoveryRelVO discoveryRel;

    /**
     * discoveryHandlerList.
     *
     * <p>Every handler row of the discovery, one for each proxy selector that uses it. Only the configuration
     * export fills it. Entry i belongs to entry i of {@link #discoveryRelList}; {@link #discoveryHandler} and
     * {@link #discoveryRel} are the first pair, for readers of the archive layout that has no lists.
     */
    @JsonInclude(Include.NON_EMPTY)
    private List<DiscoveryHandlerVO> discoveryHandlerList;

    /**
     * discoveryRelList.
     *
     * <p>The relation of each entry of {@link #discoveryHandlerList}, in the same order.
     */
    @JsonInclude(Include.NON_EMPTY)
    private List<DiscoveryRelVO> discoveryRelList;

    /**
     * get id.
     *
     * @return id
     */
    public String getId() {
        return id;
    }

    /**
     * set id.
     *
     * @param id id
     */
    public void setId(final String id) {
        this.id = id;
    }

    /**
     * get name.
     *
     * @return name
     */
    public String getDiscoveryName() {
        return discoveryName;
    }

    /**
     * set name.
     *
     * @param name name
     */
    public void setDiscoveryName(final String name) {
        this.discoveryName = name;
    }

    /**
     * get type.
     *
     * @return type
     */
    public String getDiscoveryType() {
        return discoveryType;
    }

    /**
     * set type.
     *
     * @param type type
     */
    public void setDiscoveryType(final String type) {
        this.discoveryType = type;
    }

    /**
     * get handler.
     *
     * @return handler
     */
    public String getLevel() {
        return level;
    }

    /**
     * set level.
     *
     * @param level level
     */
    public void setLevel(final String level) {
        this.level = level;
    }

    /**
     * get serverList.
     *
     * @return serverList
     */
    public String getServerList() {
        return serverList;
    }

    /**
     * set serverList.
     *
     * @param serverList serverList
     */
    public void setServerList(final String serverList) {
        this.serverList = serverList;
    }

    /**
     * get pluginName.
     *
     * @return pluginName
     */
    public String getPluginName() {
        return pluginName;
    }

    /**
     * set pluginName.
     *
     * @param pluginName pluginName
     */
    public void setPluginName(final String pluginName) {
        this.pluginName = pluginName;
    }

    /**
     * get props.
     *
     * @return props
     */
    public String getProps() {
        return props;
    }

    /**
     * set props.
     *
     * @param props props
     */
    public void setProps(final String props) {
        this.props = props;
    }

    /**
     * Get discoveryHandler.
     * @return discoveryHandler
     */
    public DiscoveryHandlerVO getDiscoveryHandler() {
        return discoveryHandler;
    }

    /**
     * Set discoveryHandler.
     * @param discoveryHandler discoveryHandler
     */
    public void setDiscoveryHandler(final DiscoveryHandlerVO discoveryHandler) {
        this.discoveryHandler = discoveryHandler;
    }

    /**
     * Get discoveryRel.
     * @return discoveryRel
     */
    public DiscoveryRelVO getDiscoveryRel() {
        return discoveryRel;
    }

    /**
     * Set discoveryRel.
     * @param discoveryRel discoveryRel
     */
    public void setDiscoveryRel(final DiscoveryRelVO discoveryRel) {
        this.discoveryRel = discoveryRel;
    }

    /**
     * Get discoveryHandlerList.
     * @return discoveryHandlerList
     */
    public List<DiscoveryHandlerVO> getDiscoveryHandlerList() {
        return discoveryHandlerList;
    }

    /**
     * Set discoveryHandlerList.
     * @param discoveryHandlerList discoveryHandlerList
     */
    public void setDiscoveryHandlerList(final List<DiscoveryHandlerVO> discoveryHandlerList) {
        this.discoveryHandlerList = discoveryHandlerList;
    }

    /**
     * Get discoveryRelList.
     * @return discoveryRelList
     */
    public List<DiscoveryRelVO> getDiscoveryRelList() {
        return discoveryRelList;
    }

    /**
     * Set discoveryRelList.
     * @param discoveryRelList discoveryRelList
     */
    public void setDiscoveryRelList(final List<DiscoveryRelVO> discoveryRelList) {
        this.discoveryRelList = discoveryRelList;
    }

    /**
     * get namespaceId.
     *
     * @return namespaceId
     */
    public String getNamespaceId() {
        return namespaceId;
    }

    /**
     * set namespaceId.
     *
     * @param namespaceId namespaceId
     */
    public void setNamespaceId(final String namespaceId) {
        this.namespaceId = namespaceId;
    }

    @Override
    public boolean equals(final Object o) {
        if (this == o) {
            return true;
        }
        if (Objects.isNull(o) || getClass() != o.getClass()) {
            return false;
        }

        DiscoveryVO that = (DiscoveryVO) o;
        return Objects.equals(id, that.id) && Objects.equals(discoveryName, that.discoveryName)
                && Objects.equals(discoveryType, that.discoveryType)
                && Objects.equals(level, that.level)
                && Objects.equals(serverList, that.serverList)
                && Objects.equals(pluginName, that.pluginName)
                && Objects.equals(props, that.props)
                && Objects.equals(discoveryHandler, that.discoveryHandler)
                && Objects.equals(discoveryRel, that.discoveryRel)
                && Objects.equals(discoveryHandlerList, that.discoveryHandlerList)
                && Objects.equals(discoveryRelList, that.discoveryRelList)
                && Objects.equals(namespaceId, that.namespaceId);
    }

    @Override
    public int hashCode() {
        return Objects.hash(id, discoveryName, discoveryType, level, serverList, pluginName, props, discoveryHandler, discoveryRel,
                discoveryHandlerList, discoveryRelList, namespaceId);
    }
}
