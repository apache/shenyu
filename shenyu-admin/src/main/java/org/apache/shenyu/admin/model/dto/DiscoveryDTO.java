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

package org.apache.shenyu.admin.model.dto;

import com.google.gson.annotations.SerializedName;
import jakarta.validation.constraints.NotBlank;
import jakarta.validation.constraints.NotNull;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.shenyu.admin.mapper.NamespaceMapper;
import org.apache.shenyu.admin.validation.annotation.Existed;

import java.io.Serializable;
import java.util.List;
import java.util.Objects;

/**
 * discovery bean form front.
 */
public class DiscoveryDTO implements Serializable {

    private static final long serialVersionUID = -5103326719088312738L;

    private String id;

    /**
     * plugin level.
     */
    @NotNull(message = "level not null")
    private String level;

    /**
     * name. The configuration export writes it as {@code discoveryName}, the name the view uses, so the import
     * reads both.
     */
    @NotNull(message = "name not null")
    @SerializedName(value = "name", alternate = "discoveryName")
    private String name;

    /**
     * plugin name.
     */
    @NotNull(message = "pluginName not null")
    private String pluginName;

    /**
     * discovery type. The configuration export writes it as {@code discoveryType}, the name the view uses, so the
     * import reads both.
     */
    @NotNull(message = "type not null")
    @SerializedName(value = "type", alternate = "discoveryType")
    private String type;

    /**
     * serviceList.
     */
    @NotNull(message = "serverList not null")
    private String serverList;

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
     *
     * @deprecated Omit from discovery insert or update requests. Use POST /proxy-selector/binding for selector bindings.
     */
    @Deprecated
    private DiscoveryHandlerDTO discoveryHandler;

    /**
     * discoveryRel.
     *
     * @deprecated Omit from discovery insert or update requests. Use POST /proxy-selector/binding for selector bindings.
     */
    @Deprecated
    private DiscoveryRelDTO discoveryRel;

    /**
     * discoveryHandlerList.
     *
     * <p>Every handler row of an archived discovery, one for each proxy selector that uses it. Entry i belongs to
     * entry i of {@link #discoveryRelList}.
     *
     * @deprecated Only the configuration import reads it. Omit from discovery insert or update requests. Use POST /proxy-selector/binding for selector bindings.
     */
    @Deprecated
    private List<DiscoveryHandlerDTO> discoveryHandlerList;

    /**
     * discoveryRelList.
     *
     * <p>The relation of each entry of {@link #discoveryHandlerList}, in the same order.
     *
     * @deprecated Only the configuration import reads it. Omit from discovery insert or update requests. Use POST /proxy-selector/binding for selector bindings.
     */
    @Deprecated
    private List<DiscoveryRelDTO> discoveryRelList;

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
    public String getName() {
        return name;
    }

    /**
     * set name.
     *
     * @param name name
     */
    public void setName(final String name) {
        this.name = name;
    }

    /**
     * get type.
     *
     * @return type
     */
    public String getType() {
        return type;
    }

    /**
     * set type.
     *
     * @param type type
     */
    public void setType(final String type) {
        this.type = type;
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
     * get level.
     *
     * @return level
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
     * get plugin name.
     *
     * @return plugin name
     */
    public String getPluginName() {
        return pluginName;
    }

    /**
     * set plugin name.
     *
     * @param pluginName plugin name
     */
    public void setPluginName(final String pluginName) {
        this.pluginName = pluginName;
    }

    /**
     * Get discovery handler.
     * @return discovery handler
     */
    public DiscoveryHandlerDTO getDiscoveryHandler() {
        return discoveryHandler;
    }

    /**
     * Set discovery handler.
     * @param discoveryHandler discovery handler
     */
    public void setDiscoveryHandler(final DiscoveryHandlerDTO discoveryHandler) {
        this.discoveryHandler = discoveryHandler;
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

    /**
     * Get discovery rel.
     * @return discovery rel
     */
    public DiscoveryRelDTO getDiscoveryRel() {
        return discoveryRel;
    }

    /**
     * Set discovery rel.
     * @param discoveryRel discovery rel
     */
    public void setDiscoveryRel(final DiscoveryRelDTO discoveryRel) {
        this.discoveryRel = discoveryRel;
    }

    /**
     * Get discovery handler list.
     * @return discovery handler list
     */
    public List<DiscoveryHandlerDTO> getDiscoveryHandlerList() {
        return discoveryHandlerList;
    }

    /**
     * Set discovery handler list.
     * @param discoveryHandlerList discovery handler list
     */
    public void setDiscoveryHandlerList(final List<DiscoveryHandlerDTO> discoveryHandlerList) {
        this.discoveryHandlerList = discoveryHandlerList;
    }

    /**
     * Get discovery rel list.
     * @return discovery rel list
     */
    public List<DiscoveryRelDTO> getDiscoveryRelList() {
        return discoveryRelList;
    }

    /**
     * Set discovery rel list.
     * @param discoveryRelList discovery rel list
     */
    public void setDiscoveryRelList(final List<DiscoveryRelDTO> discoveryRelList) {
        this.discoveryRelList = discoveryRelList;
    }

    /**
     * Check whether the request includes nested selector binding data.
     *
     * @return whether a handler or relation is present
     */
    public boolean hasDiscoveryBinding() {
        return Objects.nonNull(discoveryHandler) || Objects.nonNull(discoveryRel)
                || CollectionUtils.isNotEmpty(discoveryHandlerList) || CollectionUtils.isNotEmpty(discoveryRelList);
    }

    @Override
    public boolean equals(final Object o) {
        if (this == o) {
            return true;
        }
        if (Objects.isNull(o) || getClass() != o.getClass()) {
            return false;
        }

        DiscoveryDTO that = (DiscoveryDTO) o;
        return Objects.equals(id, that.id) && Objects.equals(name, that.name) && Objects.equals(type, that.type)
                && Objects.equals(serverList, that.serverList) && Objects.equals(props, that.props)
                && Objects.equals(level, that.level) && Objects.equals(pluginName, that.pluginName)
                && Objects.equals(discoveryHandler, that.discoveryHandler)
                && Objects.equals(discoveryRel, that.discoveryRel)
                && Objects.equals(discoveryHandlerList, that.discoveryHandlerList)
                && Objects.equals(discoveryRelList, that.discoveryRelList)
                && Objects.equals(namespaceId, that.namespaceId);
    }

    @Override
    public int hashCode() {
        return Objects.hash(id, name, type, serverList, props, level, pluginName, discoveryHandler, discoveryRel,
                discoveryHandlerList, discoveryRelList, namespaceId);
    }
}
