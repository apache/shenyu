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

package org.apache.shenyu.k8s.common;

import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;

import java.util.List;

public class IngressConfiguration {

    private final SelectorData selectorData;

    private final List<RuleData> ruleDataList;

    private final List<MetaData> metaDataList;

    private final String backendServiceName;

    private final IngressBackendPort backendPort;

    private final String fallbackServiceName;

    private final IngressBackendPort fallbackPort;

    /**
     * constructor.
     * @param selectorData selectorData
     * @param ruleDataList ruleData
     * @param metaDataList metaData
     */
    public IngressConfiguration(final SelectorData selectorData, final List<RuleData> ruleDataList, final List<MetaData> metaDataList) {
        this(selectorData, ruleDataList, metaDataList, null, null, null, null);
    }

    /**
     * Constructor carrying the owning Kubernetes Service backend metadata.
     *
     * @param selectorData selectorData
     * @param ruleDataList ruleDataList
     * @param metaDataList metaDataList
     * @param backendServiceName owning Kubernetes Service name, may be null
     * @param backendPort owning Kubernetes Service port, may be null
     */
    public IngressConfiguration(final SelectorData selectorData,
                                final List<RuleData> ruleDataList,
                                final List<MetaData> metaDataList,
                                final String backendServiceName,
                                final IngressBackendPort backendPort) {
        this(selectorData, ruleDataList, metaDataList, backendServiceName, backendPort, null, null);
    }

    /**
     * Constructor carrying both the primary owning Kubernetes Service backend and an optional
     * {@code defaultBackend} fallback Service.
     *
     * @param selectorData selectorData
     * @param ruleDataList ruleDataList
     * @param metaDataList metaDataList
     * @param backendServiceName primary owning Kubernetes Service name, may be null
     * @param backendPort primary owning Kubernetes Service port, may be null
     * @param fallbackServiceName fallback Kubernetes Service name, may be null
     * @param fallbackPort fallback Kubernetes Service port, may be null
     */
    public IngressConfiguration(final SelectorData selectorData,
                                final List<RuleData> ruleDataList,
                                final List<MetaData> metaDataList,
                                final String backendServiceName,
                                final IngressBackendPort backendPort,
                                final String fallbackServiceName,
                                final IngressBackendPort fallbackPort) {
        this.selectorData = selectorData;
        this.ruleDataList = ruleDataList;
        this.metaDataList = metaDataList;
        this.backendServiceName = backendServiceName;
        this.backendPort = backendPort;
        this.fallbackServiceName = fallbackServiceName;
        this.fallbackPort = fallbackPort;
    }

    /**
     * get selectorData.
     * @return selectorData
     */
    public SelectorData getSelectorData() {
        return selectorData;
    }

    /**
     * get RuleDataList.
     * @return ruleDataList
     */
    public List<RuleData> getRuleDataList() {
        return ruleDataList;
    }

    /**
     * get metaDataList.
     * @return metaDataList
     */
    public List<MetaData> getMetaDataList() {
        return metaDataList;
    }

    /**
     * Get the owning Kubernetes Service name.
     *
     * @return backend service name, or null when unspecified
     */
    public String getBackendServiceName() {
        return backendServiceName;
    }

    /**
     * Get the owning Kubernetes Service port.
     *
     * @return backend service port, or null when unspecified
     */
    public IngressBackendPort getBackendPort() {
        return backendPort;
    }

    /**
     * Get the optional fallback Kubernetes Service name (from {@code spec.defaultBackend}).
     *
     * @return fallback service name, or null when absent
     */
    public String getFallbackServiceName() {
        return fallbackServiceName;
    }

    /**
     * Get the optional fallback Kubernetes Service port (from {@code spec.defaultBackend}).
     *
     * @return fallback service port, or null when absent
     */
    public IngressBackendPort getFallbackPort() {
        return fallbackPort;
    }
}
