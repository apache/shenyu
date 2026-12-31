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

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Objects;

public class IngressConfiguration {

    private final SelectorData selectorData;

    private final List<RuleData> ruleDataList;

    private final List<MetaData> metaDataList;

    private final BackendTarget primaryBackend;

    private final BackendTarget fallbackBackend;

    private final List<PublishedUpstream> upstreams;

    /**
     * constructor.
     * @param selectorData selectorData
     * @param ruleDataList ruleData
     * @param metaDataList metaData
     */
    public IngressConfiguration(final SelectorData selectorData, final List<RuleData> ruleDataList, final List<MetaData> metaDataList) {
        this(selectorData, ruleDataList, metaDataList, null, null, null);
    }

    /**
     * Constructor carrying structured upstream entries decoupled from {@code SelectorData.handle}.
     *
     * @param selectorData selectorData
     * @param ruleDataList ruleDataList
     * @param metaDataList metaDataList
     * @param upstreams structured upstream entries, may be null
     */
    public IngressConfiguration(final SelectorData selectorData,
                                final List<RuleData> ruleDataList,
                                final List<MetaData> metaDataList,
                                final List<PublishedUpstream> upstreams) {
        this(selectorData, ruleDataList, metaDataList, null, null, upstreams);
    }

    /**
     * Constructor carrying the primary and optional fallback Kubernetes Service backend targets.
     *
     * @param selectorData selectorData
     * @param ruleDataList ruleDataList
     * @param metaDataList metaDataList
     * @param primaryBackend primary backend target, may be null
     * @param fallbackBackend optional fallback backend target, may be null
     */
    public IngressConfiguration(final SelectorData selectorData,
                                final List<RuleData> ruleDataList,
                                final List<MetaData> metaDataList,
                                final BackendTarget primaryBackend,
                                final BackendTarget fallbackBackend) {
        this(selectorData, ruleDataList, metaDataList, primaryBackend, fallbackBackend, null);
    }

    private IngressConfiguration(final SelectorData selectorData,
                                 final List<RuleData> ruleDataList,
                                 final List<MetaData> metaDataList,
                                 final BackendTarget primaryBackend,
                                 final BackendTarget fallbackBackend,
                                 final List<PublishedUpstream> upstreams) {
        this.selectorData = selectorData;
        this.ruleDataList = ruleDataList;
        this.metaDataList = metaDataList;
        this.primaryBackend = primaryBackend;
        this.fallbackBackend = fallbackBackend;
        this.upstreams = Objects.isNull(upstreams) ? null : Collections.unmodifiableList(new ArrayList<>(upstreams));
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
     * Get the primary backend target declared for this selector.
     *
     * @return primary backend target, or null when unspecified
     */
    public BackendTarget getPrimaryBackend() {
        return primaryBackend;
    }

    /**
     * Get the optional fallback backend target (from {@code spec.defaultBackend}).
     *
     * @return fallback backend target, or null when absent
     */
    public BackendTarget getFallbackBackend() {
        return fallbackBackend;
    }

    /**
     * Get the structured upstream entries decoupled from {@code SelectorData.handle}.
     *
     * @return immutable upstream list, or null when not attached
     */
    public List<PublishedUpstream> getUpstreams() {
        return upstreams;
    }
}
