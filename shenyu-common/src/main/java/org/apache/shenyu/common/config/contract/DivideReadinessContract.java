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

package org.apache.shenyu.common.config.contract;

import org.apache.shenyu.common.dto.convert.rule.impl.ReadinessProbePolicy;
import org.apache.shenyu.common.enums.PluginEnum;

import java.util.List;
import java.util.Map;

/** Validate the optional Divide readiness policy before persistence and synchronization. */
public final class DivideReadinessContract implements ConfigurationContractProvider {

    private static final String FIELD = "readinessProbes";

    private static final ConfigurationContract CONTRACT = new ConfigurationContract(PluginEnum.DIVIDE.getName(), ConfigurationScope.PLUGIN, "1", false,
            ConfigurationContract.UnknownFields.ALLOW,
            Map.of(FIELD, new ConfigurationContract.Field(ConfigurationContract.Type.ARRAY, false, false, "disabled", "", false, null, null, List.of())),
            Map.of("missing", "existing Divide reachability", "invalidUpdate", "reject the submitted policy"));

    @Override
    public ConfigurationContract contract() {
        return CONTRACT;
    }

    @Override
    public List<ConfigurationViolation> validateSemantic(final String source) {
        try {
            ReadinessProbePolicy.parse(source);
            return List.of();
        } catch (IllegalArgumentException error) {
            return List.of(new ConfigurationViolation(FIELD, ConfigurationViolation.Code.SEMANTIC_INVALID));
        }
    }
}
