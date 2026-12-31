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

import org.apache.shenyu.common.dto.convert.plugin.CacheResourceLeaseConfig;

import java.util.List;
import java.util.Map;

/** Plugin-level validation for the optional Redis cache resource lease. */
public final class CacheResourceLeaseContract implements ConfigurationContractProvider {

    private static final String LEASE = "resourceLease";

    private static final String READ_TIMEOUT = "readTimeoutMillis";

    private static final ConfigurationContract CONTRACT = new ConfigurationContract("cache", ConfigurationScope.PLUGIN, "1", false,
            ConfigurationContract.UnknownFields.SEMANTIC_VALIDATOR,
            Map.of(LEASE, new ConfigurationContract.Field(ConfigurationContract.Type.OBJECT, false, false,
                            "omitted for legacy cache handling", "", false, null, null, List.of()),
                    READ_TIMEOUT, new ConfigurationContract.Field(ConfigurationContract.Type.INTEGER, false, false,
                            "3000", "ms", false, 1L, (long) Integer.MAX_VALUE, List.of())),
            Map.of("missing", "legacy cache", "invalidUpdate", "reject before preparing a client"));

    @Override
    public ConfigurationContract contract() {
        return CONTRACT;
    }

    @Override
    public List<ConfigurationViolation> validateSemantic(final String source) {
        try {
            CacheResourceLeaseConfig.parse(source);
            return List.of();
        } catch (IllegalArgumentException ex) {
            String field = CacheResourceLeaseConfig.hasValidReadTimeout(source) ? LEASE : READ_TIMEOUT;
            return List.of(new ConfigurationViolation(field, ConfigurationViolation.Code.SEMANTIC_INVALID));
        }
    }
}
