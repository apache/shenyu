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

package org.apache.shenyu.k8s.parser;

import io.kubernetes.client.openapi.models.V1IngressBackend;
import io.kubernetes.client.openapi.models.V1IngressServiceBackend;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.OperatorEnum;
import org.apache.shenyu.common.enums.ParamTypeEnum;
import org.apache.shenyu.k8s.common.IngressBackendPort;
import org.apache.shenyu.k8s.common.IngressConfiguration;
import org.slf4j.Logger;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Objects;

/**
 * Shared helpers for Ingress parsers constructing conditions and raw backend ownership metadata.
 */
final class IngressParserSupport {

    private IngressParserSupport() {
    }

    static ConditionData buildHostCondition(final String host) {
        if (Objects.isNull(host)) {
            return null;
        }
        ConditionData hostCondition = new ConditionData();
        hostCondition.setParamType(ParamTypeEnum.DOMAIN.getName());
        hostCondition.setOperator(OperatorEnum.EQ.getAlias());
        hostCondition.setParamValue(host);
        return hostCondition;
    }

    static List<ConditionData> buildPathConditions(final ConditionData hostCondition,
                                                   final String pathPath,
                                                   final String pathType,
                                                   final Logger log) {
        OperatorEnum operator;
        if ("ImplementationSpecific".equals(pathType)) {
            operator = OperatorEnum.MATCH;
        } else if ("Prefix".equals(pathType)) {
            operator = OperatorEnum.STARTS_WITH;
        } else if ("Exact".equals(pathType)) {
            operator = OperatorEnum.EQ;
        } else {
            log.info("Invalid path type, set it with match operator");
            operator = OperatorEnum.MATCH;
        }
        ConditionData pathCondition = new ConditionData();
        pathCondition.setOperator(operator.getAlias());
        pathCondition.setParamType(ParamTypeEnum.URI.getName());
        pathCondition.setParamValue(pathPath);
        List<ConditionData> conditionList = new ArrayList<>(2);
        if (Objects.nonNull(hostCondition)) {
            conditionList.add(hostCondition);
        }
        conditionList.add(pathCondition);
        return conditionList;
    }

    static V1IngressServiceBackend extractServiceBackend(final V1IngressBackend backend) {
        if (Objects.isNull(backend) || Objects.isNull(backend.getService())
                || Objects.isNull(backend.getService().getName())) {
            return null;
        }
        return backend.getService();
    }

    static IngressConfiguration buildIngressConfiguration(final SelectorData selectorData,
                                                          final RuleData ruleData,
                                                          final V1IngressBackend pathBackend,
                                                          final V1IngressServiceBackend defaultServiceBackend) {
        V1IngressServiceBackend pathService = extractServiceBackend(pathBackend);
        String primaryName = null;
        IngressBackendPort primaryPort = null;
        String fallbackName = null;
        IngressBackendPort fallbackPort = null;
        // Record the raw ServiceBackendPort declared in the Ingress spec; targetPort resolution
        // happens dynamically at refresh time so Service targetPort updates never go stale.
        if (Objects.nonNull(pathService)) {
            primaryName = pathService.getName();
            primaryPort = IngressBackendPort.from(pathService.getPort());
            if (Objects.nonNull(defaultServiceBackend)
                    && !Objects.equals(primaryName, defaultServiceBackend.getName())) {
                fallbackName = defaultServiceBackend.getName();
                fallbackPort = IngressBackendPort.from(defaultServiceBackend.getPort());
            }
        } else if (Objects.nonNull(defaultServiceBackend)) {
            primaryName = defaultServiceBackend.getName();
            primaryPort = IngressBackendPort.from(defaultServiceBackend.getPort());
        }
        return new IngressConfiguration(selectorData, Collections.singletonList(ruleData), null,
                primaryName, primaryPort, fallbackName, fallbackPort);
    }

    static IngressConfiguration buildDefaultIngressConfiguration(final SelectorData selectorData,
                                                                 final RuleData ruleData,
                                                                 final V1IngressServiceBackend defaultServiceBackend) {
        return buildIngressConfiguration(selectorData, ruleData, null, defaultServiceBackend);
    }
}
