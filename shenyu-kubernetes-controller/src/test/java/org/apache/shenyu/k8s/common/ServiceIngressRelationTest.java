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

import io.kubernetes.client.openapi.models.V1ServiceBackendPort;
import org.apache.commons.lang3.tuple.Pair;
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link ServiceIngressRelation}, {@link IngressConfiguration} and {@link ShenyuMemoryConfig}.
 */
public final class ServiceIngressRelationTest {

    @Test
    public void testRelationIdentityEqualityAndToString() {
        IngressBackendPort port80 = IngressBackendPort.from(new V1ServiceBackendPort().number(80));
        ServiceIngressRelation relation = new ServiceIngressRelation("app-ns", "api-ingress", port80);

        assertEquals("app-ns", relation.getIngressNamespace());
        assertEquals("api-ingress", relation.getIngressName());
        assertEquals(port80, relation.getPort());
        assertTrue(relation.isSameIngress("app-ns", "api-ingress"));
        assertFalse(relation.isSameIngress("other-ns", "api-ingress"));
        assertFalse(relation.isSameIngress("app-ns", "other-ingress"));

        ServiceIngressRelation identical = new ServiceIngressRelation("app-ns", "api-ingress", port80);
        assertEquals(relation, relation);
        assertEquals(relation, identical);
        assertEquals(relation.hashCode(), identical.hashCode());
        assertNotEquals(relation, null);
        assertNotEquals(relation, "relation");
        IngressBackendPort port8080 = IngressBackendPort.from(new V1ServiceBackendPort().number(8080));
        assertNotEquals(relation, new ServiceIngressRelation("app-ns", "api-ingress", port8080));
        assertNotEquals(relation, new ServiceIngressRelation("other-ns", "api-ingress", port80));
        assertNotEquals(relation, new ServiceIngressRelation("app-ns", "other-ingress", port80));
        assertEquals("ServiceIngressRelation{ingressNamespace='app-ns', ingressName='api-ingress', "
                + "port=IngressBackendPort{name='null', number=80}}", relation.toString());
    }

    @Test
    public void testIngressConfigurationAndMemoryConfigDiagnostics() {
        SelectorData selector = SelectorData.builder().id("sel-1").build();
        List<RuleData> rules = List.of(RuleData.builder().id("rule-1").build());
        List<MetaData> metas = List.of(MetaData.builder().id("meta-1").build());
        IngressConfiguration ingressConfig = new IngressConfiguration(selector, rules, metas);

        assertSame(selector, ingressConfig.getSelectorData());
        assertSame(rules, ingressConfig.getRuleDataList());
        assertSame(metas, ingressConfig.getMetaDataList());

        ShenyuMemoryConfig config = new ShenyuMemoryConfig();
        assertTrue(config.isAllBackendsResolved());
        assertFalse(config.isHasUnsupportedFilters());
        assertNull(config.getRuleRejectionMessage());

        config.setHasUnsupportedFilters(true);
        assertTrue(config.isHasUnsupportedFilters());
        assertEquals("route rules declare filters which are not supported by ShenYu", config.getRuleRejectionMessage());

        config.setRuleRejectionMessage("explicit diagnostic");
        assertEquals("explicit diagnostic", config.getRuleRejectionMessage());

        Pair<Pair<String, String>, IngressConfiguration> fallback = Pair.of(Pair.of("ns", "ing"), ingressConfig);
        config.setGlobalDefaultBackend(fallback);
        config.setRouteConfigList(List.of(ingressConfig));
        config.setTlsConfigList(List.of());
        config.setAllBackendsResolved(false);
        config.setUnresolvedReason("BackendNotFound");

        assertSame(fallback, config.getGlobalDefaultBackend());
        assertEquals(1, config.getRouteConfigList().size());
        assertTrue(config.getTlsConfigList().isEmpty());
        assertFalse(config.isAllBackendsResolved());
        assertEquals("BackendNotFound", config.getUnresolvedReason());
    }
}
