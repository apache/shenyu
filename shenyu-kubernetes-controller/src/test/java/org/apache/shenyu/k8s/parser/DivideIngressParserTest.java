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

import io.kubernetes.client.openapi.models.V1HTTPIngressPathBuilder;
import io.kubernetes.client.openapi.models.V1Ingress;
import io.kubernetes.client.openapi.models.V1IngressBackend;
import io.kubernetes.client.openapi.models.V1IngressBuilder;
import io.kubernetes.client.openapi.models.V1IngressRuleBuilder;
import io.kubernetes.client.openapi.models.V1IngressServiceBackend;
import io.kubernetes.client.openapi.models.V1ServiceBackendPort;
import org.apache.shenyu.k8s.common.BackendTarget;
import org.apache.shenyu.k8s.common.IngressBackendPort;
import org.apache.shenyu.k8s.common.IngressConfiguration;
import org.apache.shenyu.k8s.common.ShenyuMemoryConfig;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * Tests for {@link DivideIngressParser}.
 */
public final class DivideIngressParserTest {

    @Test
    public void testParseProducesEmptyHandleAndPrimaryFallbackBindings() {
        V1IngressBackend defaultBackend = new V1IngressBackend().service(new V1IngressServiceBackend()
                .name("svc-a")
                .port(new V1ServiceBackendPort().number(9090)));
        V1Ingress ingress = new V1IngressBuilder()
                .withNewMetadata().withName("testIngress").withNamespace("test").endMetadata()
                .withNewSpec()
                .withDefaultBackend(defaultBackend)
                .withRules(new V1IngressRuleBuilder().withNewHttp().withPaths(
                        new V1HTTPIngressPathBuilder().withPath("/same-svc-diff-port").withPathType("Prefix")
                                .withNewBackend().withNewService().withName("svc-a")
                                .withNewPort().withNumber(8080).endPort().endService().endBackend().build(),
                        new V1HTTPIngressPathBuilder().withPath("/same-target").withPathType("Exact")
                                .withNewBackend().withNewService().withName("svc-a")
                                .withNewPort().withNumber(9090).endPort().endService().endBackend().build(),
                        new V1HTTPIngressPathBuilder().withPath("/no-path-service").withPathType("Prefix")
                                .withNewBackend().endBackend().build())
                        .endHttp().build())
                .endSpec()
                .build();

        ShenyuMemoryConfig result = new DivideIngressParser().parse(ingress, null);

        assertEquals(3, result.getRouteConfigList().size());

        IngressConfiguration diffPort = result.getRouteConfigList().get(0);
        assertEquals("[]", diffPort.getSelectorData().getHandle());
        assertEquals(new BackendTarget("svc-a", IngressBackendPort.from(new V1ServiceBackendPort().number(8080))),
                diffPort.getPrimaryBackend());
        assertEquals(new BackendTarget("svc-a", IngressBackendPort.from(new V1ServiceBackendPort().number(9090))),
                diffPort.getFallbackBackend());

        IngressConfiguration sameTarget = result.getRouteConfigList().get(1);
        assertEquals("[]", sameTarget.getSelectorData().getHandle());
        assertEquals(new BackendTarget("svc-a", IngressBackendPort.from(new V1ServiceBackendPort().number(9090))),
                sameTarget.getPrimaryBackend());
        assertNull(sameTarget.getFallbackBackend());

        IngressConfiguration noPathService = result.getRouteConfigList().get(2);
        assertEquals("[]", noPathService.getSelectorData().getHandle());
        assertEquals(new BackendTarget("svc-a", IngressBackendPort.from(new V1ServiceBackendPort().number(9090))),
                noPathService.getPrimaryBackend());
        assertNull(noPathService.getFallbackBackend());
    }

    @Test
    public void testParseRulelessGlobalDefaultBackendProducesEmptyHandleAndPrimaryBinding() {
        V1IngressBackend backend = new V1IngressBackend().service(new V1IngressServiceBackend()
                .name("default-svc")
                .port(new V1ServiceBackendPort().number(8443)));
        V1Ingress ingress = new V1IngressBuilder()
                .withNewMetadata().withName("testIngress").withNamespace("test").endMetadata()
                .withNewSpec().withDefaultBackend(backend).endSpec()
                .build();

        ShenyuMemoryConfig result = new DivideIngressParser().parse(ingress, null);

        assertNotNull(result.getGlobalDefaultBackend());
        IngressConfiguration config = result.getGlobalDefaultBackend().getRight();
        assertEquals("[]", config.getSelectorData().getHandle());
        assertEquals(new BackendTarget("default-svc", IngressBackendPort.from(new V1ServiceBackendPort().number(8443))),
                config.getPrimaryBackend());
        assertNull(config.getFallbackBackend());
    }
}
