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

import io.kubernetes.client.custom.IntOrString;
import io.kubernetes.client.openapi.models.CoreV1EndpointPort;
import io.kubernetes.client.openapi.models.V1Service;
import io.kubernetes.client.openapi.models.V1ServiceBackendPort;
import io.kubernetes.client.openapi.models.V1ServiceBuilder;
import io.kubernetes.client.openapi.models.V1ServicePort;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;

/**
 * Test cases for {@link IngressBackendPort}.
 */
public final class IngressBackendPortTest {

    @Test
    public void testFromPrefersPositiveNumberThenTrimmedNameAndRejectsEmpty() {
        assertNull(IngressBackendPort.from(null));
        assertNull(IngressBackendPort.from(new V1ServiceBackendPort()));
        assertNull(IngressBackendPort.from(new V1ServiceBackendPort().number(0).name("   ")));
        assertNull(IngressBackendPort.from(new V1ServiceBackendPort().number(-1)));

        IngressBackendPort byNumber = IngressBackendPort.from(new V1ServiceBackendPort().number(8080).name("http"));
        assertNotNull(byNumber);
        assertEquals(Integer.valueOf(8080), byNumber.getNumber());
        assertNull(byNumber.getName());

        IngressBackendPort byName = IngressBackendPort.from(new V1ServiceBackendPort().number(0).name("  grpc  "));
        assertNotNull(byName);
        assertNull(byName.getNumber());
        assertEquals("grpc", byName.getName());
    }

    @Test
    public void testSelectEndpointPortCoexistingMappedPortsAvoidCollision() {
        V1Service service = serviceWithPorts(
                new V1ServicePort().name("web").port(80).targetPort(new IntOrString(8080)).protocol("TCP"),
                new V1ServicePort().name("alt").port(8080).targetPort(new IntOrString(9090)).protocol("TCP"));
        CoreV1EndpointPort epWeb = new CoreV1EndpointPort().name("web").port(8080).protocol("TCP");
        CoreV1EndpointPort epAlt = new CoreV1EndpointPort().name("alt").port(9090).protocol("TCP");

        assertSame(epWeb, IngressBackendPort.selectEndpointPort(List.of(epAlt, epWeb), numPort(80), service));
        assertSame(epAlt, IngressBackendPort.selectEndpointPort(List.of(epWeb, epAlt), numPort(8080), service));
        assertSame(epAlt, IngressBackendPort.selectEndpointPort(List.of(epWeb, epAlt), namePort("alt"), service));
    }

    @Test
    public void testSelectEndpointPortUnnamedServicePortWithNamedTargetPortMatchesNullAndEmptyName() {
        V1Service service = serviceWithPorts(
                new V1ServicePort().port(80).targetPort(new IntOrString("http-port")).protocol("TCP"));
        CoreV1EndpointPort epNullName = new CoreV1EndpointPort().port(8080).protocol("TCP");
        CoreV1EndpointPort epEmptyName = new CoreV1EndpointPort().name("").port(8080).protocol("TCP");

        assertSame(epNullName, IngressBackendPort.selectEndpointPort(List.of(epNullName), numPort(80), service));
        assertSame(epEmptyName, IngressBackendPort.selectEndpointPort(List.of(epEmptyName), numPort(80), service));
    }

    @Test
    public void testSelectEndpointPortAllowsDirectContainerPortCompatibility() {
        V1Service service = serviceWithPorts(
                new V1ServicePort().name("http").port(80).targetPort(new IntOrString("app-http")).protocol("TCP"));
        CoreV1EndpointPort epHttp = new CoreV1EndpointPort().name("http").port(8080).protocol("TCP");
        CoreV1EndpointPort epMetrics = new CoreV1EndpointPort().name("metrics").port(9100).protocol("TCP");

        assertSame(epHttp, IngressBackendPort.selectEndpointPort(List.of(epMetrics, epHttp), numPort(8080), service));
    }

    @Test
    public void testSelectEndpointPortEmptyServicePortsAllowsContainerPortCompatibility() {
        V1Service emptyPortsService = new V1ServiceBuilder()
                .withNewMetadata().withNamespace("ns").withName("svc").endMetadata()
                .withNewSpec().endSpec()
                .build();
        CoreV1EndpointPort epHttp = new CoreV1EndpointPort().name("http").port(8080).protocol("TCP");

        assertSame(epHttp, IngressBackendPort.selectEndpointPort(List.of(epHttp), numPort(8080), emptyPortsService));
        assertNull(IngressBackendPort.selectEndpointPort(List.of(epHttp), numPort(9090), emptyPortsService));
        assertNull(IngressBackendPort.selectEndpointPort(List.of(epHttp), namePort("http"), emptyPortsService));
    }

    @Test
    public void testSelectEndpointPortUdpOnlySubsetReturnsNullForUndeclaredPorts() {
        V1Service service = serviceWithPorts(
                new V1ServicePort().name("dns").port(53).protocol("UDP"));
        CoreV1EndpointPort epUdp = new CoreV1EndpointPort().name("dns").port(53).protocol("UDP");

        assertNull(IngressBackendPort.selectEndpointPort(List.of(epUdp), namePort("missing"), service));
        assertNull(IngressBackendPort.selectEndpointPort(List.of(epUdp), numPort(8080), service));
    }

    @Test
    public void testSelectEndpointPortRejectsMissingServiceUndeclaredPortAndNullDeclaration() {
        V1Service service = serviceWithPorts(
                new V1ServicePort().name("http").port(80).targetPort(new IntOrString(8080)).protocol("TCP"));
        CoreV1EndpointPort epHttp = new CoreV1EndpointPort().name("http").port(8080).protocol("TCP");

        assertNull(IngressBackendPort.selectEndpointPort(List.of(), numPort(80), service));
        assertNull(IngressBackendPort.selectEndpointPort(List.of(epHttp), numPort(80), null));
        assertNull(IngressBackendPort.selectEndpointPort(List.of(epHttp), null, service));
        assertNull(IngressBackendPort.selectEndpointPort(List.of(epHttp), numPort(7000), service));
        assertNull(IngressBackendPort.selectEndpointPort(List.of(epHttp), namePort("missing"), service));
    }

    @Test
    public void testSelectEndpointPortIgnoresUdpWithSameNumberOrName() {
        V1Service service = serviceWithPorts(
                new V1ServicePort().name("dns").port(53).protocol("UDP"),
                new V1ServicePort().name("http").port(80).protocol("TCP"));
        CoreV1EndpointPort epUdp = new CoreV1EndpointPort().name("dns").port(53).protocol("UDP");
        CoreV1EndpointPort epHttp = new CoreV1EndpointPort().name("http").port(80).protocol("TCP");

        assertNull(IngressBackendPort.selectEndpointPort(List.of(epUdp, epHttp), numPort(53), service));
        assertNull(IngressBackendPort.selectEndpointPort(List.of(epUdp, epHttp), namePort("dns"), service));
    }

    @Test
    public void testSelectEndpointPortDoesNotShadowUdpServicePortWithTcpContainerPort() {
        V1Service service = serviceWithPorts(
                new V1ServicePort().name("dns").port(53).protocol("UDP"),
                new V1ServicePort().name("http").port(80).targetPort(new IntOrString(53)).protocol("TCP"));
        CoreV1EndpointPort epTcpOn53 = new CoreV1EndpointPort().name("http").port(53).protocol("TCP");

        assertNull(IngressBackendPort.selectEndpointPort(List.of(epTcpOn53), numPort(53), service));
    }

    @Test
    public void testSelectEndpointPortDoesNotBorrowOtherPortWhenSubsetLacksTargetPort() {
        V1Service service = serviceWithPorts(
                new V1ServicePort().name("http").port(80).targetPort(new IntOrString(8080)).protocol("TCP"),
                new V1ServicePort().name("metrics").port(9090).targetPort(new IntOrString(9090)).protocol("TCP"));
        CoreV1EndpointPort epMetricsOnly = new CoreV1EndpointPort().name("metrics").port(9090).protocol("TCP");

        assertNull(IngressBackendPort.selectEndpointPort(List.of(epMetricsOnly), numPort(80), service));
        assertNull(IngressBackendPort.selectEndpointPort(List.of(epMetricsOnly), namePort("http"), service));
    }

    @Test
    public void testEqualsHashCodeAndToString() {
        IngressBackendPort numberPort = numPort(8080);
        final IngressBackendPort namePort = namePort("http");
        IngressBackendPort sameNumberPort = numPort(8080);

        assertEquals(numberPort, numberPort);
        assertEquals(numberPort, sameNumberPort);
        assertEquals(numberPort.hashCode(), sameNumberPort.hashCode());
        assertNotEquals(numberPort, namePort);
        assertNotEquals(numberPort, null);
        assertNotEquals(numberPort, "8080");
        assertEquals("IngressBackendPort{name='null', number=8080}", numberPort.toString());
        assertEquals("IngressBackendPort{name='http', number=null}", namePort.toString());
    }

    private static V1Service serviceWithPorts(final V1ServicePort... ports) {
        return new V1ServiceBuilder()
                .withNewMetadata().withNamespace("ns").withName("svc").endMetadata()
                .withNewSpec().withPorts(ports).endSpec()
                .build();
    }

    private static IngressBackendPort numPort(final int port) {
        return IngressBackendPort.from(new V1ServiceBackendPort().number(port));
    }

    private static IngressBackendPort namePort(final String name) {
        return IngressBackendPort.from(new V1ServiceBackendPort().name(name));
    }
}
