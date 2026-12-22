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
import io.kubernetes.client.openapi.models.V1ServicePortBuilder;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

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
    public void testSelectEndpointPortMatchesTcpPortsAndFallsBackToFirstTcpPort() {
        CoreV1EndpointPort udp = new CoreV1EndpointPort().protocol("UDP").port(53).name("dns");
        CoreV1EndpointPort tcpFirst = new CoreV1EndpointPort().protocol("TCP").port(8080).name("http");
        CoreV1EndpointPort tcpSecond = new CoreV1EndpointPort().protocol("TCP").port(9090).name("grpc");

        assertNull(IngressBackendPort.selectEndpointPort(List.of(), null));
        assertNull(IngressBackendPort.selectEndpointPort(List.of(udp), IngressBackendPort.from(new V1ServiceBackendPort().number(53))));

        List<CoreV1EndpointPort> ports = List.of(udp, tcpFirst, tcpSecond);
        assertSame(tcpFirst, IngressBackendPort.selectEndpointPort(ports, null));
        assertSame(tcpSecond, IngressBackendPort.selectEndpointPort(
                ports, IngressBackendPort.from(new V1ServiceBackendPort().number(9090))));
        assertSame(tcpSecond, IngressBackendPort.selectEndpointPort(
                ports, IngressBackendPort.from(new V1ServiceBackendPort().name("grpc"))));
        assertSame(tcpFirst, IngressBackendPort.selectEndpointPort(
                ports, IngressBackendPort.from(new V1ServiceBackendPort().number(7000))));
    }

    @Test
    public void testMatchesEqualsHashCodeAndToString() {
        IngressBackendPort numberPort = IngressBackendPort.from(new V1ServiceBackendPort().number(8080));
        IngressBackendPort namePort = IngressBackendPort.from(new V1ServiceBackendPort().name("http"));

        assertTrue(numberPort.matches(new CoreV1EndpointPort().port(8080)));
        assertFalse(numberPort.matches(new CoreV1EndpointPort().port(9090)));
        assertTrue(namePort.matches(new CoreV1EndpointPort().name("http")));
        assertFalse(namePort.matches(new CoreV1EndpointPort().name("https")));

        IngressBackendPort sameNumberPort = IngressBackendPort.from(new V1ServiceBackendPort().number(8080));
        assertEquals(numberPort, numberPort);
        assertEquals(numberPort, sameNumberPort);
        assertEquals(numberPort.hashCode(), sameNumberPort.hashCode());
        assertNotEquals(numberPort, namePort);
        assertNotEquals(numberPort, null);
        assertNotEquals(numberPort, "8080");
        assertEquals("IngressBackendPort{name='null', number=8080}", numberPort.toString());
        assertEquals("IngressBackendPort{name='http', number=null}", namePort.toString());
    }

    @Test
    public void testResolveMapsServicePortToIntegerAndNamedTargetPortsWithoutAliasCollisionOrUdpShadowing() {
        V1Service service = new V1ServiceBuilder()
                .withNewSpec()
                .withPorts(
                        new V1ServicePortBuilder().withPort(53).withName("dns-udp").withProtocol("UDP").withTargetPort(new IntOrString(5353)).build(),
                        new V1ServicePortBuilder().withPort(53).withName("dns-tcp").withProtocol("TCP").withTargetPort(new IntOrString(8053)).build(),
                        new V1ServicePortBuilder().withPort(80).withName("api").withProtocol("TCP").withTargetPort(new IntOrString("http")).build(),
                        new V1ServicePortBuilder().withPort(81).withName("http").withProtocol("TCP").withTargetPort(new IntOrString("metrics")).build(),
                        new V1ServicePortBuilder().withPort(9090).withProtocol("TCP").withTargetPort(new IntOrString("grpc")).build(),
                        new V1ServicePortBuilder().withPort(7070).withName("admin").withProtocol("TCP").withTargetPort(new IntOrString(17070)).build())
                .endSpec()
                .build();

        CoreV1EndpointPort epHttpPort = new CoreV1EndpointPort().protocol("TCP").port(19090).name("http");
        CoreV1EndpointPort epApi = new CoreV1EndpointPort().protocol("TCP").port(18080).name("api");
        CoreV1EndpointPort epGrpc = new CoreV1EndpointPort().protocol("TCP").port(19091).name("grpc");
        CoreV1EndpointPort epAdmin = new CoreV1EndpointPort().protocol("TCP").port(17070).name("mgmt");
        CoreV1EndpointPort epDnsTcp = new CoreV1EndpointPort().protocol("TCP").port(8053).name("dns-tcp");
        List<CoreV1EndpointPort> endpointPorts = List.of(epHttpPort, epApi, epGrpc, epAdmin, epDnsTcp);

        // Named ServicePort api:80 -> targetPort: http must match EndpointPort name "api", not "http".
        IngressBackendPort apiResolved = IngressBackendPort.resolve(new V1ServiceBackendPort().number(80), service);
        assertSame(epApi, IngressBackendPort.selectEndpointPort(endpointPorts, apiResolved));

        // Numeric ServicePort 53 must ignore UDP and match TCP dns-tcp:8053.
        IngressBackendPort dnsResolved = IngressBackendPort.resolve(new V1ServiceBackendPort().number(53), service);
        assertSame(epDnsTcp, IngressBackendPort.selectEndpointPort(endpointPorts, dnsResolved));

        IngressBackendPort grpcResolved = IngressBackendPort.resolve(new V1ServiceBackendPort().number(9090), service);
        IngressBackendPort adminResolved = IngressBackendPort.resolve(new V1ServiceBackendPort().number(7070), service);
        assertSame(epGrpc, IngressBackendPort.selectEndpointPort(endpointPorts, grpcResolved));
        assertSame(epAdmin, IngressBackendPort.selectEndpointPort(endpointPorts, adminResolved));

        // Missing Service or unmatched port falls back to raw IngressBackendPort.from(...)
        IngressBackendPort rawFallback = IngressBackendPort.resolve(new V1ServiceBackendPort().number(80), null);
        assertEquals(IngressBackendPort.from(new V1ServiceBackendPort().number(80)), rawFallback);
        IngressBackendPort unmatchedFallback = IngressBackendPort.resolve(new V1ServiceBackendPort().number(6060), service);
        assertEquals(IngressBackendPort.from(new V1ServiceBackendPort().number(6060)), unmatchedFallback);
    }
}
