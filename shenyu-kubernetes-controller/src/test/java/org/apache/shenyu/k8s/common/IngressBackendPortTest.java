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

import io.kubernetes.client.openapi.models.CoreV1EndpointPort;
import io.kubernetes.client.openapi.models.V1ServiceBackendPort;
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
}
