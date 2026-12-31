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
import io.kubernetes.client.openapi.models.V1Service;
import io.kubernetes.client.openapi.models.V1ServiceBackendPort;
import io.kubernetes.client.openapi.models.V1ServicePort;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.Collection;
import java.util.List;
import java.util.Objects;
import java.util.stream.Collectors;

/**
 * The service port selected by an ingress backend, either a port name or a port number.
 */
public final class IngressBackendPort {

    private static final Logger LOG = LoggerFactory.getLogger(IngressBackendPort.class);

    private static final String TCP_PROTOCOL = "TCP";

    private final String name;

    private final Integer number;

    private IngressBackendPort(final String name, final Integer number) {
        this.name = name;
        this.number = number;
    }

    /**
     * Build the port from the service port of an ingress backend.
     *
     * @param servicePort service port of the ingress backend, may be null
     * @return the selected service port, or null if the backend does not select one
     */
    public static IngressBackendPort from(final V1ServiceBackendPort servicePort) {
        if (Objects.isNull(servicePort)) {
            return null;
        }
        if (Objects.nonNull(servicePort.getNumber()) && servicePort.getNumber() > 0) {
            return new IngressBackendPort(null, servicePort.getNumber());
        }
        if (StringUtils.isNotBlank(servicePort.getName())) {
            return new IngressBackendPort(servicePort.getName().trim(), null);
        }
        return null;
    }

    /**
     * Select the TCP endpoint port serving the declared Ingress backend port for the given Service.
     * Resolves through {@link V1Service} ports and matches endpoint ports by protocol and Service
     * port name (treating {@code null} and blank names as equal). Retains container-port matching
     * when a declared numeric port is not declared on the Service, and never falls back to an
     * unrelated TCP port.
     *
     * @param ports endpoint ports of an endpoint subset
     * @param declared backend port declared in the Ingress spec
     * @param service Kubernetes Service object
     * @return the matching TCP endpoint port, or null when no port matches
     */
    public static CoreV1EndpointPort selectEndpointPort(final List<CoreV1EndpointPort> ports,
                                                        final IngressBackendPort declared,
                                                        final V1Service service) {
        if (CollectionUtils.isEmpty(ports)) {
            return null;
        }
        if (Objects.isNull(service) || Objects.isNull(service.getSpec())) {
            LOG.info("Service is unavailable when matching backend port {}", declared);
            return null;
        }
        if (Objects.isNull(declared)) {
            LOG.warn("Ingress backend declares no port");
            return null;
        }
        List<CoreV1EndpointPort> tcpPorts = ports.stream()
                .filter(port -> isTcp(port.getProtocol()))
                .collect(Collectors.toList());
        Collection<V1ServicePort> servicePorts = CollectionUtils.emptyIfNull(service.getSpec().getPorts());
        V1ServicePort servicePort = findMatchingServicePort(servicePorts, declared);
        if (Objects.nonNull(servicePort)) {
            return findEndpointPortByName(tcpPorts, servicePort.getName());
        }
        if (hasNonTcpServicePort(servicePorts, declared)) {
            LOG.warn("Declared backend port {} matches only a non-TCP Service port", declared);
            return null;
        }
        return matchContainerPort(tcpPorts, declared);
    }

    private static boolean hasNonTcpServicePort(final Collection<V1ServicePort> servicePorts,
                                                final IngressBackendPort declared) {
        if (Objects.isNull(declared.number)) {
            return false;
        }
        for (V1ServicePort servicePort : servicePorts) {
            if (!isTcp(servicePort.getProtocol()) && declared.number.equals(servicePort.getPort())) {
                return true;
            }
        }
        return false;
    }

    private static V1ServicePort findMatchingServicePort(final Collection<V1ServicePort> servicePorts,
                                                         final IngressBackendPort declared) {
        for (V1ServicePort servicePort : servicePorts) {
            if (!isTcp(servicePort.getProtocol())) {
                continue;
            }
            if (Objects.nonNull(declared.number) && declared.number.equals(servicePort.getPort())) {
                return servicePort;
            }
            if (Objects.isNull(declared.number) && declared.name.equals(servicePort.getName())) {
                return servicePort;
            }
        }
        return null;
    }

    private static CoreV1EndpointPort findEndpointPortByName(final List<CoreV1EndpointPort> tcpPorts,
                                                             final String servicePortName) {
        String normalized = normalizePortName(servicePortName);
        for (CoreV1EndpointPort endpointPort : tcpPorts) {
            if (normalized.equals(normalizePortName(endpointPort.getName()))) {
                return endpointPort;
            }
        }
        return null;
    }

    private static CoreV1EndpointPort matchContainerPort(final List<CoreV1EndpointPort> tcpPorts,
                                                         final IngressBackendPort declared) {
        if (Objects.nonNull(declared.number)) {
            for (CoreV1EndpointPort endpointPort : tcpPorts) {
                if (declared.number.equals(endpointPort.getPort())) {
                    LOG.info("Matched declared numeric backend port {} directly to container endpoint port {}",
                            declared.number, endpointPort.getPort());
                    return endpointPort;
                }
            }
        }
        LOG.warn("No TCP endpoint port matched undeclared backend port {}", declared);
        return null;
    }

    private static boolean isTcp(final String protocol) {
        return Objects.isNull(protocol) || TCP_PROTOCOL.equals(protocol);
    }

    private static String normalizePortName(final String portName) {
        return StringUtils.isBlank(portName) ? "" : portName.trim();
    }

    /**
     * Get the port name.
     *
     * @return port name, null if the port is selected by number
     */
    public String getName() {
        return name;
    }

    /**
     * Get the port number.
     *
     * @return port number, null if the port is selected by name
     */
    public Integer getNumber() {
        return number;
    }

    @Override
    public boolean equals(final Object o) {
        if (this == o) {
            return true;
        }
        if (Objects.isNull(o) || getClass() != o.getClass()) {
            return false;
        }
        IngressBackendPort that = (IngressBackendPort) o;
        return Objects.equals(name, that.name) && Objects.equals(number, that.number);
    }

    @Override
    public int hashCode() {
        return Objects.hash(name, number);
    }

    @Override
    public String toString() {
        return "IngressBackendPort{name='" + name + "', number=" + number + '}';
    }
}
