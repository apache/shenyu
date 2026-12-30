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

import java.util.List;
import java.util.Objects;
import java.util.Set;

/**
 * Gateway API runtime options shared by the Gateway and HTTPRoute reconcilers:
 * the data-plane port, externally reachable listener ports mapped to it, and the
 * addresses published in {@code Gateway.status.addresses}.
 */
public final class GatewayApiOptions {

    private final int servedPort;

    private final Set<Integer> mappedListenerPorts;

    private final List<String> publishedAddresses;

    /**
     * Create options.
     *
     * @param servedPort the port the embedded ShenYu data plane listens on
     * @param mappedListenerPorts externally reachable listener ports mapped to the served port
     * @param publishedAddresses addresses published in Gateway status
     */
    public GatewayApiOptions(final int servedPort, final Set<Integer> mappedListenerPorts,
                             final List<String> publishedAddresses) {
        this.servedPort = servedPort;
        this.mappedListenerPorts = Set.copyOf(Objects.requireNonNullElse(mappedListenerPorts, Set.of()));
        this.publishedAddresses = List.copyOf(Objects.requireNonNullElse(publishedAddresses, List.of()));
    }

    /**
     * Options with only the served port and no mapped listener ports or published addresses.
     *
     * @param servedPort the port the embedded ShenYu data plane listens on
     * @return default options
     */
    public static GatewayApiOptions defaults(final int servedPort) {
        return new GatewayApiOptions(servedPort, Set.of(), List.of());
    }

    public int getServedPort() {
        return servedPort;
    }

    public Set<Integer> getMappedListenerPorts() {
        return mappedListenerPorts;
    }

    public List<String> getPublishedAddresses() {
        return publishedAddresses;
    }

    /**
     * Whether a listener port is served directly or through an explicit mapping.
     *
     * @param port declared listener port, may be null
     * @return true when the data plane can serve traffic for that listener port
     */
    public boolean servesPort(final Long port) {
        return Objects.nonNull(port) && (port.longValue() == servedPort || mappedListenerPorts.contains(port.intValue()));
    }
}
