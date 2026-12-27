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

package org.apache.shenyu.springboot.starter.k8s;

import org.springframework.boot.context.properties.ConfigurationProperties;

import java.util.ArrayList;
import java.util.List;

/**
 * Configuration properties for the Kubernetes Gateway API controller mode.
 */
@ConfigurationProperties(prefix = "shenyu.k8s.gateway-api")
public class ShenyuGatewayApiProperties {

    /**
     * Externally reachable listener ports mapped to the served data-plane port
     * ({@code server.port}); Gateway listeners on these ports are accepted and programmed.
     */
    private List<Integer> listenerPorts = new ArrayList<>();

    /**
     * Addresses published in {@code Gateway.status.addresses}; IP literals are typed
     * {@code IPAddress}, everything else {@code Hostname}.
     */
    private List<String> addresses = new ArrayList<>();

    /**
     * Get mapped listener ports.
     *
     * @return mapped listener ports
     */
    public List<Integer> getListenerPorts() {
        return listenerPorts;
    }

    /**
     * Set mapped listener ports.
     *
     * @param listenerPorts mapped listener ports
     */
    public void setListenerPorts(final List<Integer> listenerPorts) {
        this.listenerPorts = listenerPorts;
    }

    /**
     * Get published addresses.
     *
     * @return published addresses
     */
    public List<String> getAddresses() {
        return addresses;
    }

    /**
     * Set published addresses.
     *
     * @param addresses published addresses
     */
    public void setAddresses(final List<String> addresses) {
        this.addresses = addresses;
    }
}
