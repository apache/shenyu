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

package org.apache.shenyu.client.core.register.registrar;

import org.apache.shenyu.client.core.register.ClientRegisterConfig;
import org.apache.shenyu.common.enums.RpcTypeEnum;

import java.util.List;
import java.util.Objects;

/** Selects the registration settings for the protocol advertised by an event. */
final class ProtocolClientConfigurations {

    private final ClientRegisterConfig primary;

    private final List<ClientRegisterConfig> configurations;

    ProtocolClientConfigurations(final ClientRegisterConfig primary, final List<ClientRegisterConfig> configurations) {
        this.primary = primary;
        this.configurations = List.copyOf(configurations);
    }

    ClientRegisterConfig forApi(final String rpcType) {
        // A standalone registrar historically accepts endpoints supplied by custom extractors.
        if (Objects.nonNull(primary) && configurations.size() == 1 && configurations.get(0) == primary) {
            return primary;
        }
        return resolve(rpcType, "API registration");
    }

    ClientRegisterConfig forLocalUri(final String rpcType) {
        return resolve(rpcType, "Local URI registration");
    }

    private ClientRegisterConfig resolve(final String rpcType, final String operation) {
        if (Objects.nonNull(primary) && (configurations.isEmpty() || matchesProtocol(primary, rpcType))) {
            return primary;
        }
        List<ClientRegisterConfig> matching = configurations.stream().filter(configuration -> matchesProtocol(configuration, rpcType)).toList();
        if (matching.size() != 1) {
            String message = operation + " requires one client configuration for RPC type " + rpcType;
            if (Objects.isNull(primary)) {
                message += "; wired RPC types: " + wiredRpcTypes();
            }
            throw new IllegalStateException(message);
        }
        return matching.get(0);
    }

    private List<String> wiredRpcTypes() {
        return configurations.stream()
                .filter(Objects::nonNull)
                .map(ClientRegisterConfig::getRpcTypeEnum)
                .filter(Objects::nonNull)
                .map(RpcTypeEnum::getName)
                .toList();
    }

    private static boolean matchesProtocol(final ClientRegisterConfig configuration, final String rpcType) {
        if (Objects.isNull(configuration)) {
            return false;
        }
        RpcTypeEnum protocol = configuration.getRpcTypeEnum();
        return Objects.nonNull(protocol) && protocol.getName().equals(rpcType);
    }
}
