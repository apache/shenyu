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
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

class ProtocolClientConfigurationsTest {

    @Test
    void testResolvesByRpcTypeWhenPrimaryIsNull() {
        ClientRegisterConfig grpc = protocolConfig(RpcTypeEnum.GRPC);
        ClientRegisterConfig websocket = protocolConfig(RpcTypeEnum.WEB_SOCKET);
        ProtocolClientConfigurations configurations = new ProtocolClientConfigurations(null, List.of(grpc, websocket));

        assertSame(grpc, configurations.forApi(RpcTypeEnum.GRPC.getName()));
        assertSame(websocket, configurations.forApi(RpcTypeEnum.WEB_SOCKET.getName()));
        assertSame(grpc, configurations.forLocalUri(RpcTypeEnum.GRPC.getName()));
        assertSame(websocket, configurations.forLocalUri(RpcTypeEnum.WEB_SOCKET.getName()));
    }

    @Test
    void testMissingConfigurationThrowsIllegalStateWhenPrimaryIsNull() {
        final ClientRegisterConfig grpc = protocolConfig(RpcTypeEnum.GRPC);
        ProtocolClientConfigurations empty = new ProtocolClientConfigurations(null, List.of());

        IllegalStateException emptyApiError = assertThrows(IllegalStateException.class, () -> empty.forApi(RpcTypeEnum.HTTP.getName()));
        assertTrue(emptyApiError.getMessage().contains(RpcTypeEnum.HTTP.getName()));
        assertTrue(emptyApiError.getMessage().contains("wired RPC types: []"));

        IllegalStateException emptyUriError = assertThrows(IllegalStateException.class, () -> empty.forLocalUri(RpcTypeEnum.HTTP.getName()));
        assertTrue(emptyUriError.getMessage().contains(RpcTypeEnum.HTTP.getName()));
        assertTrue(emptyUriError.getMessage().contains("wired RPC types: []"));

        ProtocolClientConfigurations grpcOnly = new ProtocolClientConfigurations(null, List.of(grpc));
        IllegalStateException unmatchedApiError = assertThrows(IllegalStateException.class, () -> grpcOnly.forApi(RpcTypeEnum.HTTP.getName()));
        assertTrue(unmatchedApiError.getMessage().contains(RpcTypeEnum.HTTP.getName()));
        assertTrue(unmatchedApiError.getMessage().contains("wired RPC types: [grpc]"));

        IllegalStateException unmatchedUriError = assertThrows(IllegalStateException.class, () -> grpcOnly.forLocalUri(RpcTypeEnum.HTTP.getName()));
        assertTrue(unmatchedUriError.getMessage().contains(RpcTypeEnum.HTTP.getName()));
        assertTrue(unmatchedUriError.getMessage().contains("wired RPC types: [grpc]"));

        ProtocolClientConfigurations duplicateGrpc = new ProtocolClientConfigurations(null, List.of(grpc, protocolConfig(RpcTypeEnum.GRPC)));
        IllegalStateException duplicateError = assertThrows(IllegalStateException.class, () -> duplicateGrpc.forApi(RpcTypeEnum.GRPC.getName()));
        assertTrue(duplicateError.getMessage().contains(RpcTypeEnum.GRPC.getName()));
        assertTrue(duplicateError.getMessage().contains("wired RPC types: [grpc, grpc]"));
    }

    @Test
    void testSinglePrimaryRetainsCustomExtractorFallback() {
        ClientRegisterConfig http = protocolConfig(RpcTypeEnum.HTTP);
        ProtocolClientConfigurations configurations = new ProtocolClientConfigurations(http, List.of(http));

        assertSame(http, configurations.forApi("custom-rpc"));
    }

    private static ClientRegisterConfig protocolConfig(final RpcTypeEnum rpcType) {
        ClientRegisterConfig config = mock(ClientRegisterConfig.class);
        when(config.getRpcTypeEnum()).thenReturn(rpcType);
        return config;
    }
}
