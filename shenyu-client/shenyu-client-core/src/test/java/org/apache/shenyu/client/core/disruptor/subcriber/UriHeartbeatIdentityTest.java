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

package org.apache.shenyu.client.core.disruptor.subcriber;

import org.apache.shenyu.client.core.shutdown.ShenyuClientShutdownHook;
import org.apache.shenyu.client.core.shutdown.ShutdownHookManager;
import org.apache.shenyu.register.client.api.ShenyuClientRegisterRepository;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;
import org.apache.shenyu.register.common.enums.EventType;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;
import org.springframework.test.util.ReflectionTestUtils;

import java.io.IOException;
import java.net.InetAddress;
import java.net.ServerSocket;
import java.util.List;
import java.util.concurrent.RunnableScheduledFuture;
import java.util.concurrent.ScheduledThreadPoolExecutor;

import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;

/** Exercise the scheduled heartbeat with distinct registrations sharing one listening socket. */
class UriHeartbeatIdentityTest {

    @Test
    void keepsBothProtocolsInEachNamespaceRegardlessOfRegistrationOrder() throws IOException {
        try (ServerSocket endpoint = new ServerSocket(0, 10, InetAddress.getLoopbackAddress())) {
            URIRegisterDTO blueHttp = uri(endpoint, "blue", "http", "shop", "/shop");
            URIRegisterDTO blueWs = uri(endpoint, "blue", "websocket", "shop", "/shop");
            URIRegisterDTO greenWs = uri(endpoint, "green", "websocket", "shop", "/shop");
            URIRegisterDTO greenHttp = uri(endpoint, "green", "http", "shop", "/shop");

            assertHeartbeats(List.of(blueHttp, blueWs, greenWs, greenHttp), uri(endpoint, "blue", "http", "shop", "/shop"));
        }
    }

    @Test
    void keepsBothApplicationsWhenTheContextPathIsEmpty() throws IOException {
        try (ServerSocket endpoint = new ServerSocket(0, 10, InetAddress.getLoopbackAddress())) {
            URIRegisterDTO shop = uri(endpoint, "blue", "http", "shop", "");
            URIRegisterDTO orders = uri(endpoint, "blue", "http", "orders", "");

            assertHeartbeats(List.of(shop, orders), uri(endpoint, "blue", "http", "orders", ""));
        }
    }

    private static void assertHeartbeats(final List<URIRegisterDTO> registrations, final URIRegisterDTO duplicate) {
        ShenyuClientRegisterRepository repository = mock(ShenyuClientRegisterRepository.class);
        ShenyuClientURIExecutorSubscriber subscriber = new ShenyuClientURIExecutorSubscriber(repository);
        try (MockedStatic<ShenyuClientShutdownHook> ignored = mockStatic(ShenyuClientShutdownHook.class);
                MockedStatic<ShutdownHookManager> hooks = mockStatic(ShutdownHookManager.class)) {
            hooks.when(ShutdownHookManager::get).thenReturn(mock(ShutdownHookManager.class));
            subscriber.executor(registrations);
            subscriber.executor(List.of(duplicate));
            verify(repository, times(registrations.size() + 1)).persistURI(any(URIRegisterDTO.class));

            // Run the scheduled task directly without waiting for its initial delay.
            subscriber.start();
            ScheduledThreadPoolExecutor executor = (ScheduledThreadPoolExecutor) ReflectionTestUtils.getField(subscriber, "executor");
            RunnableScheduledFuture<?> heartbeat = (RunnableScheduledFuture<?>) executor.getQueue().iterator().next();
            assertTrue(executor.getQueue().remove(heartbeat));
            heartbeat.run();

            verify(repository, times(registrations.size())).sendHeartbeat(any(URIRegisterDTO.class));
            registrations.forEach(uri -> verify(repository).sendHeartbeat(uri));
        } finally {
            subscriber.shutdown();
        }
    }

    private static URIRegisterDTO uri(final ServerSocket endpoint, final String namespace, final String rpcType,
                                      final String appName, final String contextPath) {
        return URIRegisterDTO.builder().namespaceId(namespace).rpcType(rpcType).appName(appName).contextPath(contextPath)
                .host(endpoint.getInetAddress().getHostAddress()).port(endpoint.getLocalPort()).eventType(EventType.REGISTER).build();
    }
}
