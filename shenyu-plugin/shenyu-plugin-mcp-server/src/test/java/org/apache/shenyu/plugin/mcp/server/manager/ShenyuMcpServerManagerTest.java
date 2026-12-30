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

package org.apache.shenyu.plugin.mcp.server.manager;

import io.modelcontextprotocol.server.McpAsyncServer;
import org.apache.shenyu.plugin.mcp.server.transport.ShenyuSseServerTransportProvider;
import org.apache.shenyu.plugin.mcp.server.transport.ShenyuStreamableHttpServerTransportProvider;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.test.util.ReflectionTestUtils;
import reactor.core.publisher.Mono;
import reactor.test.scheduler.VirtualTimeScheduler;

import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoMoreInteractions;
import static org.mockito.Mockito.when;

/**
 * Test case for {@link ShenyuMcpServerManager}.
 */
@ExtendWith(MockitoExtension.class)
class ShenyuMcpServerManagerTest {

    private static final String SERVER_PATH = "/mcp/tool-removal";

    private static final String TOOL_NAME = "test-tool";

    private ShenyuMcpServerManager shenyuMcpServerManager;

    @BeforeEach
    void setUp() {
        shenyuMcpServerManager = new ShenyuMcpServerManager();
    }

    
    
    @Test
    void testGetOrCreateMcpServerTransport() {
        String uri = "/mcp/test";
        String messageEndpoint = "/message";
        
        ShenyuSseServerTransportProvider transport = shenyuMcpServerManager.getOrCreateMcpServerTransport(uri, messageEndpoint);
        
        assertNotNull(transport);
        assertTrue(shenyuMcpServerManager.hasMcpServer(uri));
    }

    @Test
    void testGetOrCreateStreamableHttpTransport() {
        String uri = "/mcp/test/streamablehttp";
        
        ShenyuStreamableHttpServerTransportProvider transport = shenyuMcpServerManager.getOrCreateStreamableHttpTransport(uri);
        
        assertNotNull(transport);
        assertTrue(shenyuMcpServerManager.hasMcpServer(uri));
    }

    @Test
    void testCanRouteWithExactMatch() {
        String uri = "/mcp/test";
        String messageEndpoint = "/message";
        
        shenyuMcpServerManager.getOrCreateMcpServerTransport(uri, messageEndpoint);
        
        assertTrue(shenyuMcpServerManager.canRoute(uri));
        assertTrue(shenyuMcpServerManager.canRoute(uri + messageEndpoint));
    }

    @Test
    void testCanRouteWithPatternMatch() {
        String uri = "/mcp/test";
        String messageEndpoint = "/message";
        
        shenyuMcpServerManager.getOrCreateMcpServerTransport(uri, messageEndpoint);
        
        assertTrue(shenyuMcpServerManager.canRoute(uri + "/anything"));
        assertTrue(shenyuMcpServerManager.canRoute(uri + messageEndpoint + "/anything"));
    }

    @Test
    void testCanRouteWithNoMatch() {
        assertFalse(shenyuMcpServerManager.canRoute("/unknown/path"));
    }

    @Test
    void testAddTool() {
        String serverPath = "/mcp/test";
        String messageEndpoint = "/message";
        
        // First create the server
        shenyuMcpServerManager.getOrCreateMcpServerTransport(serverPath, messageEndpoint);
        
        // Then add a tool
        String toolName = "testTool";
        String description = "A test tool";
        String requestTemplate = "{\"url\":\"/test\",\"method\":\"GET\"}";
        String inputSchema = "{\"type\":\"object\"}";
        
        // This should not throw an exception
        shenyuMcpServerManager.addTool(serverPath, toolName, description, requestTemplate, inputSchema);
    }

    @Test
    void testRemoveTool() {
        String serverPath = "/mcp/test";
        String messageEndpoint = "/message";
        String toolName = "testTool";
        
        // First create the server
        shenyuMcpServerManager.getOrCreateMcpServerTransport(serverPath, messageEndpoint);
        
        // This should not throw an exception even if tool doesn't exist
        shenyuMcpServerManager.removeTool(serverPath, toolName);
    }

    @Test
    void testRemoveToolAcceptsCompletionAndMissingTool() {
        McpAsyncServer server = mockSharedServer();
        when(server.removeTool(TOOL_NAME)).thenReturn(Mono.empty());
        when(server.removeTool("missing")).thenReturn(Mono.error(new IllegalStateException("Tool with name 'missing' not found")));

        assertDoesNotThrow(() -> shenyuMcpServerManager.removeTool(SERVER_PATH, TOOL_NAME));
        assertDoesNotThrow(() -> shenyuMcpServerManager.removeTool(SERVER_PATH, "missing"));
    }

    @Test
    void testRemoveToolCancelsOnTimeout() throws Exception {
        McpAsyncServer server = mockSharedServer();
        CountDownLatch subscribed = new CountDownLatch(1);
        AtomicBoolean cancelled = new AtomicBoolean();
        when(server.removeTool(TOOL_NAME)).thenReturn(pendingRemoval(subscribed, cancelled));

        VirtualTimeScheduler clock = VirtualTimeScheduler.getOrSet();
        ExecutorService worker = Executors.newSingleThreadExecutor();
        try {
            Future<?> removal = worker.submit(() -> shenyuMcpServerManager.removeTool(SERVER_PATH, TOOL_NAME));
            assertTrue(subscribed.await(5, TimeUnit.SECONDS));

            clock.advanceTimeBy(Duration.ofSeconds(9));
            assertFalse(removal.isDone());
            clock.advanceTimeBy(Duration.ofSeconds(1));

            ExecutionException failure = assertThrows(ExecutionException.class, () -> removal.get(5, TimeUnit.SECONDS));
            assertInstanceOf(TimeoutException.class, failure.getCause().getCause());
            assertTrue(cancelled.get());
        } finally {
            worker.shutdownNow();
            VirtualTimeScheduler.reset();
        }
    }

    @Test
    void testRemoveToolPreservesInterruptStatus() throws Exception {
        McpAsyncServer server = mockSharedServer();
        CountDownLatch subscribed = new CountDownLatch(1);
        AtomicBoolean cancelled = new AtomicBoolean();
        AtomicReference<Thread> caller = new AtomicReference<>();
        when(server.removeTool(TOOL_NAME)).thenReturn(pendingRemoval(subscribed, cancelled));

        ExecutorService worker = Executors.newSingleThreadExecutor();
        try {
            Future<Boolean> interrupted = worker.submit(() -> {
                caller.set(Thread.currentThread());
                RuntimeException failure = assertThrows(RuntimeException.class, () -> shenyuMcpServerManager.removeTool(SERVER_PATH, TOOL_NAME));
                assertInstanceOf(InterruptedException.class, failure.getCause());
                return Thread.currentThread().isInterrupted();
            });
            assertTrue(subscribed.await(5, TimeUnit.SECONDS));
            caller.get().interrupt();
            assertTrue(interrupted.get(5, TimeUnit.SECONDS));
            assertTrue(cancelled.get());
        } finally {
            worker.shutdownNow();
        }
    }

    @Test
    void testAddToolStopsWhenRemovingItsPreviousRegistrationFails() {
        McpAsyncServer server = mockSharedServer();
        when(server.removeTool(TOOL_NAME)).thenReturn(Mono.error(new IllegalStateException("removal failed")));

        assertThrows(IllegalStateException.class, () -> shenyuMcpServerManager.addTool(SERVER_PATH, TOOL_NAME, "replacement", "{}", "{}"));
        verify(server).removeTool(TOOL_NAME);
        verifyNoMoreInteractions(server);
    }

    @Test
    void testRemoveMcpServer() {
        String uri = "/mcp/test";
        String messageEndpoint = "/message";
        
        shenyuMcpServerManager.getOrCreateMcpServerTransport(uri, messageEndpoint);
        assertTrue(shenyuMcpServerManager.hasMcpServer(uri));
        
        shenyuMcpServerManager.removeMcpServer(uri);
        assertFalse(shenyuMcpServerManager.hasMcpServer(uri));
    }

    @ParameterizedTest
    @ValueSource(strings = {"/mcp/api-v2", "/mcp/api/v2"})
    void testRemoveMcpServerPreservesOtherServersWithSamePrefix(final String otherPath) {
        String path = "/mcp/api";
        shenyuMcpServerManager.getOrCreateMcpServerTransport(path, "/rpc");
        shenyuMcpServerManager.getOrCreateStreamableHttpTransport(path + "/streamablehttp");
        shenyuMcpServerManager.getOrCreateMcpServerTransport(otherPath, "/message");
        shenyuMcpServerManager.getOrCreateStreamableHttpTransport(otherPath + "/streamablehttp");
        assertServerRoutes(path, "/rpc", true);
        assertServerRoutes(otherPath, "/message", true);

        shenyuMcpServerManager.removeMcpServer(path);

        assertFalse(shenyuMcpServerManager.hasMcpServer(path));
        assertServerRoutes(path, "/rpc", false);
        assertTrue(shenyuMcpServerManager.hasMcpServer(otherPath));
        assertServerRoutes(otherPath, "/message", true);
    }

    @Test
    void testRemoveMcpServerPreservesStreamableHttpRoutesWithoutSse() {
        String endpoint = "/mcp/api/streamablehttp";
        String sibling = "/mcp/api-v2/streamablehttp";
        shenyuMcpServerManager.getOrCreateStreamableHttpTransport("http://localhost:9195" + endpoint + "?debug=true");
        shenyuMcpServerManager.getOrCreateStreamableHttpTransport(sibling);
        assertTrue(shenyuMcpServerManager.canRoute(endpoint));
        assertTrue(shenyuMcpServerManager.canRoute(sibling));

        shenyuMcpServerManager.removeMcpServer(endpoint);

        assertFalse(shenyuMcpServerManager.canRoute(endpoint));
        assertFalse(shenyuMcpServerManager.canRoute(endpoint + "/anything"));
        assertTrue(shenyuMcpServerManager.canRoute(sibling));
        assertTrue(shenyuMcpServerManager.canRoute(sibling + "/anything"));
    }

    @Test
    void testRemoveMcpServerPreservesAnotherServerAtItsMessageEndpoint() {
        String nested = "/mcp/api/rpc";
        shenyuMcpServerManager.getOrCreateMcpServerTransport(nested, "/message");
        shenyuMcpServerManager.getOrCreateMcpServerTransport("/mcp/api", "/rpc");

        shenyuMcpServerManager.removeMcpServer("/mcp/api");

        assertFalse(shenyuMcpServerManager.canRoute("/mcp/api/sse"));
        assertTrue(shenyuMcpServerManager.canRoute(nested));
        assertTrue(shenyuMcpServerManager.canRoute(nested + "/sse"));
        shenyuMcpServerManager.removeMcpServer(nested);
        assertFalse(shenyuMcpServerManager.canRoute(nested));
        assertFalse(shenyuMcpServerManager.canRoute(nested + "/sse"));
    }

    private void assertServerRoutes(final String path, final String messageEndpoint, final boolean expected) {
        for (String suffix : List.of("", "/sse", messageEndpoint, messageEndpoint + "/anything", "/streamablehttp", "/streamablehttp/anything")) {
            assertEquals(expected, shenyuMcpServerManager.canRoute(path + suffix), path + suffix);
        }
    }

    @Test
    void testGetSupportedProtocols() {
        String uri = "/mcp";
        String messageEndpoint = "/mcp/message";
        
        shenyuMcpServerManager.getOrCreateMcpServerTransport(uri, messageEndpoint);
        
        Set<String> protocols = shenyuMcpServerManager.getSupportedProtocols(uri);
        assertNotNull(protocols);
        assertTrue(protocols.contains("SSE"));
    }

    @Test
    void testGetSupportedProtocolsForStreamableHttp() {
        String uri = "/mcp/test/streamablehttp";
        
        shenyuMcpServerManager.getOrCreateStreamableHttpTransport(uri);
        
        Set<String> protocols = shenyuMcpServerManager.getSupportedProtocols("/mcp/test");
        assertNotNull(protocols);
        assertTrue(protocols.contains("Streamable HTTP"));
    }

    @Test
    void testNormalizeServerPathWithStreamableHttp() {
        String uri = "/mcp/test/streamablehttp";
        
        shenyuMcpServerManager.getOrCreateStreamableHttpTransport(uri);
        
        // Both the original URI and normalized path should work
        assertTrue(shenyuMcpServerManager.hasMcpServer(uri));
        assertTrue(shenyuMcpServerManager.hasMcpServer("/mcp/test"));
    }

    @Test
    void testRegisterRouteWithFullUriAndQuery() {
        String uri = "http://localhost:9195/mcp/test/streamablehttp?debug=true#anchor";

        shenyuMcpServerManager.getOrCreateStreamableHttpTransport(uri);

        assertTrue(shenyuMcpServerManager.canRoute("/mcp/test/streamablehttp"));
        assertTrue(shenyuMcpServerManager.hasMcpServer("/mcp/test"));
    }

    @SuppressWarnings("unchecked")
    private McpAsyncServer mockSharedServer() {
        McpAsyncServer server = mock(McpAsyncServer.class);
        Map<String, McpAsyncServer> sharedServers = (Map<String, McpAsyncServer>) ReflectionTestUtils.getField(shenyuMcpServerManager, "sharedServerMap");
        assertNotNull(sharedServers);
        sharedServers.put(SERVER_PATH, server);
        return server;
    }

    private Mono<Void> pendingRemoval(final CountDownLatch subscribed, final AtomicBoolean cancelled) {
        return Mono.create(sink -> {
            sink.onCancel(() -> cancelled.set(true));
            subscribed.countDown();
        });
    }
}
