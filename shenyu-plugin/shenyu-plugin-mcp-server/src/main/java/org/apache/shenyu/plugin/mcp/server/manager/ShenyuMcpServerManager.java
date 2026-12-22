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

import com.fasterxml.jackson.databind.ObjectMapper;
import com.google.common.collect.Lists;
import io.modelcontextprotocol.server.McpAsyncServer;
import io.modelcontextprotocol.server.McpServer;
import io.modelcontextprotocol.server.McpServerFeatures.AsyncToolSpecification;
import io.modelcontextprotocol.server.McpSyncServerExchange;
import io.modelcontextprotocol.spec.McpSchema;
import io.modelcontextprotocol.spec.McpServerSession;
import org.apache.shenyu.plugin.mcp.server.callback.ShenyuToolCallback;
import org.apache.shenyu.plugin.mcp.server.definition.ShenyuToolDefinition;
import org.apache.shenyu.plugin.mcp.server.transport.ShenyuSseServerTransportProvider;
import org.apache.shenyu.plugin.mcp.server.transport.ShenyuStreamableHttpServerTransportProvider;
import org.apache.shenyu.plugin.mcp.server.transport.McpSessionPolicy;
import org.apache.shenyu.plugin.mcp.server.transport.McpOriginPolicy;
import org.springframework.http.HttpHeaders;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.ai.chat.model.ToolContext;
import org.springframework.ai.util.json.JsonParser;
import org.springframework.ai.tool.definition.ToolDefinition;
import org.springframework.stereotype.Component;
import org.springframework.util.AntPathMatcher;
import org.springframework.web.reactive.function.server.HandlerFunction;
import reactor.core.publisher.Mono;
import reactor.core.scheduler.Schedulers;

import java.time.Duration;
import java.util.Collections;
import java.util.HashSet;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.net.URI;
import java.util.concurrent.ConcurrentHashMap;

/**
 * Enhanced Manager for MCP servers supporting shared server instances across multiple transport protocols.
 * 
 * <p>This manager implements a unified architecture where SSE and Streamable HTTP protocols share
 * the same McpAsyncServer instance per path, with shared tool sets and capabilities.
 * Provides centralized server and tool management with protocol-specific transport layers.</p>
 *
 * @since 2.7.0.2
 */
@Component
public class ShenyuMcpServerManager implements AutoCloseable {

    private static final Logger LOG = LoggerFactory.getLogger(ShenyuMcpServerManager.class);

    /**
     * Protocol names for transport identification.
     */
    private static final String SSE_PROTOCOL = "SSE";

    private static final String STREAMABLE_HTTP_PROTOCOL = "Streamable HTTP";

    private static final Duration TOOL_OPERATION_TIMEOUT = Duration.ofSeconds(10);

    /**
     * AntPathMatcher for pattern matching.
     */
    private final AntPathMatcher pathMatcher = new AntPathMatcher();

    /**
     * Shared ObjectMapper instance for JSON processing.
     */
    private final ObjectMapper objectMapper = new ObjectMapper();

    /**
     * CORS allow headers configured by {@code shenyu.cross.allowedHeaders}.
     */
    private final String corsAllowedHeaders;

    private final McpSessionPolicy sessionPolicy;

    private final McpOriginPolicy originPolicy;

    private boolean closed;

    /**
     * Map to store normalized path to shared McpAsyncServer mapping.
     * Key: normalized server path, Value: shared McpAsyncServer instance
     */
    private final Map<String, McpAsyncServer> sharedServerMap = new ConcurrentHashMap<>();

    /**
     * Map to store route handlers for different endpoints.
     */
    private final Map<String, HandlerFunction<?>> routeMap = new ConcurrentHashMap<>();

    /**
     * Map to store composite transport providers for shared servers.
     */
    private final Map<String, CompositeTransportProvider> compositeTransportMap = new ConcurrentHashMap<>();

    /**
     * Instantiates a new manager with default CORS allow headers handling.
     */
    public ShenyuMcpServerManager() {
        this(null);
    }

    /**
     * Instantiates a new manager.
     *
     * @param corsAllowedHeaders CORS allow headers configured by {@code shenyu.cross.allowedHeaders}
     */
    public ShenyuMcpServerManager(final String corsAllowedHeaders) {
        this(corsAllowedHeaders, McpSessionPolicy.unlimited());
    }

    /**
     * Create a manager with startup-owned session limits.
     *
     * @param corsAllowedHeaders configured CORS headers
     * @param sessionPolicy per-transport capacity and idle policy
     */
    public ShenyuMcpServerManager(final String corsAllowedHeaders, final McpSessionPolicy sessionPolicy) {
        this(corsAllowedHeaders, sessionPolicy, McpOriginPolicy.NO_BROWSER_ORIGINS);
    }

    /**
     * Create a manager with explicit browser origins and session limits.
     *
     * @param corsAllowedHeaders configured CORS headers
     * @param sessionPolicy per-transport session limits
     * @param originPolicy trusted MCP origins
     */
    public ShenyuMcpServerManager(final String corsAllowedHeaders, final McpSessionPolicy sessionPolicy, final McpOriginPolicy originPolicy) {
        this.originPolicy = Objects.requireNonNull(originPolicy);
        this.corsAllowedHeaders = corsAllowedHeaders;
        this.sessionPolicy = Objects.requireNonNull(sessionPolicy);
    }

    /**
     * Check the MCP origin before reading the request or binding a session.
     *
     * @param headers request headers
     * @return whether this origin must be rejected
     */
    public boolean rejectsOrigin(final HttpHeaders headers) {
        return originPolicy.rejects(headers);
    }

    /**
     * Get or create a shared MCP server for the given path, supporting multiple transport protocols.
     *
     * @param uri The URI to create or get a server for
     * @param messageEndPoint The message endpoint path
     * @return The SSE transport provider for the URI
     */
    public ShenyuSseServerTransportProvider getOrCreateMcpServerTransport(final String uri, final String messageEndPoint) {
        String normalizedPath = processPath(uri);
        return getOrCreateTransport(normalizedPath, SSE_PROTOCOL, 
            () -> createSseTransport(normalizedPath, messageEndPoint));
    }

    /**
     * Get or create a shared MCP server for Streamable HTTP transport.
     *
     * @param uri The URI to create or get a transport provider for
     * @return The Streamable HTTP transport provider for the URI
     */
    public ShenyuStreamableHttpServerTransportProvider getOrCreateStreamableHttpTransport(final String uri) {
        String normalizedPath = processPath(uri);
        return getOrCreateTransport(normalizedPath, STREAMABLE_HTTP_PROTOCOL, 
            () -> createStreamableHttpTransport(normalizedPath, uri));
    }

    /**
     * Generic method to get or create transport providers.
     *
     * @param normalizedPath the normalized path
     * @param protocol the protocol name
     * @param transportFactory the factory function to create transport if not exists
     * @param <T> the transport type
     * @return the transport provider
     */
    @SuppressWarnings("unchecked")
    private synchronized <T> T getOrCreateTransport(final String normalizedPath, final String protocol,
                                      final java.util.function.Supplier<T> transportFactory) {
        if (closed) {
            throw new IllegalStateException("MCP server manager is closed");
        }
        CompositeTransportProvider compositeTransport = getOrCreateCompositeTransport(normalizedPath);
        
        T transport = switch (protocol) {
            case SSE_PROTOCOL -> (T) compositeTransport.getSseTransport();
            case STREAMABLE_HTTP_PROTOCOL -> (T) compositeTransport.getStreamableHttpTransport();
            default -> null;
        };
        
        if (Objects.isNull(transport)) {
            transport = transportFactory.get();
            addTransportToSharedServer(normalizedPath, protocol, transport);
        }
        
        return transport;
    }

    /**
     * Process URI to get normalized path.
     *
     * @param uri the URI to process
     * @return normalized path
     */
    private String processPath(final String uri) {
        return normalizeServerPath(uri);
    }

    /**
     * Gets or creates a composite transport provider for the given normalized path.
     *
     * @param normalizedPath the normalized server path
     * @return the composite transport provider
     */
    private CompositeTransportProvider getOrCreateCompositeTransport(final String normalizedPath) {
        return compositeTransportMap.computeIfAbsent(normalizedPath, path -> {
            LOG.debug("Creating composite transport provider for path: {}", path);
            return new CompositeTransportProvider();
        });
    }

    /**
     * Adds a transport provider to the shared server infrastructure.
     *
     * @param normalizedPath    the normalized server path
     * @param protocol          the protocol name
     * @param transportProvider the transport provider instance
     */
    private void addTransportToSharedServer(final String normalizedPath, final String protocol, final Object transportProvider) {
        // Get or create shared server
        getOrCreateSharedServer(normalizedPath);

        // Add transport to composite provider
        CompositeTransportProvider compositeTransport = compositeTransportMap.get(normalizedPath);
        if (Objects.nonNull(compositeTransport)) {
            compositeTransport.addTransport(protocol, transportProvider);
        }

        LOG.info("Added {} transport to shared server at path: {}", protocol, normalizedPath);
    }

    /**
     * Gets or creates a shared McpAsyncServer instance for the given normalized path.
     *
     * @param normalizedPath the normalized server path
     * @return the shared McpAsyncServer instance
     */
    private McpAsyncServer getOrCreateSharedServer(final String normalizedPath) {
        return sharedServerMap.computeIfAbsent(normalizedPath, path -> {
            LOG.info("Creating shared MCP server for path: {}", path);

            // Get or create composite transport provider
            CompositeTransportProvider compositeTransport = getOrCreateCompositeTransport(path);

            // Configure server capabilities
            var capabilities = McpSchema.ServerCapabilities.builder()
                    .tools(true)
                    .logging()
                    .build();

            // Create shared server with composite transport
            McpAsyncServer server = McpServer
                    .async(compositeTransport)
                    .serverInfo("MCP Shenyu Server (Multi-Protocol)", "1.0.0")
                    .capabilities(capabilities)
                    .tools(Lists.newArrayList())
                    .build();

            LOG.info("Created shared MCP server for path: {} with multi-protocol support", path);
            return server;
        });
    }

    /**
     * Creates SSE transport provider.
     */
    private ShenyuSseServerTransportProvider createSseTransport(final String normalizedPath, final String messageEndPoint) {
        String messageEndpoint = joinPath(normalizedPath, messageEndPoint);
        ShenyuSseServerTransportProvider transportProvider = ShenyuSseServerTransportProvider.builder()
                .objectMapper(objectMapper)
                .sseEndpoint(normalizedPath)
                .messageEndpoint(messageEndpoint)
                .sessionPolicy(sessionPolicy)
                .build();

        // Register routes
        registerRoutes(normalizedPath, messageEndpoint, transportProvider::handleSseConnection, transportProvider::handleMessage);

        LOG.debug("Created SSE transport for path: {}", normalizedPath);
        return transportProvider;
    }

    /**
     * Creates Streamable HTTP transport provider.
     */
    private ShenyuStreamableHttpServerTransportProvider createStreamableHttpTransport(final String normalizedPath, final String originalUri) {
        ShenyuStreamableHttpServerTransportProvider transportProvider = ShenyuStreamableHttpServerTransportProvider.builder()
                .objectMapper(objectMapper)
                .endpoint(originalUri)
                .allowedHeaders(corsAllowedHeaders)
                .originPolicy(originPolicy)
                .sessionPolicy(sessionPolicy)
                .build();

        // Register routes for original URI
        registerRoutes(originalUri, null, transportProvider::handleUnifiedEndpoint, null);

        LOG.debug("Created Streamable HTTP transport for original URI: {} (normalized: {})", originalUri, normalizedPath);
        return transportProvider;
    }

    /**
     * Register routes for transport providers.
     *
     * @param primaryPath the primary path
     * @param secondaryPath the secondary path (can be null)
     * @param primaryHandler the primary handler
     * @param secondaryHandler the secondary handler (can be null)
     */
    private void registerRoutes(final String primaryPath, final String secondaryPath, 
                               final HandlerFunction<?> primaryHandler, final HandlerFunction<?> secondaryHandler) {
        String normalizedPrimaryPath = normalizeRoutePath(primaryPath);
        routeMap.put(normalizedPrimaryPath, primaryHandler);
        routeMap.put(normalizedPrimaryPath + "/**", primaryHandler);
        
        if (Objects.nonNull(secondaryPath) && Objects.nonNull(secondaryHandler)) {
            String normalizedSecondaryPath = normalizeRoutePath(secondaryPath);
            routeMap.put(normalizedSecondaryPath, secondaryHandler);
            routeMap.put(normalizedSecondaryPath + "/**", secondaryHandler);
        }
    }

    /**
     * Check if a McpServer exists for the given URI.
     *
     * @param uri The URI to check
     * @return true if a McpServer exists, false otherwise
     */
    public boolean hasMcpServer(final String uri) {
        String normalizedPath = processPath(uri);
        return sharedServerMap.containsKey(normalizedPath);
    }

    /**
     * Check if a McpServer can route requests for the given URI.
     *
     * @param uri The URI to check
     * @return true if the URI is routable, false otherwise
     */
    public boolean canRoute(final String uri) {
        // First try exact match for performance
        if (routeMap.containsKey(uri)) {
            return true;
        }

        // Then try pattern matching for each registered pattern
        for (String pattern : routeMap.keySet()) {
            if (pathMatcher.match(pattern, uri)) {
                LOG.debug("URI '{}' matches pattern '{}'", uri, pattern);
                return true;
            }
        }

        return false;
    }

    /**
     * Remove a MCP server and all its associated transports.
     *
     * @param uri The URI to remove the server for
     */
    public synchronized void removeMcpServer(final String uri) {
        String normalizedPath = processPath(uri);
        LOG.info("Removing MCP server for URI: {} (normalized: {})", uri, normalizedPath);

        // Close composite transport gracefully
        CompositeTransportProvider compositeTransport = compositeTransportMap.remove(normalizedPath);
        if (Objects.nonNull(compositeTransport)) {
            compositeTransport.closeGracefully()
                    .doOnSuccess(aVoid -> LOG.info("Successfully closed composite transport for path: {}", normalizedPath))
                    .doOnError(e -> LOG.error("Error closing composite transport for path: {}", normalizedPath, e))
                    .subscribe();
        }

        // Remove server
        sharedServerMap.remove(normalizedPath);

        // Clean up routes
        routeMap.entrySet().removeIf(entry -> entry.getKey().startsWith(Objects.requireNonNull(normalizedPath)) || entry.getKey().startsWith(uri));

        LOG.info("Removed MCP server for path: {}", normalizedPath);
    }

    /** Stop the manager and immediately close the transports it still owns. */
    @Override
    public synchronized void close() {
        closed = true;
        compositeTransportMap.values().forEach(composite -> {
            if (Objects.nonNull(composite.getSseTransport())) {
                composite.getSseTransport().close();
            }
            if (Objects.nonNull(composite.getStreamableHttpTransport())) {
                composite.getStreamableHttpTransport().close();
            }
        });
        compositeTransportMap.clear();
        sharedServerMap.clear();
        routeMap.clear();
    }

    /**
     * Adds a tool to the shared server instance, automatically available across all protocols.
     *
     * @param serverPath      the server path
     * @param name            the tool name
     * @param description     the tool description
     * @param requestTemplate the request template
     * @param inputSchema     the input schema
     */
    public synchronized void addTool(final String serverPath, final String name, final String description,
                        final String requestTemplate, final String inputSchema) {
        String normalizedPath = processPath(serverPath);

        // Do not replace a tool whose removal failed.
        removeTool(serverPath, name);

        ToolDefinition shenyuToolDefinition = ShenyuToolDefinition.builder()
                .name(name)
                .description(description)
                .requestConfig(requestTemplate)
                .inputSchema(inputSchema)
                .build();

        LOG.debug("Adding tool to shared server - name: {}, description: {}, path: {}", name, description, normalizedPath);

        ShenyuToolCallback shenyuToolCallback = new ShenyuToolCallback(shenyuToolDefinition);

        // Add tool to shared server (automatically available across all protocols)
        McpAsyncServer sharedServer = sharedServerMap.get(normalizedPath);
        if (Objects.nonNull(sharedServer)) {
            try {
                // Bound the wait for the shared MCP server.
                sharedServer.addTool(toolSpecification(shenyuToolCallback))
                        .timeout(TOOL_OPERATION_TIMEOUT)
                        .doOnSuccess(v -> LOG.debug("Successfully added tool '{}' to server for path: {}", name, normalizedPath))
                        .doOnError(e -> LOG.error("Failed to add tool '{}' to server for path: {}: {}", name, normalizedPath, e.getMessage()))
                        .block();

                Set<String> protocols = getSupportedProtocols(normalizedPath);
                LOG.info("Added tool '{}' to shared server for path: {} (available across protocols: {})",
                        name, normalizedPath, protocols);
            } catch (Exception e) {
                LOG.error("Failed to add tool '{}' to shared server for path: {}:", name, normalizedPath, e);
                // Don't throw exception to prevent affecting other tools
            }
        } else {
            LOG.warn("No shared server found for path: {}", normalizedPath);
        }
    }

    private static AsyncToolSpecification toolSpecification(final ShenyuToolCallback callback) {
        ToolDefinition definition = callback.getToolDefinition();
        McpSchema.Tool tool = McpSchema.Tool.builder()
                .name(definition.name())
                .description(definition.description())
                .inputSchema(JsonParser.fromJson(definition.inputSchema(), McpSchema.JsonSchema.class))
                .build();
        return new AsyncToolSpecification(tool, (exchange, request) -> Mono.fromCallable(() -> {
            try {
                ToolContext context = new ToolContext(Map.of("exchange", new McpSyncServerExchange(exchange)));
                String result = callback.call(JsonParser.toJson(request.arguments()), context);
                return McpSchema.CallToolResult.builder().addTextContent(result).isError(false).build();
            } catch (Exception e) {
                LOG.error("Failed to execute MCP tool {}", definition.name(), e);
                return McpSchema.CallToolResult.builder().addTextContent("Tool execution failed").isError(true).build();
            }
        }).subscribeOn(Schedulers.boundedElastic()));
    }

    /**
     * Removes a tool from the shared server instance.
     * A missing tool is already removed. Other failures propagate to the configuration callback.
     *
     * @param serverPath the server path
     * @param name       the tool name
     */
    public void removeTool(final String serverPath, final String name) {
        String normalizedPath = processPath(serverPath);
        LOG.debug("Removing tool from shared server - name: {}, path: {}", name, normalizedPath);

        McpAsyncServer sharedServer = sharedServerMap.get(normalizedPath);
        if (Objects.nonNull(sharedServer)) {
            try {
                sharedServer.removeTool(name).timeout(TOOL_OPERATION_TIMEOUT).block();

                Set<String> protocols = getSupportedProtocols(normalizedPath);
                LOG.info("Removed tool '{}' from shared server for path: {} (removed from protocols: {})",
                        name, normalizedPath, protocols);
            } catch (RuntimeException e) {
                if (isToolNotFoundError(e)) {
                    LOG.debug("Tool '{}' not found on shared server for path: {} (skip removal)",
                            name, normalizedPath);
                    return;
                }
                LOG.error("Failed to remove tool '{}' from shared server for path: {}", name, normalizedPath, e);
                throw e;
            }
        } else {
            LOG.warn("No shared server found for path: {}", normalizedPath);
        }
    }

    private boolean isToolNotFoundError(final Throwable error) {
        Throwable current = error;
        while (Objects.nonNull(current)) {
            String message = current.getMessage();
            if (Objects.nonNull(message) && message.contains("Tool with name") && message.contains("not found")) {
                return true;
            }
            current = current.getCause();
        }
        return false;
    }

    /**
     * Get supported protocols for a server path.
     *
     * @param serverPath The server path
     * @return Set of supported protocols
     */
    public Set<String> getSupportedProtocols(final String serverPath) {
        String normalizedPath = processPath(serverPath);
        CompositeTransportProvider compositeTransport = compositeTransportMap.get(normalizedPath);
        return Objects.nonNull(compositeTransport) ? compositeTransport.getSupportedProtocols() : new HashSet<>();
    }

    /**
     * Normalize the server path by removing protocol-specific suffixes.
     *
     * @param path The original path
     * @return The normalized path for shared server usage
     */
    private String normalizeServerPath(final String path) {
        if (Objects.isNull(path)) {
            return null;
        }

        String normalizedPath = path.trim();
        if (normalizedPath.isEmpty()) {
            return "/";
        }

        try {
            URI uri = URI.create(normalizedPath);
            if (Objects.nonNull(uri.getScheme())) {
                normalizedPath = uri.getRawPath();
            }
        } catch (IllegalArgumentException ignored) {
            // Keep original input when it's not a full URI.
        }

        if (Objects.isNull(normalizedPath) || normalizedPath.isEmpty()) {
            normalizedPath = "/";
        }
        if (!normalizedPath.startsWith("/")) {
            normalizedPath = "/" + normalizedPath;
        }
        int queryStart = normalizedPath.indexOf('?');
        if (queryStart >= 0) {
            normalizedPath = normalizedPath.substring(0, queryStart);
        }
        int fragmentStart = normalizedPath.indexOf('#');
        if (fragmentStart >= 0) {
            normalizedPath = normalizedPath.substring(0, fragmentStart);
        }

        normalizedPath = normalizedPath.replaceAll("/{2,}", "/");
        if (normalizedPath.endsWith("/**")) {
            normalizedPath = normalizedPath.substring(0, normalizedPath.length() - "/**".length());
        }
        normalizedPath = removeSuffix(normalizedPath, "/message");
        normalizedPath = removeSuffix(normalizedPath, "/sse");
        normalizedPath = removeSuffix(normalizedPath, "/streamablehttp");

        if (normalizedPath.length() > 1 && normalizedPath.endsWith("/")) {
            normalizedPath = normalizedPath.substring(0, normalizedPath.length() - 1);
        }
        if (normalizedPath.isEmpty()) {
            return "/";
        }
        return normalizedPath;
    }

    private String normalizeRoutePath(final String path) {
        String routePath = Objects.isNull(path) ? "/" : path;
        routePath = routePath.trim();
        if (routePath.isEmpty()) {
            return "/";
        }

        try {
            URI uri = URI.create(routePath);
            if (Objects.nonNull(uri.getScheme())) {
                routePath = uri.getRawPath();
            }
        } catch (IllegalArgumentException ignored) {
            // Keep original input when it's not a full URI.
        }

        if (Objects.isNull(routePath) || routePath.isEmpty()) {
            routePath = "/";
        }
        if (!routePath.startsWith("/")) {
            routePath = "/" + routePath;
        }

        int queryStart = routePath.indexOf('?');
        if (queryStart >= 0) {
            routePath = routePath.substring(0, queryStart);
        }
        int fragmentStart = routePath.indexOf('#');
        if (fragmentStart >= 0) {
            routePath = routePath.substring(0, fragmentStart);
        }
        routePath = routePath.replaceAll("/{2,}", "/");
        if (routePath.length() > 1 && routePath.endsWith("/")) {
            routePath = routePath.substring(0, routePath.length() - 1);
        }
        if (routePath.isEmpty()) {
            return "/";
        }
        return routePath;
    }

    private String joinPath(final String basePath, final String subPath) {
        String safeBase = normalizeRoutePath(basePath);
        if (Objects.isNull(subPath) || subPath.trim().isEmpty()) {
            return safeBase;
        }
        String safeSub = subPath.trim();
        if (safeBase.endsWith("/") && safeSub.startsWith("/")) {
            return safeBase + safeSub.substring(1);
        }
        if (!safeBase.endsWith("/") && !safeSub.startsWith("/")) {
            return safeBase + "/" + safeSub;
        }
        return safeBase + safeSub;
    }

    private String removeSuffix(final String value, final String suffix) {
        if (Objects.isNull(value) || Objects.isNull(suffix) || suffix.isEmpty()) {
            return value;
        }
        if (value.endsWith(suffix)) {
            String result = value.substring(0, value.length() - suffix.length());
            return result.isEmpty() ? "/" : result;
        }
        return value;
    }

    /**
     * Composite transport provider that delegates to multiple transport implementations.
     * Enhanced with protocol-aware session management and improved error handling.
     * Provides unified access to different transport protocols.
     */
    private static class CompositeTransportProvider implements io.modelcontextprotocol.spec.McpServerTransportProvider {

        private final Map<String, Object> transports = new ConcurrentHashMap<>();

        private volatile McpServerSession.Factory sessionFactory;

        // Track active sessions per protocol for isolation
        private final Map<String, Set<String>> protocolSessions = new ConcurrentHashMap<>();

        public void addTransport(final String protocol, final Object transportProvider) {
            transports.put(protocol, transportProvider);
            protocolSessions.put(protocol, Collections.synchronizedSet(new HashSet<>()));

            // Set session factory on the new transport if available
            if (Objects.nonNull(sessionFactory) && transportProvider instanceof io.modelcontextprotocol.spec.McpServerTransportProvider) {
                ((io.modelcontextprotocol.spec.McpServerTransportProvider) transportProvider).setSessionFactory(sessionFactory);
            }

            LOG.debug("Added transport '{}' to composite provider", protocol);
        }

        /**
         * Gets the SSE transport provider.
         *
         * @return the SSE transport provider, or null if not available
         */
        public ShenyuSseServerTransportProvider getSseTransport() {
            Object transport = transports.get(SSE_PROTOCOL);
            return transport instanceof ShenyuSseServerTransportProvider 
                ? (ShenyuSseServerTransportProvider) transport : null;
        }

        /**
         * Gets the Streamable HTTP transport provider.
         *
         * @return the Streamable HTTP transport provider, or null if not available
         */
        public ShenyuStreamableHttpServerTransportProvider getStreamableHttpTransport() {
            Object transport = transports.get(STREAMABLE_HTTP_PROTOCOL);
            return transport instanceof ShenyuStreamableHttpServerTransportProvider 
                ? (ShenyuStreamableHttpServerTransportProvider) transport : null;
        }

        /**
         * Gets a transport provider by protocol name.
         *
         * @param protocol the protocol name
         * @return the transport provider, or null if not found
         */
        public Object getTransport(final String protocol) {
            return transports.get(protocol);
        }

        /**
         * Checks if a specific protocol is supported.
         *
         * @param protocol the protocol name
         * @return true if the protocol is supported, false otherwise
         */
        public boolean hasProtocol(final String protocol) {
            return transports.containsKey(protocol);
        }

        /**
         * Gets all supported protocols.
         *
         * @return a set of supported protocol names
         */
        public Set<String> getSupportedProtocols() {
            return new HashSet<>(transports.keySet());
        }

        @Override
        public void setSessionFactory(final McpServerSession.Factory sessionFactory) {
            this.sessionFactory = sessionFactory;
            // Set session factory on all existing transports atomically
            synchronized (transports) {
                for (Object transport : transports.values()) {
                    if (transport instanceof io.modelcontextprotocol.spec.McpServerTransportProvider) {
                        try {
                            ((io.modelcontextprotocol.spec.McpServerTransportProvider) transport).setSessionFactory(sessionFactory);
                        } catch (Exception e) {
                            LOG.error("Failed to set session factory on transport: {}", transport.getClass().getSimpleName(), e);
                        }
                    }
                }
            }
            LOG.debug("Session factory set on composite transport with {} transports", transports.size());
        }

        @Override
        public reactor.core.publisher.Mono<Void> notifyClients(final String method, final Object params) {
            if (transports.isEmpty()) {
                LOG.debug("No transports available for client notification");
                return reactor.core.publisher.Mono.empty();
            }

            LOG.debug("Broadcasting notification '{}' to {} transports", method, transports.size());

            return reactor.core.publisher.Flux.fromIterable(transports.entrySet())
                    .flatMap(entry -> {
                        String protocol = entry.getKey();
                        Object transport = entry.getValue();

                        if (transport instanceof io.modelcontextprotocol.spec.McpServerTransportProvider) {
                            return ((io.modelcontextprotocol.spec.McpServerTransportProvider) transport)
                                    .notifyClients(method, params)
                                    .doOnSuccess(aVoid -> LOG.debug("Successfully notified {} clients", protocol))
                                    .doOnError(e -> LOG.warn("Failed to notify {} clients: {}", protocol, e.getMessage()))
                                    // Continue with other transports even if one fails
                                    .onErrorComplete();
                        } else {
                            LOG.warn("Transport '{}' does not implement McpServerTransportProvider", protocol);
                            return reactor.core.publisher.Mono.empty();
                        }
                    })
                    .then()
                    .doOnSuccess(aVoid -> LOG.debug("Client notification broadcast completed"));
        }

        @Override
        public reactor.core.publisher.Mono<Void> closeGracefully() {
            if (transports.isEmpty()) {
                return reactor.core.publisher.Mono.empty();
            }

            LOG.info("Initiating graceful shutdown of {} transports", transports.size());

            return reactor.core.publisher.Flux.fromIterable(transports.entrySet())
                    .flatMap(entry -> {
                        String protocol = entry.getKey();
                        Object transport = entry.getValue();

                        if (transport instanceof io.modelcontextprotocol.spec.McpServerTransportProvider) {
                            return ((io.modelcontextprotocol.spec.McpServerTransportProvider) transport)
                                    .closeGracefully()
                                    .doOnSuccess(aVoid -> LOG.info("Successfully closed {} transport", protocol))
                                    .doOnError(e -> LOG.error("Error closing {} transport: {}", protocol, e.getMessage()))
                                    // Don't fail entire shutdown if one transport fails
                                    .onErrorComplete();
                        } else {
                            LOG.warn("Transport '{}' does not implement graceful shutdown", protocol);
                            return reactor.core.publisher.Mono.empty();
                        }
                    })
                    .then()
                    .doOnSuccess(aVoid -> {
                        // Clear all tracking data after successful shutdown
                        transports.clear();
                        protocolSessions.clear();
                        LOG.info("Graceful shutdown completed - all transports and sessions cleared");
                    });
        }
    }

}
