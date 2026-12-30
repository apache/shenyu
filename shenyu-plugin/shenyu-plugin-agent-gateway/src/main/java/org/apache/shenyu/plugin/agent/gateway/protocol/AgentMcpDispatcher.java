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

package org.apache.shenyu.plugin.agent.gateway.protocol;

import com.fasterxml.jackson.core.JsonProcessingException;
import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ArrayNode;
import com.fasterxml.jackson.databind.node.ObjectNode;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.apache.shenyu.common.dto.AgentGatewayHttpToolConfig;
import org.apache.shenyu.common.governance.AgentGovernanceDecision;
import org.apache.shenyu.plugin.agent.gateway.delegation.AgentIdentityDelegationException;
import org.apache.shenyu.plugin.agent.gateway.prompt.AgentPromptRegistry;
import org.apache.shenyu.plugin.agent.gateway.governance.AgentMcpQuotaException;
import org.apache.shenyu.plugin.agent.gateway.governance.AgentMcpQuotaGovernor;
import org.apache.shenyu.plugin.agent.gateway.remote.RemoteSessionExpiredException;
import org.apache.shenyu.plugin.agent.gateway.resource.AgentResourceRegistry;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentHttpToolProvider;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentToolArgumentException;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentToolCapabilityException;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentToolDefinition;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentToolExecutionException;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentToolInvocation;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentToolRegistry;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentToolProvider;
import org.springframework.http.HttpStatus;
import reactor.core.publisher.Mono;

import java.util.List;
import java.util.Map;
import java.net.http.HttpTimeoutException;
import java.util.concurrent.TimeoutException;
import java.util.Objects;
import java.util.function.Supplier;

/**
 * Request-local discover/list/call dispatch, without HTTP or security-source adaptation.
 */
public final class AgentMcpDispatcher {

    private static final int DELEGATION_FAILURE_CODE = -32026;

    private static final String TOOLS_CALL_METHOD = "tools/call";

    private static final String ARGUMENTS_FIELD = "arguments";

    private static final int QUOTA_FAILURE_CODE = -32027;

    private static final int PROGRESS_STREAM_FAILURE_CODE = -32028;

    private final AgentToolRegistry registry;

    private final AgentMcpRemoteCatalog remoteCatalog;

    private final AgentMcpResourceAdmission admission;

    private final AgentMcpQuotaGovernor quotaGovernor;

    private final AgentMcpResourceDispatcher resources;

    private final AgentResourceRegistry resourceRegistry;

    private final AgentPromptRegistry promptRegistry;

    private final AgentMcpPromptDispatcher prompts;

    private final String serverName;

    private final String serverVersion;

    private final ObjectMapper mapper = new ObjectMapper().enable(DeserializationFeature.USE_BIG_DECIMAL_FOR_FLOATS);

    public AgentMcpDispatcher(final AgentToolRegistry registry, final String serverName, final String serverVersion) {
        this(registry, serverName, serverVersion, null);
    }

    public AgentMcpDispatcher(final AgentToolRegistry registry, final String serverName, final String serverVersion, final AgentMcpRemoteCatalog remoteCatalog) {
        this(registry, serverName, serverVersion, remoteCatalog, AgentMcpResourceAdmission.NOOP);
    }

    /**
     * Managed dispatcher with bounded remote resource admission.
     * @param registry trusted local tool registry
     * @param serverName server name
     * @param serverVersion server version
     * @param remoteCatalog optional remote catalog
     * @param admission remote admission policy
     */
    public AgentMcpDispatcher(final AgentToolRegistry registry, final String serverName, final String serverVersion,
                              final AgentMcpRemoteCatalog remoteCatalog, final AgentMcpResourceAdmission admission) {
        this(registry, serverName, serverVersion, remoteCatalog, new AgentResourceRegistry(List.of()), admission);
    }

    /**
     * Managed dispatcher with local resources.
     * @param registry trusted local tool registry
     * @param serverName server name
     * @param serverVersion server version
     * @param remoteCatalog optional remote catalog
     * @param resourceRegistry explicitly registered local resources
     */
    public AgentMcpDispatcher(final AgentToolRegistry registry, final String serverName, final String serverVersion, final AgentMcpRemoteCatalog remoteCatalog,
                              final AgentResourceRegistry resourceRegistry) {
        this(registry, serverName, serverVersion, remoteCatalog, resourceRegistry, AgentMcpResourceAdmission.NOOP);
    }

    /**
     * Managed dispatcher with local resources and bounded remote resource admission.
     * @param registry trusted local tool registry
     * @param serverName server name
     * @param serverVersion server version
     * @param remoteCatalog optional remote catalog
     * @param resourceRegistry explicitly registered local resources
     * @param admission remote admission policy
     */
    public AgentMcpDispatcher(final AgentToolRegistry registry, final String serverName, final String serverVersion,
                              final AgentMcpRemoteCatalog remoteCatalog, final AgentResourceRegistry resourceRegistry,
                              final AgentMcpResourceAdmission admission) {
        this(registry, serverName, serverVersion, remoteCatalog, resourceRegistry, admission,
                new AgentPromptRegistry(List.of()));
    }

    /**
     * Compose independent tool, resource and prompt registries on the shared admission lifecycle.
     * @param registry explicitly registered tools
     * @param serverName gateway identity
     * @param serverVersion gateway version
     * @param remoteCatalog optional managed directory
     * @param resourceRegistry explicitly registered resources
     * @param admission shared bounded admission
     * @param promptRegistry explicitly registered prompts
     */
    public AgentMcpDispatcher(final AgentToolRegistry registry, final String serverName, final String serverVersion,
                              final AgentMcpRemoteCatalog remoteCatalog, final AgentResourceRegistry resourceRegistry,
                              final AgentMcpResourceAdmission admission, final AgentPromptRegistry promptRegistry) {
        this(registry, serverName, serverVersion, remoteCatalog, resourceRegistry, admission, promptRegistry, null);
    }

    /**
     * Managed dispatcher with distributed MCP business quotas and no local prompts.
     * @param registry trusted local tool registry
     * @param serverName server name
     * @param serverVersion server version
     * @param remoteCatalog optional remote catalog
     * @param resourceRegistry explicitly registered local resources
     * @param admission remote admission policy
     * @param quotaGovernor optional distributed business quota governor
     */
    public AgentMcpDispatcher(final AgentToolRegistry registry, final String serverName, final String serverVersion,
                              final AgentMcpRemoteCatalog remoteCatalog, final AgentResourceRegistry resourceRegistry,
                              final AgentMcpResourceAdmission admission, final AgentMcpQuotaGovernor quotaGovernor) {
        this(registry, serverName, serverVersion, remoteCatalog, resourceRegistry, admission, new AgentPromptRegistry(List.of()), quotaGovernor);
    }

    /**
     * Managed dispatcher with resource admission, prompts and optional quotas.
     * @param registry trusted local tool registry
     * @param serverName server name
     * @param serverVersion server version
     * @param remoteCatalog optional remote catalog
     * @param resourceRegistry explicitly registered local resources
     * @param admission remote admission policy
     * @param promptRegistry explicitly registered prompts
     * @param quotaGovernor optional distributed business quota governor
     */
    public AgentMcpDispatcher(final AgentToolRegistry registry, final String serverName, final String serverVersion,
                              final AgentMcpRemoteCatalog remoteCatalog, final AgentResourceRegistry resourceRegistry,
                              final AgentMcpResourceAdmission admission, final AgentPromptRegistry promptRegistry,
                              final AgentMcpQuotaGovernor quotaGovernor) {
        this.registry = Objects.requireNonNull(registry, "registry");
        this.remoteCatalog = remoteCatalog;
        this.resourceRegistry = Objects.requireNonNull(resourceRegistry, "resourceRegistry");
        this.promptRegistry = Objects.requireNonNull(promptRegistry, "promptRegistry");
        prompts = new AgentMcpPromptDispatcher(promptRegistry);
        this.resources = new AgentMcpResourceDispatcher(resourceRegistry);
        this.admission = Objects.requireNonNull(admission, "admission");
        this.quotaGovernor = quotaGovernor;
        if (Objects.requireNonNull(serverName, "serverName").isBlank() || Objects.requireNonNull(serverVersion, "serverVersion").isBlank()) {
            throw new IllegalArgumentException("Server identity must not be blank");
        }
        this.serverName = serverName;
        this.serverVersion = serverVersion;
    }

    /**
     * Dispatch lazily with fresh trusted context for each subscription, without retry.
     * The factory must obtain identity and grants from server-side security, not request metadata.
     *
     * @param request a parsed, validated request
     * @param contextFactory request-local trusted context factory
     * @return one JSON-RPC response or a typed protocol failure, linked to provider cancellation
     */
    public Mono<ObjectNode> dispatch(final AgentMcpRequest request, final Supplier<AgentMcpExecutionContext> contextFactory) {
        Objects.requireNonNull(request, "request");
        Objects.requireNonNull(contextFactory, "contextFactory");
        return Mono.defer(() -> {
            AgentMcpExecutionContext context = Objects.requireNonNull(contextFactory.get(), "execution context");
            if (!context.getHttpTools().getTools().isEmpty()) {
                // The rule-local HTTP tools are bound through a nested dispatcher; the local
                // resource registrations are request independent and must be carried over, the
                // nested execution context still grants the same resources, so an empty
                // registry would reject every configured local resource.
                AgentToolRegistry captured = registry.withProviders(context.getHttpTools().getTools().values().stream()
                        .map(tool -> (AgentToolProvider) new AgentHttpToolProvider(tool, context.getHttpInvoker())).toList());
                AgentMcpExecutionContext bound = new AgentMcpExecutionContext(context.getRequestId(), context.getSubject(), context.getRuleId(),
                        context.getConfigurationVersion(), context.getRuleTools(), context.getAllowedTools(), context.getDeadline(), context.getResultFilters(),
                        context.getRuleResources(), context.getAllowedResources(), AgentGatewayHttpToolConfig.empty(), null,
                        context.getTenant().orElse(null), context::notifyAttempt).withPromptPermissions(context.getRulePrompts(), context.getAllowedPrompts());
                return new AgentMcpDispatcher(captured, serverName, serverVersion, remoteCatalog,
                        resourceRegistry, Objects.isNull(remoteCatalog) ? admission : remoteCatalog.admission(), promptRegistry, quotaGovernor)
                        .dispatch(request, () -> bound);
            }
            if (Objects.nonNull(remoteCatalog)) {
                return remoteCatalog.withSnapshot(snapshot -> routeWithRemote(request, context, snapshot))
                        .contextWrite(reactorContext -> reactorContext.put(AgentMcpExecutionContext.class, context));
            }
            if (!registry.listDefinitions(context.getRuleTools()).keySet().containsAll(context.getRuleTools())) {
                return Mono.error(failure(request, 500, -32603, "Configured tool is not registered"));
            }
            resources.validate(context, null);
            if (request.getMethod().startsWith("prompts/")) {
                return prompt(request, context, null).contextWrite(reactorContext -> reactorContext.put(AgentMcpExecutionContext.class, context));
            }
            if (request.getMethod().startsWith("resources/")) {
                return resource(request, context, null).contextWrite(reactorContext -> reactorContext.put(AgentMcpExecutionContext.class, context));
            }
            return route(request, context).contextWrite(reactorContext -> reactorContext.put(AgentMcpExecutionContext.class, context));
        }).onErrorMap(error -> {
            if (error instanceof AgentMcpProgress.UnsupportedProfileException) {
                return failure(request, HttpStatus.BAD_REQUEST.value(), AgentMcpProgress.INVALID_PARAMS, "Progress requires a native remote tool");
            }
            if (error instanceof AgentIdentityDelegationException delegation) {
                return delegationFailure(request, delegation);
            }
            if (error instanceof AgentHttpToolProvider.DeadlineExceededException) {
                return AgentMcpProtocolException.httpToolDeadline(request.getId());
            }
            if (error instanceof TimeoutException || error instanceof AgentMcpProtocolException) {
                return error;
            }
            if (error instanceof HttpTimeoutException) {
                return timeout("Upstream request timed out", error);
            }
            if (hasCause(error, AgentMcpProgress.UpstreamStreamException.class)) {
                return progressStreamFailure(request, error);
            }
            if (hasCause(error, RemoteSessionExpiredException.class)) {
                return remoteSessionFailure(request, error);
            }
            if (error instanceof AgentMcpRemoteCatalog.CatalogUnavailableException) {
                AgentMcpProtocolException failure = failure(request, AgentMcpRemoteCatalog.CatalogUnavailableException.HTTP_STATUS,
                        AgentMcpRemoteCatalog.CatalogUnavailableException.RPC_CODE, AgentMcpRemoteCatalog.CatalogUnavailableException.MESSAGE);
                failure.initCause(error);
                return failure;
            }
            if (error instanceof AgentResourceAdmission.AgentAdmissionException) {
                AgentResourceAdmission.AgentAdmissionException rejected = (AgentResourceAdmission.AgentAdmissionException) error;
                AgentMcpProtocolException failure = failure(request, rejected.isTimeout() ? 504 : 429, -32026,
                        rejected.isTimeout() ? "Gateway admission deadline exceeded" : "Gateway resource limit exceeded");
                failure.initCause(error);
                return failure;
            }
            if (error instanceof AgentMcpQuotaException rejected) {
                return quotaFailure(request, rejected);
            }
            AgentMcpProtocolException failure = failure(request, 500, -32603, "Internal error");
            failure.initCause(error);
            return failure;
        });
    }

    private AgentMcpProtocolException progressStreamFailure(final AgentMcpRequest request, final Throwable error) {
        AgentMcpProtocolException failure = failure(request, HttpStatus.BAD_GATEWAY.value(), PROGRESS_STREAM_FAILURE_CODE,
                AgentMcpProgress.UpstreamStreamException.MESSAGE);
        failure.initCause(error);
        return failure;
    }

    private AgentMcpProtocolException remoteSessionFailure(final AgentMcpRequest request, final Throwable error) {
        AgentMcpProtocolException expired = TOOLS_CALL_METHOD.equals(request.getMethod())
                ? failure(request, RemoteSessionExpiredException.HTTP_STATUS, RemoteSessionExpiredException.RPC_CODE, RemoteSessionExpiredException.MESSAGE)
                : failure(request, AgentMcpRemoteCatalog.CatalogUnavailableException.HTTP_STATUS,
                        AgentMcpRemoteCatalog.CatalogUnavailableException.RPC_CODE, AgentMcpRemoteCatalog.CatalogUnavailableException.MESSAGE);
        expired.initCause(error);
        return expired;
    }

    private AgentMcpProtocolException quotaFailure(final AgentMcpRequest request, final AgentMcpQuotaException rejected) {
        boolean unavailable = rejected.getDecision().getReason() == AgentGovernanceDecision.Reason.POLICY_ERROR;
        boolean missingIdentity = rejected.getDecision().getReason() == AgentGovernanceDecision.Reason.AUTHENTICATION_REJECTED;
        AgentMcpProtocolException failure = failure(request,
                unavailable ? HttpStatus.SERVICE_UNAVAILABLE.value() : missingIdentity ? HttpStatus.FORBIDDEN.value() : HttpStatus.TOO_MANY_REQUESTS.value(), QUOTA_FAILURE_CODE,
                unavailable ? "MCP quota policy is unavailable"
                        : missingIdentity ? "MCP quota requires tenant and subject identity"
                        : rejected.getDecision().getReason() == AgentGovernanceDecision.Reason.MCP_CONCURRENCY_LIMIT
                        ? "MCP concurrency quota exceeded" : "MCP invocation quota exceeded");
        failure.initCause(rejected);
        return failure;
    }

    private static TimeoutException timeout(final String message, final Throwable cause) {
        TimeoutException timeout = new TimeoutException(message);
        timeout.initCause(cause);
        return timeout;
    }

    private static boolean hasCause(final Throwable error, final Class<? extends Throwable> type) {
        Throwable current = error;
        while (Objects.nonNull(current)) {
            if (type.isInstance(current)) {
                return true;
            }
            current = current.getCause() == current ? null : current.getCause();
        }
        return false;
    }

    private Mono<ObjectNode> routeWithRemote(final AgentMcpRequest request, final AgentMcpExecutionContext context,
                                           final AgentMcpRemoteCatalog.Snapshot snapshot) {
        Map<String, ObjectNode> definitions = snapshot.definitions();
        resources.validate(context, snapshot);
        if (request.getMethod().startsWith("prompts/")) {
            return prompt(request, context, snapshot);
        }
        for (String name : definitions.keySet()) {
            if (registry.isRegistered(name)) {
                return Mono.error(failure(request, 500, -32603, "Tool namespace collision"));
            }
        }
        for (String name : context.getRuleTools()) {
            if (!registry.isRegistered(name) && !definitions.containsKey(name)) {
                return Mono.error(failure(request, 500, -32603, "Configured tool is not registered"));
            }
        }
        if (request.getMethod().startsWith("resources/")) {
            return resource(request, context, snapshot);
        }
        if ("tools/list".equals(request.getMethod())) {
            if (request.getParams().has("cursor")) {
                return Mono.error(failure(request, 400, -32602, "Cursor is not supported by this unpaginated tool list"));
            }
            ObjectNode result = complete();
            cacheMetadata(result);
            ArrayNode tools = result.putArray("tools");
            registry.listDefinitions(context.getAllowedTools()).forEach((name, definition) -> {
                ObjectNode tool = tools.addObject().put("name", name).put("description", definition.getDescription());
                tool.set("inputSchema", toTree(definition.getInputSchema()));
            });
            definitions.forEach((name, definition) -> {
                if (context.getAllowedTools().contains(name)) {
                    tools.add(definition.deepCopy());
                }
            });
            return Mono.just(response(request, result));
        }
        if (TOOLS_CALL_METHOD.equals(request.getMethod())) {
            String name = request.getParams().path("name").textValue();
            if (!context.getAllowedTools().contains(name)) {
                return Mono.error(failure(request, 403, -32602, "Tool is not available"));
            }
            if (definitions.containsKey(name)) {
                final AgentMcpResultFilter filter = prepareResultFilter(request, context, name, definitions.get(name).get("outputSchema"));
                ObjectNode params = request.getParams();
                JsonObject arguments = params.has(ARGUMENTS_FIELD)
                        ? JsonParser.parseString(params.get(ARGUMENTS_FIELD).toString()).getAsJsonObject() : new JsonObject();
                return Mono.defer(() -> {
                    return admission.withRemote(remoteServer(name), context.getDeadline(),
                            withQuota(context, Mono.fromRunnable(context::notifyAttempt).then(Mono.defer(() -> snapshot.invoke(name, arguments, context)))));
                })
                        .switchIfEmpty(Mono.error(new IllegalStateException("Remote tool completed without a result")))
                        .map(value -> {
                            ObjectNode result = value.deepCopy();
                            result.put("resultType", "complete");
                            return response(request, filterResult(request, filter, result));
                        })
                        .onErrorMap(SecurityException.class, error -> failure(request, 403, -32602, "Tool is not available"));
            }
        }
        return route(request, context);
    }

    private Mono<ObjectNode> route(final AgentMcpRequest request, final AgentMcpExecutionContext context) {
        switch (request.getMethod()) {
            case "server/discover":
                ObjectNode discovery = complete();
                cacheMetadata(discovery);
                discovery.putArray("supportedVersions").add(AgentMcpRequestParser.VERSION);
                ObjectNode capabilities = discovery.putObject("capabilities");
                capabilities.putObject("tools");
                if (!context.getRulePrompts().isEmpty()) {
                    capabilities.putObject("prompts");
                }
                if (!context.getRuleResources().isEmpty()) {
                    capabilities.putObject("resources");
                }
                return Mono.fromSupplier(() -> response(request, discovery.deepCopy()));
            case "tools/list":
                return Mono.fromSupplier(() -> list(request, context));
            case TOOLS_CALL_METHOD:
                return Mono.deferContextual(subscriber -> subscriber.hasKey(AgentMcpProgress.class)
                        ? Mono.error(failure(request, HttpStatus.BAD_REQUEST.value(), AgentMcpProgress.INVALID_PARAMS, "Progress requires a native remote tool")) : call(request, context));
            default:
                return Mono.error(failure(request, 404, -32601, "Method not found"));
        }
    }

    private ObjectNode list(final AgentMcpRequest request, final AgentMcpExecutionContext context) {
        if (request.getParams().has("cursor")) {
            throw failure(request, 400, -32602, "Cursor is not supported by this unpaginated tool list");
        }
        ObjectNode result = complete();
        cacheMetadata(result);
        ArrayNode tools = result.putArray("tools");
        registry.listDefinitions(context.getAllowedTools()).forEach((name, definition) -> {
            ObjectNode tool = tools.addObject().put("name", name).put("description", definition.getDescription());
            tool.set("inputSchema", toTree(definition.getInputSchema()));
        });
        return response(request, result);
    }

    private Mono<ObjectNode> resource(final AgentMcpRequest request, final AgentMcpExecutionContext context, final AgentMcpRemoteCatalog.Snapshot snapshot) {
        return resources.dispatch(request, context, snapshot).map(payload -> {
            ObjectNode result = complete();
            result.setAll(payload);
            if (!"resources/read".equals(request.getMethod())) {
                cacheMetadata(result);
            }
            return response(request, result);
        }).onErrorMap(SecurityException.class, error -> failure(request, 403, -32002, "Resource is not available"));
    }

    private Mono<ObjectNode> prompt(final AgentMcpRequest request, final AgentMcpExecutionContext context, final AgentMcpRemoteCatalog.Snapshot snapshot) {
        return prompts.dispatch(request, context, snapshot, Objects.isNull(remoteCatalog) ? admission : remoteCatalog.admission()).map(payload -> {
            ObjectNode result = payload.deepCopy();
            result.setAll(complete());
            if ("prompts/list".equals(request.getMethod())) {
                cacheMetadata(result);
            }
            return response(request, result);
        });
    }

    private Mono<ObjectNode> call(final AgentMcpRequest request, final AgentMcpExecutionContext context) {
        ObjectNode params = request.getParams();
        String name = params.get("name").textValue();
        AgentToolDefinition definition = registry.listDefinitions(context.getAllowedTools()).get(name);
        if (Objects.isNull(definition)) {
            return Mono.error(failure(request, 403, -32602, "Tool is not available"));
        }
        final AgentMcpResultFilter filter = prepareResultFilter(request, context, name, null);
        JsonObject arguments = params.has(ARGUMENTS_FIELD) ? JsonParser.parseString(params.get(ARGUMENTS_FIELD).toString()).getAsJsonObject() : new JsonObject();
        JsonObject capabilities = request.getClientCapabilities();
        return registry.invoke(name, context.getAllowedTools(),
                () -> new AgentToolInvocation(new AgentToolInvocation(context.getRequestId(), context.getSubject(), arguments,
                        context.getRuleId(), context.getConfigurationVersion(), context.getDeadline(), capabilities), context.getTenant().orElse(null)),
                context::notifyAttempt,
                execution -> admission.withLocal(context.getDeadline(), withQuota(context, execution)))
                .map(value -> {
                    // Active field policies must not introduce an opaque metadata channel.
                    ObjectNode result = filter.isActive() ? mapper.createObjectNode().put("resultType", "complete") : complete();
                    JsonNode content = toTree(value);
                    result.set("structuredContent", content);
                    result.putArray("content").addObject().put("type", "text").put("text", content.toString());
                    result.put("isError", false);
                    return response(request, filterResult(request, filter, result));
                })
                .onErrorResume(AgentToolArgumentException.class, error -> Mono.just(toolFailure(request, "Invalid tool arguments", filter)))
                .onErrorResume(AgentToolExecutionException.class, error -> Mono.just(toolFailure(request, "Tool execution failed", filter)))
                .onErrorMap(AgentToolCapabilityException.class, error -> {
                    ObjectNode data = mapper.createObjectNode();
                    data.set("requiredCapabilities", toTree(error.getRequiredCapabilities()));
                    return new AgentMcpProtocolException(400, -32021, "Missing required client capability", request.getId(), data);
                })
                .onErrorMap(SecurityException.class, error -> failure(request, 403, -32602, "Tool is not available"));
    }

    private AgentMcpProtocolException delegationFailure(final AgentMcpRequest request, final AgentIdentityDelegationException error) {
        if (error.getReason() == AgentIdentityDelegationException.Reason.DEADLINE_EXCEEDED) {
            return AgentMcpProtocolException.httpToolDeadline(request.getId());
        }
        ObjectNode data = mapper.createObjectNode().put("reason", error.getReason().name());
        AgentMcpProtocolException failure = new AgentMcpProtocolException(HttpStatus.FAILED_DEPENDENCY.value(), DELEGATION_FAILURE_CODE,
                "HTTP tool identity delegation failed", request.getId(), data);
        failure.initCause(error);
        return failure;
    }

    private ObjectNode toolFailure(final AgentMcpRequest request, final String message, final AgentMcpResultFilter filter) {
        ObjectNode result = filter.isActive() ? mapper.createObjectNode().put("resultType", "complete") : complete();
        if (filter.isActive()) {
            result.putObject("structuredContent").put("error", message);
        }
        String text = filter.isActive() ? result.get("structuredContent").toString() : message;
        result.putArray("content").addObject().put("type", "text").put("text", text);
        result.put("isError", true);
        return response(request, filterResult(request, filter, result));
    }

    private String remoteServer(final String exposedName) {
        int separator = exposedName.indexOf('.');
        return separator > 0 ? exposedName.substring(0, separator) : exposedName;
    }

    private <T> Mono<T> withQuota(final AgentMcpExecutionContext context, final Mono<T> execution) {
        if (Objects.isNull(quotaGovernor)) {
            return execution;
        }
        return quotaGovernor.withQuota(new AgentMcpQuotaGovernor.QuotaRequest(context.getTenant().orElse(null), context.getSubject(),
                context.getRequestId(), context.getConfigurationVersion(), context.getDeadline()), execution);
    }

    private AgentMcpResultFilter prepareResultFilter(final AgentMcpRequest request, final AgentMcpExecutionContext context,
                                                    final String name, final JsonNode schema) {
        try {
            return new AgentMcpResultFilter(context.getResultFilters(), name, schema);
        } catch (RuntimeException error) {
            throw failure(request, 502, -32024, "Tool result filtering failed");
        }
    }

    private ObjectNode filterResult(final AgentMcpRequest request, final AgentMcpResultFilter filter, final ObjectNode result) {
        try {
            return filter.apply(result);
        } catch (RuntimeException error) {
            throw failure(request, 502, -32024, "Tool result filtering failed");
        }
    }

    private ObjectNode complete() {
        ObjectNode result = mapper.createObjectNode().put("resultType", "complete");
        result.putObject("_meta").putObject("io.modelcontextprotocol/serverInfo").put("name", serverName).put("version", serverVersion);
        return result;
    }

    private void cacheMetadata(final ObjectNode result) {
        result.put("ttlMs", 0).put("cacheScope", "private");
    }

    private ObjectNode response(final AgentMcpRequest request, final ObjectNode result) {
        ObjectNode response = mapper.createObjectNode().put("jsonrpc", "2.0");
        response.set("id", request.getId());
        response.set("result", result);
        return response;
    }

    private JsonNode toTree(final JsonObject value) {
        try {
            return mapper.readTree(value.toString());
        } catch (JsonProcessingException error) {
            throw new IllegalStateException("Tool JSON cannot be encoded", error);
        }
    }

    private AgentMcpProtocolException failure(final AgentMcpRequest request, final int status, final int code, final String message) {
        return new AgentMcpProtocolException(status, code, message, request.getId(), null);
    }
}
