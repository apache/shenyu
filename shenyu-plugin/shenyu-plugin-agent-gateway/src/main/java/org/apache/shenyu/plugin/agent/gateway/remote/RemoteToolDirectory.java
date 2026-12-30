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

package org.apache.shenyu.plugin.agent.gateway.remote;

import com.fasterxml.jackson.core.type.TypeReference;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ObjectNode;
import io.modelcontextprotocol.spec.McpSchema;
import java.time.Duration;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.function.Function;
import reactor.core.publisher.Mono;

/** Complete bounded remote directory with stable exposed-name lookup and native result routing. */
public final class RemoteToolDirectory {

    private static final ObjectMapper JSON = RemoteMcpHttpSupport.JSON;

    private final Map<String, Entry> entries;

    private final RemoteResourceDirectory resources;

    private final RemotePromptDirectory prompts;

    private RemoteToolDirectory(final Map<String, Entry> values) {
        this(values, RemoteResourceDirectory.empty());
    }

    private RemoteToolDirectory(final Map<String, Entry> values, final RemoteResourceDirectory resources) {
        this(values, resources, RemotePromptDirectory.empty());
    }

    private RemoteToolDirectory(final Map<String, Entry> values, final RemoteResourceDirectory resources, final RemotePromptDirectory prompts) {
        entries = Map.copyOf(values);
        this.resources = resources;
        this.prompts = prompts;
    }

    /**
     * An explicitly configured local-only directory.
     * @return empty remote snapshot
     */
    public static RemoteToolDirectory empty() {
        return new RemoteToolDirectory(Map.of());
    }

    /**
     * discover.
     * @param source trusted source value
     * @param maxPages trusted maxPages value
     * @param maxTools trusted maxTools value
     * @return operation result
     */
    public static Mono<RemoteToolDirectory> discover(final List<Target> source, final int maxPages, final int maxTools) {
        return discover(source, maxPages, maxTools, 1);
    }

    /**
     * discover.
     * @param source trusted source value
     * @param maxPages trusted maxPages value
     * @param maxTools trusted maxTools value
     * @param concurrency bounded target-discovery parallelism; 1 retains the historical serialized behaviour
     * @return operation result
     */
    public static Mono<RemoteToolDirectory> discover(final List<Target> source, final int maxPages, final int maxTools, final int concurrency) {
        List<Target> targets = List.copyOf(source);
        if (targets.isEmpty() || targets.size() > 8 || maxPages < 1 || maxTools < 1 || concurrency < 1 || concurrency > 8) {
            return Mono.error(new IllegalArgumentException("Invalid directory limits"));
        }
        if (targets.stream().map(Target::name).distinct().count() != targets.size()) {
            return Mono.error(new IllegalArgumentException("Duplicate server name"));
        }
        return Mono.defer(() ->
            reactor.core.publisher.Flux.fromIterable(targets)
                // flatMapSequential preserves the deterministic target order of concatMap while allowing bounded overlap;
                // concurrency 1 subscribes one target at a time and is exactly the historical serialized discovery.
                // Cursor pagination inside each target stays sequential because pages() recurses through a single flatMap chain.
                .flatMapSequential(target -> pages(target, null, 0, maxPages, maxTools, new HashSet<>(), new ArrayList<>()), concurrency)
                .collectList()
                .map(pages -> build(pages, maxTools))
                .flatMap(directory -> RemoteResourceDirectory.discover(targets.stream().map(Target::resources).filter(Objects::nonNull).toList())
                        .flatMap(resources -> RemotePromptDirectory.discover(targets.stream().map(Target::prompts).filter(Objects::nonNull).toList())
                                .map(prompts -> new RemoteToolDirectory(directory.entries, resources, prompts))))
                .timeout(Duration.ofSeconds(5))
        );
    }

    private static Mono<List<Entry>> pages(
        final Target target,
        final String cursor,
        final int page,
        final int maxPages,
        final int maxTools,
        final Set<String> seen,
        final List<Entry> result
    ) {
        if (page >= maxPages || (Objects.nonNull(cursor) && !seen.add(cursor))) {
            return Mono.error(new IllegalArgumentException("Pagination limit or repeated cursor"));
        }
        return Mono.defer(() -> target.pages().apply(cursor)).flatMap(reply -> {
            for (McpSchema.Tool tool : reply.tools()) {
                if (Objects.isNull(tool) || Objects.isNull(tool.name()) || tool.name().isBlank() || Objects.isNull(tool.inputSchema())) {
                    return Mono.error(new IllegalArgumentException("Invalid tool definition"));
                }
                // Remote MCP tools may omit description per the MCP spec; local providers remain strictly non-blank.
                org.apache.shenyu.plugin.agent.gateway.tool.AgentToolDefinition.validateInputSchema(
                    com.google.gson.JsonParser.parseString(JSON.valueToTree(tool.inputSchema()).toString()).getAsJsonObject()
                );
                // SDK records contain nested mutable maps; the directory owns an independent copy.
                result.add(new Entry(target, tool.name(), JSON.convertValue(JSON.valueToTree(tool), McpSchema.Tool.class)));
                if (result.size() > maxTools) {
                    return Mono.error(new IllegalArgumentException("Tool limit"));
                }
            }
            if (Objects.isNull(reply.nextCursor()) || reply.nextCursor().isEmpty()) {
                return Mono.just(List.copyOf(result));
            }
            return pages(target, reply.nextCursor(), page + 1, maxPages, maxTools, seen, result);
        });
    }

    private static RemoteToolDirectory build(final List<List<Entry>> sources, final int maxTools) {
        List<Entry> entries = sources.stream().flatMap(List::stream).toList();
        if (entries.size() > maxTools) {
            throw new IllegalArgumentException("Total tool limit");
        }
        Set<String> originalPairs = new HashSet<>();
        for (Entry entry : entries) {
            if (!originalPairs.add(entry.target().name() + String.valueOf((char) 0) + entry.originalName())) {
                throw new IllegalArgumentException("Duplicate original tool in one server");
            }
        }
        Map<String, Entry> mapped = new LinkedHashMap<>();
        for (Entry entry : entries) {
            // Prefix every remote name to keep routing stable when other servers add tools.
            String exposed = entry.target().name() + "." + entry.originalName();
            if (Objects.nonNull(mapped.putIfAbsent(exposed, entry))) {
                throw new IllegalArgumentException("Ambiguous exposed name");
            }
        }
        return new RemoteToolDirectory(mapped);
    }

    /**
     * visible.
     * @param ruleTools trusted ruleTools value
     * @param grants trusted grants value
     * @return operation result
     */
    public Set<String> visible(final Set<String> ruleTools, final Set<String> grants) {
        Set<String> result = new HashSet<>(entries.keySet());
        result.retainAll(Set.copyOf(ruleTools));
        result.retainAll(Set.copyOf(grants));
        return Set.copyOf(result);
    }

    /**
     * call.
     * @param name trusted name value
     * @param ruleTools trusted ruleTools value
     * @param grants trusted grants value
     * @param arguments trusted arguments value
     * @return operation result
     */
    public Mono<McpSchema.CallToolResult> call(final String name, final Set<String> ruleTools, final Set<String> grants, final Map<String, Object> arguments) {
        Set<String> permitted = visible(ruleTools, grants);
        JsonNode input = JSON.valueToTree(arguments).deepCopy();
        return Mono.defer(() -> {
            Entry entry = entries.get(name);
            if (Objects.isNull(entry) || !permitted.contains(name)) {
                return Mono.error(new SecurityException("Tool unavailable"));
            }
            Map<String, Object> privateArguments = JSON.convertValue(input.deepCopy(), new TypeReference<Map<String, Object>>() { });
            return entry.target().calls().apply(new McpSchema.CallToolRequest(entry.originalName(), privateArguments));
        });
    }

    /**
     * names.
     * @return operation result
     */
    public Set<String> names() {
        return entries.keySet();
    }

    public RemoteResourceDirectory resources() {
        return resources;
    }

    public RemotePromptDirectory prompts() {
        return prompts;
    }

    /**
     * definitions.
     * @param rule trusted rule value
     * @param grants trusted grants value
     * @return operation result
     */
    public Map<String, McpSchema.Tool> definitions(final Set<String> rule, final Set<String> grants) {
        Set<String> permitted = visible(rule, grants);
        Map<String, McpSchema.Tool> result = new LinkedHashMap<>();
        for (String name : permitted) {
            var value = JSON.valueToTree(entries.get(name).metadata());
            ((ObjectNode) value).put("name", name);
            result.put(name, JSON.convertValue(value, McpSchema.Tool.class));
        }
        return Map.copyOf(result);
    }

    /**
     * Extension point for local providers that already return native MCP results.
     * Production AgentToolProvider instances stay in their separate registry path.
     * @param source trusted source value
     * @param maxTools trusted maxTools value
     * @return operation result
     */
    public RemoteToolDirectory withLocal(final List<LocalTool> source, final int maxTools) {
        Map<String, Entry> result = new LinkedHashMap<>(entries);
        for (LocalTool tool : List.copyOf(source)) {
            var target = new Target(
                "internal",
                ignored -> Mono.error(new IllegalStateException("Local tool has no remote discovery")),
                request -> tool.rawCall.apply(request).map(value -> JSON.convertValue(value, McpSchema.CallToolResult.class)),
                tool.rawCall
            );
            String name = tool.definition.name();
            if (Objects.nonNull(result.putIfAbsent(name, new Entry(target, name, tool.definition)))) {
                throw new IllegalArgumentException("Local and remote tool namespace collision");
            }
            if (result.size() > maxTools) {
                throw new IllegalArgumentException("Combined local/remote tool budget exceeded");
            }
        }
        return new RemoteToolDirectory(result, resources, prompts);
    }

    /**
     * call Raw.
     * @param name trusted name value
     * @param ruleTools trusted ruleTools value
     * @param grants trusted grants value
     * @param arguments trusted arguments value
     * @return operation result
     */
    public Mono<ObjectNode> callRaw(
        final String name,
        final Set<String> ruleTools,
        final Set<String> grants,
        final Map<String, Object> arguments
    ) {
        Set<String> permitted = visible(ruleTools, grants);
        JsonNode input = JSON.valueToTree(arguments).deepCopy();
        return Mono.defer(() -> {
            Entry entry = entries.get(name);
            if (Objects.isNull(entry) || !permitted.contains(name)) {
                return Mono.error(new SecurityException("Tool unavailable"));
            }
            if (Objects.isNull(entry.target().rawCalls())) {
                return Mono.error(new IllegalStateException("Raw MCP result callback required"));
            }
            Map<String, Object> privateArguments = JSON.convertValue(input.deepCopy(), new TypeReference<Map<String, Object>>() { });
            return entry
                .target()
                .rawCalls()
                .apply(new McpSchema.CallToolRequest(entry.originalName(), privateArguments))
                .switchIfEmpty(Mono.error(new IllegalStateException("Missing raw MCP result")))
                .map(ObjectNode::deepCopy);
        });
    }

    public record Entry(Target target, String originalName, McpSchema.Tool metadata) { }

    /**
     * Extension point for native-result local providers, not the production AgentToolProvider adapter.
     * Local targets stay unprefixed; callbacks must return native protocol results, not business JSON.
     */
    public static final class LocalTool {

        private final McpSchema.Tool definition;

        private final Function<McpSchema.CallToolRequest, Mono<ObjectNode>> rawCall;

        public LocalTool(final McpSchema.Tool definition, final Function<McpSchema.CallToolRequest, Mono<ObjectNode>> rawCall) {
            if (
                Objects.isNull(definition)
                || Objects.isNull(definition.name())
                    || definition.name().isBlank()
                    || Objects.isNull(definition.description())
                    || definition.description().isBlank()
                    || Objects.isNull(rawCall)
            ) {
                throw new IllegalArgumentException("Invalid local tool");
            }
            this.definition = JSON.convertValue(JSON.valueToTree(definition), McpSchema.Tool.class);
            this.rawCall = rawCall;
        }
    }


    public record Target(
        String name,
        Function<String, Mono<McpSchema.ListToolsResult>> pages,
        Function<McpSchema.CallToolRequest, Mono<McpSchema.CallToolResult>> calls,
        Function<McpSchema.CallToolRequest, Mono<ObjectNode>> rawCalls,
        RemoteResourceDirectory.Target resources,
        RemotePromptDirectory.Target prompts
    ) {

        public Target(final String name, final Function<String, Mono<McpSchema.ListToolsResult>> pages,
                      final Function<McpSchema.CallToolRequest, Mono<McpSchema.CallToolResult>> calls,
                      final Function<McpSchema.CallToolRequest, Mono<ObjectNode>> rawCalls, final RemoteResourceDirectory.Target resources) {
            this(name, pages, calls, rawCalls, resources, null);
        }

        public Target(final String name, final Function<String, Mono<McpSchema.ListToolsResult>> pages,
                      final Function<McpSchema.CallToolRequest, Mono<McpSchema.CallToolResult>> calls,
                      final Function<McpSchema.CallToolRequest, Mono<ObjectNode>> rawCalls) {
            this(name, pages, calls, rawCalls, null);
        }

        public Target(
            final String name,
            final Function<String, Mono<McpSchema.ListToolsResult>> pages,
            final Function<McpSchema.CallToolRequest, Mono<McpSchema.CallToolResult>> calls
        ) {
            this(name, pages, calls, null);
        }

        public Target {
            if (Objects.isNull(name) || !name.matches("[A-Za-z0-9_-]{1,48}")) {
                throw new IllegalArgumentException("Invalid stable server name");
            }
        }
    }
}
