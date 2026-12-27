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

package org.apache.shenyu.plugin.ai.prompt;

import com.fasterxml.jackson.databind.JsonNode;
import com.google.gson.JsonArray;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.apache.shenyu.common.ai.AiPromptRequestFacts;
import org.apache.shenyu.common.ai.prompt.PromptManifest;
import org.apache.shenyu.common.ai.prompt.PromptRegistryCapability;
import org.apache.shenyu.common.ai.prompt.PromptReleaseSnapshot;
import org.apache.shenyu.common.ai.prompt.PromptTemplate;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.ai.common.view.AiRequestViewOperations;
import org.apache.shenyu.plugin.ai.protocol.AiProtocolDetector;
import org.apache.shenyu.plugin.ai.protocol.AiProtocols;
import org.apache.shenyu.plugin.ai.protocol.AiRequestBody;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.base.utils.ServerWebExchangeUtils;
import org.springframework.http.HttpMethod;
import org.springframework.http.HttpStatus;
import org.springframework.http.codec.HttpMessageReader;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.security.Principal;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.ConcurrentHashMap;

/** Request-local admission and read-only access to the current complete namespace release. */
public class PromptGatewayRegistry implements PromptRegistryCapability {

    private static final String VARIABLES = "shenyu_prompt_variables";

    private static final int MAX_BODY_LENGTH = 1048576;

    private final Map<String, Installed> snapshots = new ConcurrentHashMap<>();

    private final Map<String, Map<String, String>> principals;

    public PromptGatewayRegistry(final Map<String, Map<String, String>> principals) {
        this.principals = Map.copyOf(principals);
    }

    @Override
    public boolean supportsNamespace(final String namespace) {
        return Objects.nonNull(namespace) && !principals.getOrDefault(namespace, Map.of()).isEmpty();
    }

    /**
     * Install a complete release with its delivery provenance.
     *
     * @param plugin namespace plugin data
     * @param authoritative whether this row came from full reconciliation
     */
    public void install(final PluginData plugin, final boolean authoritative) {
        update(plugin, Boolean.TRUE.equals(plugin.getEnabled()) ? Change.ENABLE : Change.DISABLE, authoritative);
    }

    /**
     * Preserve the withdrawal watermark so a delayed update cannot resurrect a prior release.
     *
     * @param plugin removed plugin row from synchronization
     */
    public void remove(final PluginData plugin) {
        update(plugin, Change.DELETE, false);
    }

    /**
     * A missing plugin has no release generation. Await an authoritative reattachment before admitting later incremental deliveries.
     *
     * @param namespace namespace supplied by the configuration reader
     */
    public void removeNamespace(final String namespace) {
        if (supportsNamespace(namespace)) {
            snapshots.compute(namespace, (key, previous) -> new Installed(Objects.isNull(previous) ? 0 : previous.watermark(), null, false, false));
        }
    }

    private void update(final PluginData plugin, final Change change, final boolean authoritative) {
        String namespace = plugin.getNamespaceId();
        if (!supportsNamespace(namespace)) {
            return;
        }
        String wire = plugin.getPromptRegistry();
        if (Objects.isNull(wire)) {
            if (authoritative || change != Change.ENABLE) {
                snapshots.compute(namespace, (key, previous) -> Objects.requireNonNullElse(previous, Installed.EMPTY).withoutPayload(change, authoritative));
            }
            return;
        }
        PromptReleaseSnapshot.checkSize(wire);
        PromptReleaseSnapshot next;
        try {
            next = GsonUtils.getGson().fromJson(wire, PromptReleaseSnapshot.class);
            PromptManifest.require(namespace.equals(next.namespaceId()));
        } catch (RuntimeException ex) {
            throw new IllegalArgumentException("Invalid prompt release snapshot");
        }
        snapshots.compute(namespace, (key, previous) -> Objects.requireNonNullElse(previous, Installed.EMPTY).apply(next, change, authoritative));
    }

    Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain, final Binding binding,
                       final List<HttpMessageReader<?>> readers) {
        if (exchange.getRequest().getMethod() != HttpMethod.POST) {
            return fail(exchange, HttpStatus.BAD_REQUEST);
        }
        return exchange.<Principal>getPrincipal().map(Principal::getName)
                .switchIfEmpty(Mono.error(new Denied()))
                .flatMap(subject -> render(exchange, chain, select(binding, subject), readers))
                .onErrorResume(Denied.class, ignored -> fail(exchange, HttpStatus.FORBIDDEN))
                .onErrorResume(Unavailable.class, ignored -> fail(exchange, HttpStatus.SERVICE_UNAVAILABLE));
    }

    private Selection select(final Binding binding, final String subject) {
        if (Objects.isNull(binding.namespace())) {
            throw new Unavailable();
        }
        String tenant = principals.getOrDefault(binding.namespace(), Map.of()).get(subject);
        if (Objects.isNull(tenant)) {
            throw new Denied();
        }
        Installed installed = snapshots.get(binding.namespace());
        if (Objects.isNull(installed) || !installed.available()) {
            throw new Unavailable();
        }
        PromptReleaseSnapshot.Release release = installed.snapshot().find(tenant, binding.alias());
        if (Objects.isNull(release)) {
            throw new Unavailable();
        }
        return new Selection(release.select(subject), release.generation());
    }

    private Mono<Void> render(final ServerWebExchange exchange, final ShenyuPluginChain chain,
                              final Selection selected, final List<HttpMessageReader<?>> readers) {
        String path = exchange.getRequest().getPath().value();
        return ServerWebExchangeUtils.rewriteRequestBody(exchange, readers, original -> {
            try {
                PromptManifest.require(original.length() <= MAX_BODY_LENGTH);
                JsonNode root = AiRequestBody.read(original);
                PromptManifest.require(Objects.nonNull(root) && root.isObject());
                String protocol = AiProtocolDetector.resolve(exchange, root).orElse(AiProtocols.UNKNOWN);
                String required = exchange.getAttribute(Constants.AI_REQUIRED_CLIENT_PROTOCOL);
                if (!protocol.equals(boundProtocol(path)) || Objects.nonNull(required) && !protocol.equals(required)) {
                    return Mono.error(new Denied());
                }
                exchange.getAttributes().putIfAbsent(Constants.AI_REQUIRED_CLIENT_PROTOCOL, protocol);
                String result = renderBody(original, protocol, selected.manifest().definition());
                AiRequestViewOperations.ensurePublished(exchange, original, root, null, protocol);
                AiRequestViewOperations.ensurePublished(exchange, result, PluginEnum.AI_PROMPT.getName(), protocol);
                exchange.getAttributes().put(AiPromptRequestFacts.EXCHANGE_ATTRIBUTE, selected.facts());
                return Mono.just(result);
            } catch (RuntimeException ex) {
                return Mono.error(new InvalidRequest());
            }
        }).flatMap(chain::execute).onErrorResume(InvalidRequest.class, ignored -> fail(exchange, HttpStatus.BAD_REQUEST));
    }

    private static String boundProtocol(final String path) {
        if (path.endsWith("/chat/completions")) {
            return AiProtocols.OPENAI_CHAT;
        }
        PromptManifest.require(path.endsWith("/responses"));
        return AiProtocols.OPENAI_RESPONSES;
    }

    static String renderBody(final String original, final String protocol, final PromptManifest.Definition definition) {
        JsonObject json = JsonParser.parseString(original).getAsJsonObject();
        JsonElement variables = json.remove(VARIABLES);
        JsonObject values = Objects.isNull(variables) ? new JsonObject() : variables.getAsJsonObject();
        String text = PromptTemplate.render(definition, values);
        if (AiProtocols.OPENAI_CHAT.equals(protocol)) {
            JsonArray messages = json.getAsJsonArray(Constants.MESSAGES);
            PromptManifest.require(Objects.nonNull(messages) && !messages.isEmpty());
            JsonObject preface = new JsonObject();
            preface.addProperty(Constants.ROLE, "system");
            preface.addProperty(Constants.CONTENT, text);
            JsonArray decorated = new JsonArray();
            decorated.add(preface);
            decorated.addAll(messages);
            json.add(Constants.MESSAGES, decorated);
        } else {
            PromptManifest.require(AiProtocols.OPENAI_RESPONSES.equals(protocol));
            JsonElement input = json.get("input");
            PromptManifest.require(Objects.nonNull(input) && (input.isJsonArray() || input.isJsonPrimitive() && input.getAsJsonPrimitive().isString()));
            JsonElement instructions = json.get("instructions");
            if (Objects.nonNull(instructions) && !instructions.isJsonNull()) {
                PromptManifest.require(instructions.isJsonPrimitive() && instructions.getAsJsonPrimitive().isString());
                text = text + "\n" + instructions.getAsString();
            }
            json.addProperty("instructions", text);
        }
        return json.toString();
    }

    private static Mono<Void> fail(final ServerWebExchange exchange, final HttpStatus status) {
        exchange.getResponse().setStatusCode(status);
        return exchange.getResponse().setComplete();
    }

    private enum Change {
        ENABLE, DISABLE, DELETE
    }

    private record Installed(long watermark, PromptReleaseSnapshot snapshot, boolean initialized, boolean enabled) {

        private static final Installed EMPTY = new Installed(0, null, false, false);

        boolean available() {
            return initialized && enabled && Objects.nonNull(snapshot);
        }

        Installed withoutPayload(final Change change, final boolean authoritative) {
            return new Installed(watermark, change == Change.DISABLE ? snapshot : null, authoritative || initialized, false);
        }

        Installed apply(final PromptReleaseSnapshot next, final Change change, final boolean authoritative) {
            boolean ready = authoritative || initialized;
            if (next.generation() < watermark) {
                return this;
            }
            if (change == Change.DELETE) {
                return new Installed(next.generation(), null, ready, false);
            }
            // Only a full reconciliation can confirm a suspended transport, even across newer publications.
            if (!authoritative && transportSuspended()) {
                return suspended(next, ready);
            }
            if (next.generation() == watermark) {
                return replay(next, change, ready);
            }
            return new Installed(next.generation(), next, ready, change == Change.ENABLE);
        }

        private Installed replay(final PromptReleaseSnapshot next, final Change change, final boolean ready) {
            if (Objects.isNull(snapshot)) {
                return new Installed(watermark, null, ready, false);
            }
            // Older Admins redacted an existing release with an empty snapshot at the same generation.
            // A committed withdrawal always advances the generation.
            if (!snapshot.releases().isEmpty() && next.releases().isEmpty()) {
                return suspended(next, ready);
            }
            if (!snapshot.transportSuspended() && !next.transportSuspended()) {
                PromptManifest.require(snapshot.equals(next));
            }
            return new Installed(watermark, next, ready, change == Change.ENABLE);
        }

        private boolean transportSuspended() {
            return Objects.nonNull(snapshot) && snapshot.transportSuspended();
        }

        private static Installed suspended(final PromptReleaseSnapshot next, final boolean ready) {
            return new Installed(next.generation(), PromptReleaseSnapshot.suspended(next.namespaceId(), next.generation()), ready, false);
        }
    }

    record Binding(String namespace, String alias) {
    }

    private record Selection(PromptManifest manifest, long generation) {
        AiPromptRequestFacts facts() {
            PromptManifest.Identity id = manifest.identity();
            PromptManifest.Target target = manifest.definition().target();
            Map<String, String> pins = new java.util.HashMap<>(target.dependencies());
            pins.put("model_config_digest", target.modelConfigDigest());
            AiPromptRequestFacts.Revision revision = new AiPromptRequestFacts.Revision(id.promptId(), id.promptVersion(), manifest.digest(), target.modelFamily(), pins);
            return new AiPromptRequestFacts(id.namespaceId(), id.tenant(), revision, target.compatibleModels(), generation);
        }
    }

    private static final class Denied extends RuntimeException {
        private static final long serialVersionUID = 1L;
    }

    private static final class Unavailable extends RuntimeException {
        private static final long serialVersionUID = 1L;
    }

    private static final class InvalidRequest extends RuntimeException {
        private static final long serialVersionUID = 1L;
    }
}
