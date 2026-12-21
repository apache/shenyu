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

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.web.handler.ShenyuWebHandler;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledIfEnvironmentVariable;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpMethod;
import org.springframework.http.HttpStatus;
import org.springframework.http.server.reactive.ReactorHttpHandlerAdapter;
import org.springframework.web.reactive.function.client.WebClient;
import org.springframework.web.server.ServerWebExchange;
import org.springframework.web.server.adapter.WebHttpHandlerBuilder;
import reactor.core.publisher.Mono;
import reactor.netty.DisposableServer;
import reactor.netty.http.server.HttpServer;

import java.io.BufferedReader;
import java.io.BufferedWriter;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.Executors;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/** An opt-in remote-owner experiment using independent gateway chains and a test-only credential binding. */
@EnabledIfEnvironmentVariable(named = "SHENYU_TASKS_PYTHON", matches = ".+")
class McpTasksOwnerProofTest {

    private static final Duration WAIT = Duration.ofSeconds(5);

    @Test
    void shouldResumeAnOwnedTaskAfterLosingTheSubmittingGateway() throws Exception {
        ProcessBuilder builder = new ProcessBuilder(System.getenv("SHENYU_TASKS_PYTHON"), "src/test/interop/tasks_probe.py")
                .redirectError(ProcessBuilder.Redirect.INHERIT);
        Map<String, String> env = builder.environment();
        for (String key : List.of("TASKS_CLIENT_A", "TASKS_CLIENT_B", "TASKS_CLIENT_C", "TASKS_REMOTE_A", "TASKS_REMOTE_B", "TASKS_REMOTE_C")) {
            env.put(key, UUID.randomUUID().toString());
        }
        Map<String, String> bindings = new ConcurrentHashMap<>(Map.of("Bearer " + env.get("TASKS_CLIENT_A"), env.get("TASKS_REMOTE_A"),
                "Bearer " + env.get("TASKS_CLIENT_B"), env.get("TASKS_REMOTE_B"),
                "Bearer " + env.get("TASKS_CLIENT_C"), env.get("TASKS_REMOTE_C")));
        Process remote = builder.start();
        ScheduledExecutorService timeout = Executors.newSingleThreadScheduledExecutor();
        timeout.schedule(remote::destroyForcibly, 50, TimeUnit.SECONDS);
        try (BufferedReader output = remote.inputReader(StandardCharsets.UTF_8); BufferedWriter input = remote.outputWriter(StandardCharsets.UTF_8)) {
            int port = Integer.parseInt(message(output).substring("upstream ".length()));
            try (Gateway second = Gateway.start(port, bindings)) {
                submitAndRestart(port, bindings, second, input, output);
                assertEquals("revoke", message(output));
                String owner = "Bearer " + env.get("TASKS_CLIENT_A");
                String credential = bindings.remove(owner);
                command(input, "revoke");
                assertEquals("restore", message(output));
                bindings.put(owner, credential);
                command(input, "restore");
                assertTrue(message(output).startsWith("passed:"));
                assertTrue(remote.waitFor(10, TimeUnit.SECONDS));
                assertEquals(0, remote.exitValue());
            }
        } finally {
            timeout.shutdownNow();
            remote.destroyForcibly();
            remote.waitFor(5, TimeUnit.SECONDS);
        }
    }

    private static void submitAndRestart(final int port, final Map<String, String> bindings, final Gateway peer,
                                         final BufferedWriter input, final BufferedReader output) throws IOException {
        try (Gateway first = Gateway.start(port, bindings)) {
            command(input, first.server().port() + " " + peer.server().port());
            assertEquals("submitted", message(output));
        }
        try (Gateway restarted = Gateway.start(port, Map.copyOf(bindings))) {
            command(input, Integer.toString(restarted.server().port()));
            assertEquals("resumed", message(output));
        }
        command(input, "resumed");
    }

    private static String message(final BufferedReader reader) throws IOException {
        return reader.lines().filter(line -> line.startsWith("PROBE ")).findFirst()
                .orElseThrow(() -> new IOException("Remote task fixture ended before its checkpoint")).substring("PROBE ".length());
    }

    private static void command(final BufferedWriter writer, final String command) throws IOException {
        writer.write(command);
        writer.newLine();
        writer.flush();
    }

    private record Gateway(DisposableServer server) implements AutoCloseable {

        private static Gateway start(final int port, final Map<String, String> bindings) {
            ShenyuWebHandler handler = new ShenyuWebHandler(List.of(new TaskRelay(port, bindings)), null, new ShenyuConfig());
            ReactorHttpHandlerAdapter adapter = new ReactorHttpHandlerAdapter(WebHttpHandlerBuilder.webHandler(handler).build());
            return new Gateway(HttpServer.create().host("127.0.0.1").port(0).handle(adapter).bindNow(WAIT));
        }

        @Override
        public void close() {
            server.disposeNow(WAIT);
        }
    }

    // Model a deployment where the upstream can independently authorize each caller.
    // No task IDs or results are stored here. AgentMcpHttpHandler is not used by this probe.
    private record TaskRelay(WebClient client, Map<String, String> bindings) implements ShenyuPlugin {

        private static final int MAX_BODY = 32768;

        private static final Set<String> METHODS = Set.of("server/discover", "tools/list", "tools/call", "tasks/get", "tasks/cancel");

        private TaskRelay(final int port, final Map<String, String> bindings) {
            this(WebClient.create("http://127.0.0.1:" + port), bindings);
        }

        @Override
        public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
            HttpHeaders headers = exchange.getRequest().getHeaders();
            String identity = headers.getFirst(HttpHeaders.AUTHORIZATION);
            String credential = Objects.isNull(identity) ? null : bindings.get(identity);
            String method = headers.getFirst("Mcp-Method");
            boolean supported = Objects.nonNull(method) && METHODS.contains(method);
            if (!HttpMethod.POST.equals(exchange.getRequest().getMethod()) || !"/mcp".equals(exchange.getRequest().getPath().value())
                    || Objects.isNull(credential) || !supported) {
                exchange.getResponse().setStatusCode(HttpStatus.FORBIDDEN);
                return exchange.getResponse().setComplete();
            }
            return DataBufferUtils.join(exchange.getRequest().getBody(), MAX_BODY).flatMap(data -> {
                byte[] body = new byte[data.readableByteCount()];
                try {
                    data.read(body);
                } finally {
                    DataBufferUtils.release(data);
                }
                return client.post().uri("/mcp").headers(out -> {
                    for (String name : List.of(HttpHeaders.ACCEPT, HttpHeaders.CONTENT_TYPE, "MCP-Protocol-Version", "Mcp-Method", "Mcp-Name")) {
                        if (headers.containsHeader(name)) {
                            out.addAll(name, headers.get(name));
                        }
                    }
                    out.setBearerAuth(credential);
                    if ("tools/call".equals(method)) {
                        out.set("X-Probe-Invocation", UUID.randomUUID().toString());
                    }
                }).bodyValue(body).exchangeToMono(response -> {
                    exchange.getResponse().setStatusCode(response.statusCode());
                    response.headers().contentType().ifPresent(exchange.getResponse().getHeaders()::setContentType);
                    return exchange.getResponse().writeWith(response.bodyToFlux(DataBuffer.class));
                });
            });
        }

        @Override
        public int getOrder() {
            return 0;
        }
    }
}
