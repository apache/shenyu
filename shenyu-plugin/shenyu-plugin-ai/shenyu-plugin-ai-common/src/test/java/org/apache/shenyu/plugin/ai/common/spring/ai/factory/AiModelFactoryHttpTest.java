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

package org.apache.shenyu.plugin.ai.common.spring.ai.factory;

import com.sun.net.httpserver.HttpServer;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.common.spring.ai.AiModelFactory;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.json.JsonMapper;

import java.io.IOException;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;

class AiModelFactoryHttpTest {

    @ParameterizedTest
    @CsvSource({
        "gpt-4o, /, /v1/chat/completions, max_completion_tokens",
        "gpt-4o, /gateway/v1, /gateway/v1/chat/completions, max_completion_tokens",
        "deepseek-chat, /, /chat/completions, max_tokens"
    })
    void testChatRequest(final String model, final String prefix, final String endpoint, final String tokenField) throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        AtomicReference<String> path = new AtomicReference<>();
        AtomicReference<String> authorization = new AtomicReference<>();
        AtomicReference<JsonNode> request = new AtomicReference<>();
        server.createContext("/", exchange -> {
            try (exchange) {
                path.set(exchange.getRequestURI().getPath());
                authorization.set(exchange.getRequestHeaders().getFirst("Authorization"));
                request.set(JsonMapper.shared().readTree(exchange.getRequestBody()));
                byte[] response = """
                        {"id":"result","object":"chat.completion","created":1700000000,"model":"fixture",
                         "choices":[{"index":0,"message":{"role":"assistant","content":"ok"},"finish_reason":"stop"}],
                         "usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
                        """.getBytes(StandardCharsets.UTF_8);
                exchange.getResponseHeaders().set("Content-Type", "application/json");
                exchange.sendResponseHeaders(200, response.length);
                exchange.getResponseBody().write(response);
            }
        });
        server.start();
        try {
            AiCommonConfig config = new AiCommonConfig();
            config.setBaseUrl("http://127.0.0.1:" + server.getAddress().getPort() + prefix);
            config.setApiKey("test-only");
            config.setModel(model);
            config.setTemperature(0.2);
            config.setMaxTokens(111);
            AiModelFactory factory = "gpt-4o".equals(model) ? new OpenAiModelFactory() : new DeepSeekModelFactory();
            assertEquals("ok", factory.createAiModel(config).call("hello"));
            assertEquals(endpoint, path.get());
            assertEquals("Bearer test-only", authorization.get());
            assertEquals(model, request.get().get("model").asString());
            assertEquals(0.2, request.get().get("temperature").asDouble());
            assertEquals(111, request.get().get(tokenField).asInt());
        } finally {
            server.stop(0);
        }
    }
}
