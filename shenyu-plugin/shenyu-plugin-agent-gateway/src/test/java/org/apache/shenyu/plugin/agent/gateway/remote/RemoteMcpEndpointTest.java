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

import com.fasterxml.jackson.databind.node.ObjectNode;
import io.modelcontextprotocol.spec.McpSchema;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

/**
 * Test cases for {@link RemoteMcpEndpoint} fail-closed resource defaults.
 */
public final class RemoteMcpEndpointTest {

    @Test
    public void testDefaultResourceMethodsFailClosedWithUnsupportedOperation() {
        RemoteMcpEndpoint endpoint = new MinimalEndpoint();

        StepVerifier.create(endpoint.listResources(null))
                .expectErrorMatches(e -> e instanceof UnsupportedOperationException
                        && "Resources are not supported".equals(e.getMessage()))
                .verify();

        StepVerifier.create(endpoint.listResourceTemplates(null))
                .expectErrorMatches(e -> e instanceof UnsupportedOperationException
                        && "Resource templates are not supported".equals(e.getMessage()))
                .verify();

        StepVerifier.create(endpoint.readResource("docs://a"))
                .expectErrorMatches(e -> e instanceof UnsupportedOperationException
                        && "Resource reads are not supported".equals(e.getMessage()))
                .verify();
    }

    private static final class MinimalEndpoint implements RemoteMcpEndpoint {

        @Override
        public Mono<McpSchema.InitializeResult> initialize() {
            return Mono.empty();
        }

        @Override
        public Mono<McpSchema.ListToolsResult> listTools(final String cursor) {
            return Mono.empty();
        }

        @Override
        public Mono<McpSchema.CallToolResult> callTool(final McpSchema.CallToolRequest request) {
            return Mono.empty();
        }

        @Override
        public Mono<ObjectNode> callRaw(final McpSchema.CallToolRequest request) {
            return Mono.empty();
        }

        @Override
        public Mono<Void> closeGracefully() {
            return Mono.empty();
        }

        @Override
        public int pending() {
            return 0;
        }
    }
}
