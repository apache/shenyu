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

import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.IntNode;
import com.fasterxml.jackson.databind.node.ObjectNode;
import com.google.gson.JsonParser;
import org.apache.shenyu.common.dto.AgentGatewayMcpConfig;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.math.BigInteger;
import java.util.List;
import java.util.Set;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class AgentMcpProgressTest {

    private final ObjectMapper mapper = new ObjectMapper();

    private final AgentGatewayMcpConfig rule = AgentGatewayMcpConfig.parse(JsonParser.parseString(
            "{\"responseMode\":\"sse\",\"allowedTools\":[\"s.report\"],\"progressTools\":[\"s.report\"]}"), true);

    private AgentMcpRequest request(final Object token) {
        ObjectNode params = mapper.createObjectNode().put("name", "s.report");
        ObjectNode meta = params.putObject("_meta");
        meta.putObject("io.modelcontextprotocol/clientCapabilities");
        if (java.util.Objects.nonNull(token)) {
            meta.set("progressToken", mapper.valueToTree(token));
        }
        return new AgentMcpRequest(IntNode.valueOf(1), "tools/call", params);
    }

    @Test
    void acceptsOnlyExplicitSseToolsAndProtocolTokens() {
        assertNull(AgentMcpProgress.forRequest(request(true), rule, Set.of()));
        assertNull(AgentMcpProgress.forRequest(request(null), rule, rule.getAllowedTools()));
        assertThrows(AgentMcpProtocolException.class, () -> AgentMcpProgress.forRequest(request(true), rule, rule.getAllowedTools()));
        for (String fields : new String[]{"", "\"responseMode\":\"sse\","}) {
            assertThrows(IllegalArgumentException.class, () -> AgentGatewayMcpConfig.parse(JsonParser.parseString(
                    "{" + fields + "\"progressTools\":[\"s.report\"]}"), true));
        }
    }

    @Test
    void enforcesStringAndIntegerTokenBounds() {
        for (Object token : List.of("x".repeat(128), Long.MIN_VALUE, Long.MAX_VALUE)) {
            assertNotNull(AgentMcpProgress.forRequest(request(token), rule, rule.getAllowedTools()));
        }
        for (Object token : List.of("x".repeat(129), BigInteger.valueOf(Long.MIN_VALUE).subtract(BigInteger.ONE), BigInteger.valueOf(Long.MAX_VALUE).add(BigInteger.ONE))) {
            AgentMcpProtocolException failure = assertThrows(AgentMcpProtocolException.class,
                    () -> AgentMcpProgress.forRequest(request(token), rule, rule.getAllowedTools()));
            assertEquals(-32602, failure.getCode());
        }
    }

    @Test
    void rejectsEmptyExecutionInsteadOfSilentlyDroppingTheTerminalResponse() {
        AgentMcpProgress session = AgentMcpProgress.forRequest(request("caller"), rule, rule.getAllowedTools());
        StepVerifier.create(session.responses(Mono.empty())).verifyErrorMessage("Missing terminal tool response");
    }

    @Test
    void aStalledWriterHasABoundedQueue() {
        AgentMcpProgress session = AgentMcpProgress.forRequest(request("caller"), rule, rule.getAllowedTools());
        StepVerifier.create(session.responses(Mono.fromRunnable(() -> {
            for (int i = 0; i < 32; i++) {
                session.publish(IntNode.valueOf(i), null);
            }
        })), 0).verifyErrorMessage("Progress consumer unavailable");
    }

    @Test
    void concurrentCallersUsingTheSameTokenReceiveOnlyTheirOwnUpdates() {
        AgentMcpProgress first = AgentMcpProgress.forRequest(request("shared"), rule, rule.getAllowedTools());
        AgentMcpProgress peer = AgentMcpProgress.forRequest(request("shared"), rule, rule.getAllowedTools());
        var releaseFirst = reactor.core.publisher.Sinks.<ObjectNode>one();
        var releasePeer = reactor.core.publisher.Sinks.<ObjectNode>one();
        final var firstResult = first.responses(releaseFirst.asMono()).collectList().toFuture();
        final var peerResult = peer.responses(releasePeer.asMono()).collectList().toFuture();
        peer.publish(IntNode.valueOf(7), null);
        first.publish(IntNode.valueOf(2), null);
        releaseFirst.tryEmitValue(mapper.createObjectNode().put("id", "first"));
        releasePeer.tryEmitValue(mapper.createObjectNode().put("id", "peer"));
        var firstFrames = firstResult.join();
        var peerFrames = peerResult.join();
        assertEquals(2, firstFrames.size());
        assertEquals(2, peerFrames.size());
        assertEquals(2, firstFrames.get(0).at("/params/progress").intValue());
        assertEquals(7, peerFrames.get(0).at("/params/progress").intValue());
        assertEquals("shared", peerFrames.get(0).at("/params/progressToken").textValue());
        assertEquals("first", firstFrames.get(1).path("id").textValue());
        assertEquals("peer", peerFrames.get(1).path("id").textValue());
    }

    @Test
    void cancellationOwnsExactlyThisExecution() {
        AgentMcpProgress first = AgentMcpProgress.forRequest(request(1), rule, rule.getAllowedTools());
        AtomicBoolean cancelled = new AtomicBoolean();
        StepVerifier.create(first.responses(Mono.<ObjectNode>never().doOnCancel(() -> cancelled.set(true))))
                .then(() -> first.publish(IntNode.valueOf(1), null)).expectNextCount(1).thenCancel().verify();
        assertTrue(cancelled.get());
    }
}
