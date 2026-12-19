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

package org.apache.shenyu.plugin.agent.gateway.tool;

import com.google.gson.JsonObject;
import org.apache.shenyu.common.dto.AgentGatewayHttpToolConfig;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.time.Instant;
import java.util.concurrent.TimeoutException;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link AgentHttpToolProvider}.
 */
public final class AgentHttpToolProviderTest {

    @Test
    public void testConstructorRejectsNullToolAndDelegatesMetadataAndValidation() {
        assertThrows(NullPointerException.class, () -> new AgentHttpToolProvider(null, null));

        AgentGatewayHttpToolConfig.Tool tool = mock(AgentGatewayHttpToolConfig.Tool.class);
        JsonObject schema = new JsonObject();
        when(tool.getName()).thenReturn("orderLookup");
        when(tool.getDescription()).thenReturn("Look up an order");
        when(tool.getInputSchema()).thenReturn(schema);

        AgentHttpToolProvider provider = new AgentHttpToolProvider(tool, null);
        assertEquals("orderLookup", provider.getName());
        assertEquals("Look up an order", provider.getDescription());
        assertSame(schema, provider.getInputSchema());

        JsonObject args = new JsonObject();
        provider.validate(args);
        verify(tool).validate(args);
    }

    @Test
    public void testInvokeFailsWhenInvokerMissingMapsTimeoutAndPropagatesSuccess() {
        AgentGatewayHttpToolConfig.Tool tool = mock(AgentGatewayHttpToolConfig.Tool.class);
        AgentToolInvocation invocation = new AgentToolInvocation("req-1", "alice", new JsonObject(),
                "rule-1", 1L, Instant.MAX, new JsonObject());

        AgentHttpToolProvider withoutInvoker = new AgentHttpToolProvider(tool, null);
        StepVerifier.create(withoutInvoker.invoke(invocation))
                .expectErrorMatches(error -> error instanceof IllegalStateException
                        && "Internal HTTP dispatch is not installed".equals(error.getMessage()))
                .verify();

        JsonObject expected = new JsonObject();
        expected.addProperty("status", "ok");
        AgentHttpToolProvider okProvider = new AgentHttpToolProvider(tool, (t, inv) -> Mono.just(expected));
        StepVerifier.create(okProvider.invoke(invocation))
                .expectNext(expected)
                .verifyComplete();

        AgentHttpToolProvider timeoutProvider = new AgentHttpToolProvider(
                tool, (t, inv) -> Mono.error(new TimeoutException("slow backend")));
        StepVerifier.create(timeoutProvider.invoke(invocation))
                .expectErrorMatches(error -> error instanceof AgentHttpToolProvider.DeadlineExceededException
                        && "HTTP tool deadline exceeded".equals(error.getMessage()))
                .verify();

        IllegalStateException otherFailure = new IllegalStateException("downstream failed");
        AgentHttpToolProvider errorProvider = new AgentHttpToolProvider(tool, (t, inv) -> Mono.error(otherFailure));
        StepVerifier.create(errorProvider.invoke(invocation))
                .expectErrorSatisfies(error -> assertSame(otherFailure, error))
                .verify();
    }
}
