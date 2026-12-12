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

package org.apache.shenyu.plugin.mcp.server.transport;

import com.fasterxml.jackson.databind.ObjectMapper;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;

import java.time.Duration;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Test cases for {@link StreamableHttpProviderBuilder} and {@link McpSessionPolicy}.
 */
public final class StreamableHttpProviderBuilderTest {

    @Test
    public void testBuilderValidatesRequiredFieldsAndBuildsConfiguredProvider() {
        StreamableHttpProviderBuilder builder = new StreamableHttpProviderBuilder();
        assertThrows(IllegalArgumentException.class, () -> builder.objectMapper(null));
        assertThrows(IllegalArgumentException.class, () -> builder.endpoint(null));
        assertThrows(IllegalArgumentException.class, builder::build);

        ObjectMapper mapper = new ObjectMapper();
        McpSessionPolicy policy = new McpSessionPolicy(64, Duration.ofMinutes(5), Duration.ofSeconds(30));
        ShenyuStreamableHttpServerTransportProvider provider = ShenyuStreamableHttpServerTransportProvider.builder()
                .objectMapper(mapper)
                .endpoint("/custom-mcp")
                .allowedHeaders("Authorization,Content-Type")
                .sessionPolicy(policy)
                .build();

        assertNotNull(provider);
        assertSame(mapper, ReflectionTestUtils.getField(provider, "objectMapper"));
        assertEquals("Authorization,Content-Type", ReflectionTestUtils.getField(provider, "configuredCorsAllowHeaders"));
    }

    @Test
    public void testBuilderUsesDefaultEndpointWhenUnset() {
        ShenyuStreamableHttpServerTransportProvider provider = new StreamableHttpProviderBuilder()
                .objectMapper(new ObjectMapper())
                .build();

        assertNotNull(provider);
    }

    @Test
    public void testMcpSessionPolicyValidatesBounds() {
        McpSessionPolicy unlimited = McpSessionPolicy.unlimited();
        assertEquals(0, unlimited.maxSessions());
        assertEquals(Duration.ZERO, unlimited.idleTimeout());
        assertEquals(Duration.ofSeconds(1), unlimited.sweepInterval());

        assertThrows(NullPointerException.class, () -> new McpSessionPolicy(0, null, Duration.ofSeconds(1)));
        assertThrows(NullPointerException.class, () -> new McpSessionPolicy(0, Duration.ZERO, null));
        assertThrows(IllegalArgumentException.class, () -> new McpSessionPolicy(-1, Duration.ofSeconds(10), Duration.ofSeconds(1)));
        assertThrows(IllegalArgumentException.class, () -> new McpSessionPolicy(0, Duration.ofSeconds(-1), Duration.ofSeconds(1)));
        assertThrows(IllegalArgumentException.class, () -> new McpSessionPolicy(0, Duration.ZERO, Duration.ZERO));
        assertThrows(IllegalArgumentException.class, () -> new McpSessionPolicy(0, Duration.ZERO, Duration.ofSeconds(-1)));
        assertThrows(IllegalArgumentException.class, () -> new McpSessionPolicy(10, Duration.ZERO, Duration.ofSeconds(1)));
        assertThrows(IllegalArgumentException.class, () -> new McpSessionPolicy(10, Duration.ofSeconds(5), Duration.ofSeconds(10)));
    }
}
