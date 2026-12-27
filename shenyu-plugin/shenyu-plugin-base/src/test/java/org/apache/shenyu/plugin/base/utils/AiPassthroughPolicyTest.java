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

package org.apache.shenyu.plugin.base.utils;

import org.junit.jupiter.api.Test;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Unit tests for {@link AiPassthroughPolicy}.
 */
public final class AiPassthroughPolicyTest {

    @Test
    public void testMarkIncompatibleIsolatedPerExchange() {
        ServerWebExchange first = MockServerWebExchange.from(MockServerHttpRequest.get("/ai/chat").build());
        assertFalse(AiPassthroughPolicy.isIncompatible(first));
        AiPassthroughPolicy.markIncompatible(first);

        final ServerWebExchange second = MockServerWebExchange.from(MockServerHttpRequest.get("/ai/chat").build());
        assertTrue(AiPassthroughPolicy.isIncompatible(first));
        assertFalse(AiPassthroughPolicy.isIncompatible(second));
    }
}
