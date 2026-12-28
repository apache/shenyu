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

package org.apache.shenyu.plugin.ai.proxy.enhanced.handler;

import org.apache.shenyu.common.dto.convert.rule.AiModelRoutingPolicy;
import org.apache.shenyu.plugin.ai.proxy.enhanced.routing.AiModelRequirements;
import org.apache.shenyu.plugin.api.credential.PreparedOutboundCredential;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.Map;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;

class AiModelTargetCredentialsDiscoveryTest {

    @Test
    void listsOnlyEnabledPreparedChatTargetsGrantedToTheTenant() {
        AiModelRoutingPolicy policy = new AiModelRoutingPolicy(1,
                Map.of("chat", target("gpt-4o", true, Set.of("openai-chat")),
                        "disabled", target("gpt-4o-mini", false, Set.of("openai-chat")),
                        "responses", target("gpt-4o", true, Set.of("openai-responses"))),
                Map.of("tenant-a", Map.of("chat", Map.of("chat", 1),
                        "disabled", Map.of("disabled", 1),
                        "responses", Map.of("responses", 1))));
        AiModelGrants grants = new AiModelGrants();
        AiModelRequirements chat = new AiModelRequirements("openai-chat", Set.of("TEXT_INPUT", "TEXT_OUTPUT"));
        AiModelRequirements streaming = new AiModelRequirements("openai-chat", Set.of("STREAMING"));
        AiModelRequirements responses = new AiModelRequirements("openai-responses", Set.of("TEXT_INPUT", "TEXT_OUTPUT"));
        try (AiModelTargetCredentials credentials = new AiModelTargetCredentials(policy, grants.replace(policy), null)) {
            assertEquals(List.of(), credentials.modelAliases("tenant-a", chat));
            credentials.prepare("namespace-a", "selector-a", target -> new PreparedOutboundCredential(target, "secret"));
            assertEquals(List.of("chat"), credentials.modelAliases("tenant-a", chat));
            assertEquals(List.of(), credentials.modelAliases("tenant-b", chat));
            assertEquals(List.of(), credentials.modelAliases("tenant-a", streaming));
            assertEquals(List.of("responses"), credentials.modelAliases("tenant-a", responses));
            credentials.pool().route("tenant-a", "chat", chat).throttled("chat");
            assertEquals(List.of(), credentials.modelAliases("tenant-a", chat));
            grants.replace(null);
            assertEquals(List.of(), credentials.modelAliases("tenant-a", responses));
        }
    }

    private static AiModelRoutingPolicy.Target target(final String model, final boolean enabled, final Set<String> protocols) {
        return new AiModelRoutingPolicy.Target("openai", "https://provider.example", model, "credential", "v1",
                enabled, 1000, protocols, Set.of("TEXT_INPUT", "TEXT_OUTPUT"));
    }
}
