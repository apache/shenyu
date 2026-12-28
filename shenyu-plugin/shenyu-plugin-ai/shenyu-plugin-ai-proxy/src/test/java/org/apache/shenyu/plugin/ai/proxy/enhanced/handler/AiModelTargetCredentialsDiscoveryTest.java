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

import org.apache.shenyu.common.ai.AiPromptRequestFacts;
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
        AiModelRequirements chat = AiModelRequirements.forText("openai-chat");
        AiModelRequirements streaming = new AiModelRequirements("openai-chat", Set.of("STREAMING"));
        AiModelRequirements responses = AiModelRequirements.forText("openai-responses");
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

    @Test
    void listsOnlyAliasesWithAtLeastOnePromptCompatibleTarget() {
        AiModelRoutingPolicy policy = new AiModelRoutingPolicy(1,
                Map.of("full", target("gpt-4o", true, Set.of("openai-chat")),
                        "mini", target("gpt-4o-mini", true, Set.of("openai-chat"))),
                Map.of("tenant-a", Map.of("assistant", Map.of("full", 1, "mini", 1), "quick", Map.of("mini", 1))));
        AiPromptRequestFacts.Revision revision = new AiPromptRequestFacts.Revision("summary", "v1", "digest", "gpt", Map.of());
        AiPromptRequestFacts prompt = new AiPromptRequestFacts("namespace-a", "tenant-a", revision, Set.of("gpt-4o"), 1);
        AiModelRequirements chat = AiModelRequirements.forText("openai-chat");
        try (AiModelTargetCredentials credentials = new AiModelTargetCredentials(policy, new AiModelGrants().replace(policy), null)) {
            credentials.prepare("namespace-a", "selector-a", target -> new PreparedOutboundCredential(target, "secret"));
            assertEquals(List.of("assistant", "quick"), credentials.modelAliases("tenant-a", chat));
            assertEquals(List.of("assistant"), credentials.modelAliases("tenant-a", chat.forPrompt(prompt)));
        }
    }

    private static AiModelRoutingPolicy.Target target(final String model, final boolean enabled, final Set<String> protocols) {
        return new AiModelRoutingPolicy.Target("openai", "https://provider.example", model, "credential", "v1",
                enabled, 1000, protocols, Set.of("TEXT_INPUT", "TEXT_OUTPUT"));
    }
}
