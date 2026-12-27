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

package org.apache.shenyu.common.metrics;

import java.util.Objects;

/**
 * Immutable attribution for one actual upstream attempt. Client protocol is the
 * accepted wire contract; target protocol is the provider-native contract after routing.
 *
 * @param provider selected provider identifier
 * @param clientProtocol protocol accepted from the client
 * @param targetProtocol protocol sent to the provider
 * @param requestedModel model requested by the client, when known
 * @param resolvedModel model in the constructed upstream request, when known
 */
public record AiAttemptRoute(String provider, String clientProtocol, String targetProtocol,
                             String requestedModel, String resolvedModel) {

    public AiAttemptRoute {
        AiBoundedText.requireIdentifier(provider, "AI provider");
        AiBoundedText.requireIdentifier(clientProtocol, "client AI protocol");
        if (Objects.nonNull(targetProtocol)) {
            AiBoundedText.requireIdentifier(targetProtocol, "target AI protocol");
        }
        AiBoundedText.requireModel(requestedModel, "requested AI model");
        AiBoundedText.requireModel(resolvedModel, "resolved AI model");
    }
}
