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

package org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation;

import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AiAttemptRoute;

import java.util.Objects;

/**
 * The identity of one upstream attempt, as the tracer sees it.
 *
 * <p>It carries no prompt, no response content, no credential and no raw user
 * identifier. The request snapshot is the trusted one the AI Proxy already
 * built, so a tracer does not need to read the inbound request itself.</p>
 *
 * @param request the trusted request snapshot
 * @param attemptNumber the attempt sequence of this attempt within its logical request
 * @param kind the selection phase that produced this attempt
 * @param route the resolved route of this attempt
 * @param streaming whether the attempt was selected in streaming mode
 */
public record AiAttemptIdentity(AgentRequestContext request, int attemptNumber, AiAttemptEvent.Kind kind,
                                 AiAttemptRoute route, boolean streaming) {

    public AiAttemptIdentity {
        Objects.requireNonNull(request, "request must not be null");
        Objects.requireNonNull(kind, "kind must not be null");
        Objects.requireNonNull(route, "route must not be null");
    }
}
