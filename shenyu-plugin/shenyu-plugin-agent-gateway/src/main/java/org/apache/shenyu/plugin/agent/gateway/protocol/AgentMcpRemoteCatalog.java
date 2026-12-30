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

import com.fasterxml.jackson.databind.node.ObjectNode;
import com.google.gson.JsonObject;
import reactor.core.publisher.Mono;

import java.util.Map;
import java.util.Objects;
import java.util.function.Function;

/**
 * Remote catalog port. The implementation owns bounded discovery and generation leases.
 */
public interface AgentMcpRemoteCatalog {

    /**
     * Execute once with a complete immutable catalog generation, releasing on every terminal signal.
     * @param operation request operation, without internal subscriptions or retries
     * @return the single native protocol result
     */
    Mono<ObjectNode> withSnapshot(Function<Snapshot, Mono<ObjectNode>> operation);

    /** Return the closeable request-admission controller owned by this catalog.
     * @return controller implementation
     */
    default AgentMcpResourceAdmission admission() {
        return AgentMcpResourceAdmission.NOOP;
    }

    /** Distinguishes an unavailable catalog from unexpected gateway failures. */
    final class CatalogUnavailableException extends IllegalStateException {

        /** Sanitized message shared by transport and lifecycle failures. */
        public static final String MESSAGE = "Remote catalog unavailable";

        /** HTTP service-unavailable status. */
        public static final int HTTP_STATUS = 503;

        /** Application-level JSON-RPC code for an unavailable catalog. */
        public static final int RPC_CODE = -32023;

        private static final long serialVersionUID = 1L;

        /** Create a sanitized catalog-unavailable failure without target or credential details. */
        public CatalogUnavailableException() {
            super(MESSAGE);
        }
    }

    /**
     * Request-owned view of one pinned generation.
     */
    interface Snapshot {

        /**
         * Return independent remote tool definitions using the exposed names.
         * @return metadata copies; no credentials
         */
        Map<String, ObjectNode> definitions();

        default Map<String, ObjectNode> promptDefinitions() {
            return Map.of();
        }

        default Mono<ObjectNode> getPrompt(final String name, final Map<String, String> arguments, final AgentMcpExecutionContext context) {
            return Mono.error(new SecurityException("Prompt is not available"));
        }

        /**
         * Return request-owned resource metadata for this same pinned generation.
         * @return namespaced resource definitions, empty for tools-only adapters
         */
        default Map<String, ObjectNode> resourceDefinitions() {
            return Map.of();
        }

        /**
         * Read an authorized namespaced resource without changing target generation.
         * @param uri exposed resource identifier
         * @param context trusted resource-specific grants and deadline
         * @return native resource result
         */
        default Mono<ObjectNode> readResource(final String uri, final AgentMcpExecutionContext context) {
            return Mono.error(new SecurityException("Resource is not available"));
        }

        /**
         * Read an authorized namespaced resource, invoking {@code onAttempt} once execution actually starts.
         * Real implementations must override this method to invoke {@code onAttempt} only after authorization
         * and validation pass; the compatibility default delegates without claiming an attempt occurred.
         * @param uri exposed resource identifier
         * @param context trusted resource-specific grants and deadline
         * @param onAttempt callback invoked only when the upstream read begins
         * @return native resource result
         */
        default Mono<ObjectNode> readResource(final String uri, final AgentMcpExecutionContext context, final Runnable onAttempt) {
            Objects.requireNonNull(onAttempt, "onAttempt");
            return readResource(uri, context);
        }

        /**
         * Invoke a permitted exposed name and preserve its native remote result.
         * @param name exposed tool name
         * @param arguments request-private arguments
         * @param context trusted context, not inbound metadata
         * @return native result, preserving business errors
         */
        Mono<ObjectNode> invoke(String name, JsonObject arguments, AgentMcpExecutionContext context);
    }
}
