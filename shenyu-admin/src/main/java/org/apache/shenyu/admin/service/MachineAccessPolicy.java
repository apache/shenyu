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

package org.apache.shenyu.admin.service;

/**
 * Scoped machine authorization for the machine-facing admin endpoints: a machine caller
 * must be a deployment-configured service account holding the capability permission and
 * be a member of the addressed namespace. Reuses the actor/action/namespace policy model
 * of {@link AppAuthAccessPolicy} instead of a parallel token system.
 *
 * <p>Enforcement is opt-in (rollout flag); every check runs at the HTTP entry boundary
 * before work is enqueued asynchronously or a config payload is returned.
 */
public interface MachineAccessPolicy {

    /**
     * Capability permission: registering metadata, URIs, API docs, discovery config,
     * MCP tools and offline notifications for a namespace.
     */
    String PERMISSION_REGISTER = "system:machine:register";

    /**
     * Capability permission: sending instance heartbeats for a namespace.
     */
    String PERMISSION_HEARTBEAT = "system:machine:heartbeat";

    /**
     * Capability permission: fetching and long-polling the configuration of a namespace.
     */
    String PERMISSION_SYNC = "system:machine:sync";

    /**
     * Requires the request-thread caller to hold the register capability on the namespace.
     *
     * @param namespaceId namespace id from the request payload, may be blank
     */
    void requireRegister(String namespaceId);

    /**
     * Requires the request-thread caller to hold the heartbeat capability on the namespace.
     *
     * @param namespaceId namespace id from the request payload, may be blank
     */
    void requireHeartbeat(String namespaceId);

    /**
     * Requires the request-thread caller to hold the sync capability on the namespace.
     *
     * @param namespaceId namespace id from the request parameter, may be blank
     */
    void requireSync(String namespaceId);

    /**
     * Attempts the scoped WebSocket handshake path: when machine authorization is enabled
     * and the handshake carries a dashboard access token, the token is validated like the
     * authentication realm does (identity, enabled, clientId, signature, version), the
     * sync capability and namespace membership are required, and the shared-token legacy
     * check becomes unnecessary.
     *
     * @param accessToken raw dashboard access token carried by the handshake, may be blank
     * @param namespaceId namespace id claimed by the handshake session
     * @return true when the scoped handshake path accepted the request; false when the
     *         legacy shared-token check should run instead (policy disabled or no token)
     */
    boolean tryScopedHandshake(String accessToken, String namespaceId);
}
