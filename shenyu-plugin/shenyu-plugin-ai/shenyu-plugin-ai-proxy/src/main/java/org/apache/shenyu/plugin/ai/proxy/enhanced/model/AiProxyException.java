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

package org.apache.shenyu.plugin.ai.proxy.enhanced.model;



/**
 * Classified failure exposed by AI layers before or after response emission.
 */
public final class AiProxyException extends RuntimeException {

    private static final long serialVersionUID = 1L;

    private final Kind kind;

    public AiProxyException(final Kind kind, final String message, final Throwable cause) {
        super(message, cause);
        this.kind = kind;
    }

    /**
     * Get the layer failure kind.
     *
     * @return failure kind
     */
    public Kind getKind() {
        return kind;
    }

    /**
     * Layer failure classification.
     */
    public enum Kind {
        /**
         * The request itself is not usable, so the gateway rejects it.
         */
        REQUEST,
        /**
         * The upstream provider or its configuration is unusable, so the gateway cannot
         * obtain an answer from it.
         */
        PROVIDER,
        /**
         * The upstream exchange failed at the transport level.
         */
        TRANSPORT,
        /**
         * The upstream answered in a shape the gateway cannot interpret.
         */
        PROTOCOL,
        /**
         * The upstream content is not usable.
         */
        CONTENT,
        /**
         * The gateway refused the request itself before contacting the upstream, because the
         * request could not be built into an upstream call at all. This is a fault on the
         * gateway side rather than an upstream fault, so it is reported as an internal
         * error, the status the gateway reported for a request it could not build.
         *
         * <p>Only a request that declares no HTTP method at all belongs here. A method that
         * is present but unusable is a malformed destination rather than a missing request,
         * and keeps the bad gateway status the gateway reported for a destination it could
         * not reach.</p>
         */
        LOCAL_REQUEST_REJECTION,
        /**
         * The gateway refused the destination before contacting the upstream, because the
         * destination could not be reached. The destination is where the upstream would
         * have been, so this is reported as a bad gateway, the status the gateway reported
         * for a destination it could not reach.
         *
         * <p>A method that cannot form a request line belongs here as well: the method is
         * part of the address the gateway has to send, so an unusable one is an unusable
         * destination.</p>
         */
        LOCAL_DESTINATION_REJECTION,
        /**
         * The caller lacks a verified tenant identity or a grant for this model.
         */
        ACCESS_DENIED,
        /**
         * No eligible model target is available for this request.
         */
        ROUTE_UNAVAILABLE,
        /**
         * A tenant or model pool denied admission before upstream dispatch.
         */
        ADMISSION
    }
}
