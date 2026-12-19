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

package org.apache.shenyu.plugin.api;

import org.apache.shenyu.plugin.api.utils.HttpToolDispatchGuard;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

/**
 * the shenyu plugin chain.
 */
public interface ShenyuPluginChain {

    /**
     * Delegate to the next {@code WebFilter} in the chain.
     *
     * @param exchange the current server exchange
     * @return {@code Mono<Void>} to indicate when request handling is complete
     */
    Mono<Void> execute(ServerWebExchange exchange);

    /**
     * Create an independent cursor over this request's plugin snapshot from the first plugin.
     * An isolated cursor on a guarded request inherits its dispatch guard.
     * Custom chains must explicitly support internal dispatch rather than sharing a mutable cursor.
     * @return independent chain
     */
    default ShenyuPluginChain fork() {
        throw new UnsupportedOperationException("This plugin chain does not support isolated internal dispatch");
    }

    /**
     * Fork a cursor whose downstream plugins must preserve the bound destination.
     * @param guard request-owned constraint shared with the HTTP transport
     * @return independent cursor
     */
    default ShenyuPluginChain fork(final HttpToolDispatchGuard guard) {
        return fork();
    }
}
