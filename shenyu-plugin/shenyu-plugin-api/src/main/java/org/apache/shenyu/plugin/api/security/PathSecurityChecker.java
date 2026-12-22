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

package org.apache.shenyu.plugin.api.security;

import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

/**
 * Checks whether a candidate request path may continue through the gateway.
 */
public interface PathSecurityChecker {

    /**
     * Check the candidate path against the current security configuration.
     *
     * @param exchange the current server exchange
     * @param path the candidate raw path to check
     * @return {@code true} when the path is allowed; {@code false} when it is denied and the
     *         rejection response has already been written to the exchange
     */
    Mono<Boolean> check(ServerWebExchange exchange, String path);
}
