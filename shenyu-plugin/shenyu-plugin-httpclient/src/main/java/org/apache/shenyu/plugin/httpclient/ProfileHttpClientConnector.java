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

package org.apache.shenyu.plugin.httpclient;

import org.springframework.http.client.reactive.ClientHttpConnector;
import org.springframework.http.client.reactive.ReactorClientHttpConnector;
import reactor.core.publisher.Mono;
import reactor.netty.http.client.HttpClient;

/**
 * Retain the configured transport and pool while routing every developer retry through Divide admission.
 */
public final class ProfileHttpClientConnector {

    static final String PROFILE_ATTEMPT = ProfileHttpClientConnector.class.getName();

    private ProfileHttpClientConnector() {
    }

    static HttpClient restrict(final HttpClient client) {
        // Native reconnect and redirect sends do not re-enter the gateway's retry or membership checks.
        return client.disableRetry(true).followRedirect(false);
    }

    /**
     * Build a WebClient connector that selects the transport once per subscription.
     * @param client configured Reactor Netty client
     * @return scope-aware connector sharing the existing pool
     */
    public static ClientHttpConnector create(final HttpClient client) {
        ClientHttpConnector ordinary = new ReactorClientHttpConnector(client);
        ClientHttpConnector scoped = new ReactorClientHttpConnector(restrict(client));
        return (method, uri, callback) -> Mono.deferContextual(context ->
                (context.hasKey(PROFILE_ATTEMPT) ? scoped : ordinary).connect(method, uri, callback));
    }
}
