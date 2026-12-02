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

package org.apache.shenyu.plugin.base.revision;

import org.apache.shenyu.common.dto.NamespaceConfigRevision;
import org.apache.shenyu.plugin.base.PreparedRewriteRevision;
import org.apache.shenyu.sync.data.api.NamespaceRevisionSubscriber;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.http.HttpStatus;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.util.Objects;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.function.Supplier;

/**
 * Pins assigned Rewrite configuration for each subscription through the gateway.
 */
public final class NamespaceRevisionRegistry implements NamespaceRevisionSubscriber {

    private static final Logger LOG = LoggerFactory.getLogger(NamespaceRevisionRegistry.class);

    private static final int MAX_GENERATIONS = 8;

    private final RevisionGenerations<PreparedRewriteRevision> generations = new RevisionGenerations<>(MAX_GENERATIONS);

    private final AtomicBoolean missingRevisionLogged = new AtomicBoolean();

    private volatile String namespaceId;

    @Override
    public synchronized void expectNamespaceRevision(final String namespace) {
        if (Objects.isNull(namespace) || namespace.isBlank() || Objects.nonNull(namespaceId) && !namespaceId.equals(namespace)) {
            throw new IllegalArgumentException("A gateway revision store requires one stable namespace");
        }
        namespaceId = namespace;
    }

    @Override
    public void applyNamespaceRevision(final NamespaceConfigRevision revision) {
        generations.apply(namespaceId, revision, old -> PreparedRewriteRevision.prepare(revision, namespaceId, old));
    }

    /**
     * Admit one subscription and release its revision together with the reactive terminal signal.
     * @param exchange gateway exchange
     * @param next execution of the existing plugin chain
     * @return owned publisher
     */
    public Mono<Void> execute(final ServerWebExchange exchange, final Supplier<Mono<Void>> next) {
        if (Objects.isNull(namespaceId)) {
            return next.get();
        }
        return Mono.using(generations::acquire, lease -> {
            if (Objects.isNull(lease.getView())) {
                if (missingRevisionLogged.compareAndSet(false, true)) {
                    LOG.warn("Returning HTTP 503 while this gateway waits for its first valid configuration revision for namespace [{}]", namespaceId);
                }
                exchange.getResponse().setStatusCode(HttpStatus.SERVICE_UNAVAILABLE);
                return exchange.getResponse().setComplete();
            }
            return next.get().contextWrite(context -> context.put(PreparedRewriteRevision.class, lease.getView()));
        }, RevisionGenerations.Lease::close);
    }

    @Override
    public boolean hasActiveNamespaceRevision() {
        return generations.hasActiveView();
    }
}
