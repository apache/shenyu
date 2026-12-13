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

import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.AiProxyHandle;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAi;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyConfigValidator;
import org.apache.shenyu.plugin.api.credential.OutboundCredentialProvider;
import org.apache.shenyu.plugin.api.credential.OutboundCredentialTarget;
import org.apache.shenyu.plugin.api.credential.OutboundCredentialTarget.Capability;
import org.apache.shenyu.plugin.api.credential.PreparedOutboundCredential;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import reactor.core.Disposable;
import reactor.core.scheduler.Scheduler;
import reactor.core.scheduler.Schedulers;

import java.net.URI;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/** Configuration-owned AI credential generations. Snapshot publication never waits for secret-store I/O. */
public final class AiSelectorCredentials implements AutoCloseable {

    private static final Logger LOG = LoggerFactory.getLogger(AiSelectorCredentials.class);

    private static final int MAX_QUEUED_PREPARATIONS = 128;

    private static final String UNAVAILABLE = "AI selector credential is unavailable";

    private final Map<Scope, Entry> entries = new HashMap<>();

    private final Set<String> suspendedNamespaces = new HashSet<>();

    private final OutboundCredentialProvider provider;

    private final Scheduler worker;

    private boolean closed;

    /**
     * Own the configuration worker, but leave the provider and HTTP client under their respective owners.
     * @param provider source for independently verifying the configured binding
     */
    public AiSelectorCredentials(final OutboundCredentialProvider provider) {
        this.provider = Objects.requireNonNull(provider);
        this.worker = Schedulers.newBoundedElastic(1, MAX_QUEUED_PREPARATIONS, "shenyu-ai-credential");
    }

    /**
     * Determine if the trusted selector has opted into managed credentials, including incomplete attempts.
     * @param handle selector handle
     * @return whether an inline key must not be used
     */
    public static boolean managed(final AiProxyHandle handle) {
        return Objects.nonNull(handle) && (Objects.nonNull(handle.getCredentialRef()) || Objects.nonNull(handle.getCredentialVersion()));
    }

    synchronized void update(final SelectorData selector, final AiProxyHandle handle) {
        update(scope(selector), handle, !Boolean.FALSE.equals(selector.getEnabled()));
    }

    private void update(final Scope scope, final AiProxyHandle handle, final boolean enabled) {
        Entry previous = entries.remove(scope);
        Bound active = retirePending(previous);
        if (closed || Objects.isNull(handle)) {
            retire(active);
            return;
        }
        // Keep the trusted handle for this namespace even when two selectors share an ID.
        Entry next = new Entry(handle, enabled);
        entries.put(scope, next);
        if (!enabled || suspendedNamespaces.contains(scope.namespace()) || !managed(handle)) {
            retire(active);
            return;
        }
        prepareReplacement(scope, next, active);
    }

    private void prepareReplacement(final Scope scope, final Entry next, final Bound active) {
        try {
            next.target = target(scope, next.handle);
            if (Objects.nonNull(active) && next.target.sameAuthority(active.target())) {
                next.active = active;
            } else {
                retire(active);
            }
            if (Objects.isNull(next.active) || !next.target.equals(next.active.target())) {
                next.task = worker.schedule(() -> prepare(scope, next));
            }
        } catch (RuntimeException error) {
            if (Objects.isNull(next.target)) {
                retire(active);
            }
            LOG.warn("AI selector credential preparation rejected");
        }
    }

    private static OutboundCredentialTarget target(final Scope scope, final AiProxyHandle handle) {
        if (!OpenAi.NAME.equalsIgnoreCase(handle.getProvider()) || Objects.nonNull(handle.getApiKey()) && !handle.getApiKey().isBlank()
                || Boolean.parseBoolean(handle.getProxyEnabled())) {
            throw new IllegalArgumentException(UNAVAILABLE);
        }
        URI endpoint = AiProxyConfigValidator.parseBaseUrl(handle.getBaseUrl());
        return new OutboundCredentialTarget(Capability.AI_OPENAI, scope.namespace(), scope.selector(), endpoint,
                handle.getCredentialRef(), handle.getCredentialVersion());
    }

    private void prepare(final Scope scope, final Entry entry) {
        PreparedOutboundCredential candidate = null;
        try {
            candidate = provider.prepare(entry.target);
            try (PreparedOutboundCredential.Lease ignored = candidate.acquire(entry.target)) {
                synchronized (this) {
                    if (entries.get(scope) == entry) {
                        retire(entry.active);
                        entry.active = new Bound(entry.target, candidate);
                        candidate = null;
                    }
                }
            }
        } catch (RuntimeException error) {
            LOG.warn("AI selector credential preparation failed");
        } finally {
            if (Objects.nonNull(candidate)) {
                candidate.close();
            }
        }
    }

    synchronized AiProxyHandle handle(final SelectorData selector) {
        Entry entry = entries.get(scope(selector));
        return Objects.isNull(entry) ? null : entry.handle;
    }

    synchronized PreparedOutboundCredential.Lease acquire(final SelectorData selector, final AiProxyHandle handle, final String providerName, final String baseUrl) {
        Entry entry = entries.get(scope(selector));
        if (Objects.isNull(entry) || entry.handle != handle || Objects.isNull(entry.active)) {
            throw new IllegalStateException(UNAVAILABLE);
        }
        OutboundCredentialTarget requested = entry.target;
        if (!OpenAi.NAME.equalsIgnoreCase(providerName) || !requested.endpoint().toString().equals(baseUrl)
                || !requested.reference().equals(handle.getCredentialRef()) || !requested.version().equals(handle.getCredentialVersion())) {
            throw new IllegalStateException(UNAVAILABLE);
        }
        return entry.active.credential().acquire(entry.active.target());
    }

    synchronized void remove(final SelectorData selector) {
        retire(retirePending(entries.remove(scope(selector))));
    }

    synchronized void suspendNamespace(final String namespace) {
        if (suspendedNamespaces.add(namespace)) {
            reconfigure(namespace);
        }
    }

    synchronized void resumeNamespace(final String namespace) {
        if (suspendedNamespaces.remove(namespace)) {
            reconfigure(namespace);
        }
    }

    private void reconfigure(final String namespace) {
        for (Scope scope : new ArrayList<>(entries.keySet())) {
            if (Objects.equals(namespace, scope.namespace())) {
                Entry entry = entries.get(scope);
                update(scope, entry.handle, entry.enabled);
            }
        }
    }

    synchronized void removeNamespace(final String namespace) {
        suspendedNamespaces.remove(namespace);
        entries.entrySet().removeIf(item -> {
            if (!Objects.equals(namespace, item.getKey().namespace())) {
                return false;
            }
            retire(retirePending(item.getValue()));
            return true;
        });
    }

    @Override
    public synchronized void close() {
        closed = true;
        entries.values().forEach(entry -> retire(retirePending(entry)));
        entries.clear();
        suspendedNamespaces.clear();
        worker.dispose();
    }

    private static Scope scope(final SelectorData selector) {
        return new Scope(selector.getNamespaceId(), selector.getId());
    }

    private static Bound retirePending(final Entry entry) {
        if (Objects.isNull(entry)) {
            return null;
        }
        if (Objects.nonNull(entry.task)) {
            entry.task.dispose();
        }
        return entry.active;
    }

    private static void retire(final Bound bound) {
        if (Objects.nonNull(bound)) {
            bound.credential().close();
        }
    }

    private record Scope(String namespace, String selector) { }

    private record Bound(OutboundCredentialTarget target, PreparedOutboundCredential credential) { }

    private static final class Entry {

        private final AiProxyHandle handle;

        private final boolean enabled;

        private OutboundCredentialTarget target;

        private Bound active;

        private Disposable task;

        private Entry(final AiProxyHandle handle, final boolean enabled) {
            this.handle = handle;
            this.enabled = enabled;
        }
    }
}
