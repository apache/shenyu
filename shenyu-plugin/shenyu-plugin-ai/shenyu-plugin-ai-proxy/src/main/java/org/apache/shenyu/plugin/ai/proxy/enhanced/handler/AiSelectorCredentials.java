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
import org.apache.shenyu.common.dto.convert.rule.AiModelRoutingPolicy;
import org.apache.shenyu.common.dto.convert.rule.AiProxyHandle;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAi;
import org.apache.shenyu.plugin.ai.proxy.enhanced.routing.AiVirtualModelPool;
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

    synchronized boolean update(final SelectorData selector, final AiProxyHandle handle) {
        Scope key = scope(selector);
        Entry previous = entries.get(key);
        if (Objects.nonNull(previous) && Objects.nonNull(previous.handle.getModelRouting())) {
            AiModelRoutingPolicy prior = previous.handle.getModelRouting();
            AiModelRoutingPolicy incoming = handle.getModelRouting();
            if (superseded(incoming, prior)) {
                return false;
            }
            boolean sameRevision = incoming.revision() == prior.revision();
            boolean enabled = !Boolean.FALSE.equals(selector.getEnabled());
            if (!sameAdmission(previous.handle, handle) || !incoming.proxyKeyIdentities().equals(prior.proxyKeyIdentities())) {
                previous.grants.replace(null);
            } else if (sameRevision && previous.enabled == enabled && Objects.nonNull(previous.routing)) {
                previous.handle = handle;
                return true;
            }
        }
        update(key, handle, !Boolean.FALSE.equals(selector.getEnabled()));
        return true;
    }

    private void update(final Scope scope, final AiProxyHandle handle, final boolean enabled) {
        Entry previous = entries.remove(scope);
        Bound active = retirePending(previous);
        if (closed || Objects.isNull(handle)) {
            retire(active);
            return;
        }
        // Keep the trusted handle for this namespace even when two selectors share an ID.
        AiModelGrants grants = Objects.isNull(previous) ? new AiModelGrants() : previous.grants;
        Entry next = new Entry(handle, enabled, grants);
        entries.put(scope, next);
        if (enabled && !suspendedNamespaces.contains(scope.namespace()) && Objects.nonNull(handle.getModelRouting())) {
            retire(active);
            AiVirtualModelPool previousPool = Objects.isNull(previous) ? null : previous.pool;
            AiModelTargetCredentials candidate = new AiModelTargetCredentials(handle.getModelRouting(), grants.replace(handle.getModelRouting()), previousPool);
            next.pool = candidate.pool();
            prepareRouting(scope, next, candidate);
            return;
        }
        grants.replace(null);
        if (!enabled || suspendedNamespaces.contains(scope.namespace()) || !managed(handle)) {
            retire(active);
            return;
        }
        prepareReplacement(scope, next, active);
    }

    private void prepareRouting(final Scope scope, final Entry next, final AiModelTargetCredentials candidate) {
        try {
            next.task = worker.schedule(() -> {
                try {
                    candidate.prepare(scope.namespace(), scope.selector(), provider);
                    synchronized (this) {
                        if (entries.get(scope) == next && !next.invalidated) {
                            next.routing = candidate;
                        } else {
                            candidate.close();
                        }
                    }
                } catch (RuntimeException error) {
                    LOG.warn("AI model target credential preparation failed");
                }
            });
        } catch (RuntimeException error) {
            LOG.warn("AI model target credential preparation rejected");
        }
    }

    synchronized void invalidateRouting(final SelectorData selector) {
        Entry entry = entries.get(scope(selector));
        if (Objects.nonNull(entry)) {
            entry.grants.replace(null);
            retire(retirePending(entry));
            entry.invalidated = true;
            entry.task = null;
            entry.active = null;
            entry.routing = null;
            entry.pool = null;
        }
    }

    synchronized AiModelTargetCredentials routing(final SelectorData selector, final AiProxyHandle handle) {
        Entry entry = entries.get(scope(selector));
        if (Objects.isNull(entry) || Objects.isNull(entry.routing)) {
            throw AiModelTargetCredentials.unavailable();
        }
        if (!entry.handle.getModelRouting().equals(handle.getModelRouting()) || !sameAdmission(entry.handle, handle)
                || entry.handle.isModelDiscoveryEnabled() != handle.isModelDiscoveryEnabled()) {
            throw AiModelTargetCredentials.unavailable();
        }
        return entry.routing;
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
        revoke(entries.remove(scope(selector)));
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
            revoke(item.getValue());
            return true;
        });
    }

    @Override
    public synchronized void close() {
        closed = true;
        entries.values().forEach(AiSelectorCredentials::revoke);
        entries.clear();
        suspendedNamespaces.clear();
        worker.dispose();
    }

    private static boolean superseded(final AiModelRoutingPolicy incoming, final AiModelRoutingPolicy prior) {
        if (Objects.isNull(incoming) || incoming.revision() < prior.revision()) {
            return true;
        }
        return incoming.revision() == prior.revision() && !incoming.equals(prior);
    }

    private static boolean sameAdmission(final AiProxyHandle first, final AiProxyHandle second) {
        return Boolean.parseBoolean(first.getProxyEnabled()) == Boolean.parseBoolean(second.getProxyEnabled())
                && first.isProxyBearerEnabled() == second.isProxyBearerEnabled();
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
        if (Objects.nonNull(entry.routing)) {
            entry.routing.close();
        }
        return entry.active;
    }

    private static void revoke(final Entry entry) {
        if (Objects.nonNull(entry)) {
            entry.grants.replace(null);
            retire(retirePending(entry));
        }
    }

    private static void retire(final Bound bound) {
        if (Objects.nonNull(bound)) {
            bound.credential().close();
        }
    }

    private record Scope(String namespace, String selector) { }

    private record Bound(OutboundCredentialTarget target, PreparedOutboundCredential credential) { }

    private static final class Entry {

        private AiProxyHandle handle;

        private final boolean enabled;

        private final AiModelGrants grants;

        private boolean invalidated;

        private OutboundCredentialTarget target;

        private Bound active;

        private AiModelTargetCredentials routing;

        private AiVirtualModelPool pool;

        private Disposable task;

        private Entry(final AiProxyHandle handle, final boolean enabled, final AiModelGrants grants) {
            this.grants = grants;
            this.handle = handle;
            this.enabled = enabled;
        }
    }
}
