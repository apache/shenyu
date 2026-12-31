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

package org.apache.shenyu.loadbalancer.cache;

import com.google.common.collect.Lists;
import com.google.common.collect.Maps;
import org.apache.shenyu.common.concurrent.ShenyuThreadFactory;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.config.ShenyuConfig.UpstreamCheck;
import org.apache.shenyu.common.dto.convert.rule.impl.ReadinessProbePolicy;
import org.apache.shenyu.common.utils.Singleton;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.loadbalancer.entity.UpstreamIdentity;

import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.concurrent.ScheduledThreadPoolExecutor;
import java.util.concurrent.ThreadFactory;
import java.util.concurrent.TimeUnit;
import java.util.function.Predicate;
import java.util.stream.Collectors;
import java.util.stream.Stream;

/**
 * this is upstream .
 */
public final class UpstreamCacheManager {

    private static final UpstreamCacheManager INSTANCE = new UpstreamCacheManager();

    // Include unhealthy configured gray nodes so legacy traffic never falls back to ordinary nodes.
    private static final Map<String, Boolean> LEGACY_GRAY_SELECTORS = Maps.newConcurrentMap();

    private final UpstreamLabelCache labelCache = new UpstreamLabelCache();

    private final RegisteredReadiness readiness = new RegisteredReadiness();

    // Routing pools coalesce equal endpoint identities. Keep the latest discovery rows for selectors advertising probes.
    private final Map<String, List<Upstream>> registeredProbeSources = new HashMap<>();

    private UpstreamCheckTask task;

    /**
     * health check parameters.
     */
    private Boolean checkEnable;

    private int poolSize;

    private int checkTimeout;

    private int checkInterval;

    private int healthyThreshold;

    private int unhealthyThreshold;

    /**
     * healthy upstream print parameters.
     */
    private Boolean printEnable;

    private Integer printInterval;

    private UpstreamCacheManager() {
        this(Optional.ofNullable(Singleton.INST.<ShenyuConfig>get(ShenyuConfig.class)).orElseGet(ShenyuConfig::new).getUpstreamCheck());
        scheduleHealthCheck();
    }

    UpstreamCacheManager(final UpstreamCheck upstreamCheck) {
        checkEnable = upstreamCheck.getEnabled();
        poolSize = upstreamCheck.getPoolSize();
        checkTimeout = upstreamCheck.getTimeout();
        healthyThreshold = upstreamCheck.getHealthyThreshold();
        unhealthyThreshold = upstreamCheck.getUnhealthyThreshold();
        checkInterval = upstreamCheck.getInterval();
        printEnable = upstreamCheck.getPrintEnabled();
        printInterval = upstreamCheck.getPrintInterval();
        createTask();
    }

    private void createTask() {
        task = new UpstreamCheckTask(checkInterval, selectorId -> labelCache.refresh(selectorId, task.getHealthySnapshot(selectorId)));
        task.setPoolSize(poolSize);
        task.setCheckTimeout(checkTimeout);
        task.setHealthyThreshold(healthyThreshold);
        task.setUnhealthyThreshold(unhealthyThreshold);
    }

    private void scheduleHealthCheck() {
        if (checkEnable) {
            task.schedule();
            // executor for log print
            if (printEnable) {
                ThreadFactory printFactory = ShenyuThreadFactory.create("upstream-health-print", true);
                new ScheduledThreadPoolExecutor(1, printFactory)
                        .scheduleWithFixedDelay(task::print, printInterval, printInterval, TimeUnit.MILLISECONDS);
            }
        }
    }

    /**
     * Gets instance.
     *
     * @return the instance
     */
    public static UpstreamCacheManager getInstance() {
        return INSTANCE;
    }

    /**
     * Find upstream list by selector id.
     *
     * <p>Returns the read-only snapshot published by the health-check task on
     * configuration and health-state updates, so the request path does not copy
     * the healthy list per lookup. Legacy gray-exclusive selectors instead get a
     * filtered view narrowed to their gray upstreams. Callers must not mutate the
     * returned list either way; elements keep the same shared-instance semantics
     * as before.</p>
     *
     * @param selectorId the selector id
     * @return the healthy upstreams for the selector, or null when it has no entry
     */
    public List<Upstream> findUpstreamListBySelectorId(final String selectorId) {
        List<Upstream> upstreamList = findAllUpstreamListBySelectorId(selectorId);
        if (Objects.isNull(upstreamList) || !Boolean.TRUE.equals(LEGACY_GRAY_SELECTORS.get(selectorId))) {
            return upstreamList;
        }
        return upstreamList.stream().filter(Upstream::isGray).collect(Collectors.toList());
    }

    /**
     * Find all healthy upstreams for rules that select their own label partition.
     * The regular lookup retains the legacy gray-exclusive policy, including for failover.
     *
     * <p>Returns the same read-only snapshot that backs
     * {@link #findUpstreamListBySelectorId} before gray narrowing, so the canary
     * path also avoids a per-request copy. Callers must not mutate the returned
     * list; elements keep the same shared-instance semantics as before.</p>
     *
     * @param selectorId selector identifier
     * @return a read-only snapshot of all healthy upstreams, or null when the selector has no healthy pool
     */
    public List<Upstream> findAllUpstreamListBySelectorId(final String selectorId) {
        return readiness.filter(selectorId, getHealthySnapshot(selectorId));
    }

    /**
     * Observe the read-only healthy pool before selector readiness, labels or gray routing narrow it.
     *
     * @param selectorId selector identifier
     * @return the current healthy snapshot or null if the selector has no published pool
     */
    public List<Upstream> getHealthySnapshot(final String selectorId) {
        return task.getHealthySnapshot(selectorId);
    }

    /**
     * Find a read-only label subset without copying cached matches on the request path.
     * Unregistered predicates (including an old in-flight rule) are filtered without being cached.
     *
     * @param selectorId selector identifier
     * @param labels exact labels that must all match
     * @return a read-only list of matching healthy upstreams, retaining shared upstream identities
     */
    public List<Upstream> findUpstreamListByLabels(final String selectorId, final Map<String, String> labels) {
        List<Upstream> cached = labelCache.get(selectorId, labels);
        return readiness.filter(selectorId, Objects.nonNull(cached) ? cached
                : List.copyOf(UpstreamLabelCache.filter(task.getHealthySnapshot(selectorId), labels)));
    }

    /**
     * Replace an owner's configured label predicates; identical predicates share one subset.
     *
     * @param selectorId selector identifier
     * @param owner rule cache key
     * @param predicates configured label predicates
     */
    public void registerLabelSubsets(final String selectorId, final String owner, final Collection<Map<String, String>> predicates) {
        task.withLock(() -> labelCache.register(selectorId, owner, predicates, task.getHealthyUpstreamListBySelectorId(selectorId)));
    }

    /**
     * Release an owner's predicates when its rule is deleted or no longer uses label routing.
     *
     * @param selectorId selector identifier
     * @param owner rule cache key
     */
    public void unregisterLabelSubsets(final String selectorId, final String owner) {
        if (Objects.isNull(selectorId)) {
            return;
        }
        task.withLock(() -> labelCache.unregister(selectorId, owner, task.getHealthyUpstreamListBySelectorId(selectorId)));
    }

    /**
     * Release selector registrations. An empty discovery snapshot must retain registrations,
     * so this is separate from removing the selector's current upstreams.
     *
     * @param selectorId selector identifier
     */
    public void removeLabelSubsets(final String selectorId) {
        task.withLock(() -> labelCache.remove(selectorId));
    }

    /**
     * Remove by key.
     *
     * @param key the key
     */
    public void removeByKey(final String key) {
        task.withBatch(() -> {
            registeredProbeSources.remove(key);
            readiness.members(key, Stream.empty());
            LEGACY_GRAY_SELECTORS.remove(key);
            task.triggerRemoveAll(key);
        });
    }

    /**
     * Submit discovery changes, preserving the cached instance when its protocol changes.
     *
     * @param selectorId the selector id
     * @param upstreamList the discovery upstream changes
     */
    public void submitDiscovery(final String selectorId, final List<Upstream> upstreamList) {
        task.withBatch(() -> {
            if (Objects.nonNull(upstreamList) && !upstreamList.isEmpty()) {
                refreshDiscoveryProtocols(selectorId, upstreamList);
            }
            doSubmit(selectorId, upstreamList);
        });
    }

    private void refreshDiscoveryProtocols(final String selectorId, final List<Upstream> upstreamList) {
        Map<String, Integer> changesByUrl = new HashMap<>();
        upstreamList.forEach(upstream -> changesByUrl.merge(upstream.getUrl(), 1, Integer::sum));
        Map<String, List<Upstream>> cachedByUrl = new HashMap<>();
        Stream.of(task.getHealthyUpstream(), task.getUnhealthyUpstream())
                .flatMap(pool -> pool.getOrDefault(selectorId, List.of()).stream())
                .forEach(cached -> cachedByUrl.computeIfAbsent(cached.getUrl(), k -> new ArrayList<>()).add(cached));
        upstreamList.stream().filter(Upstream::isStatus).forEach(upstream -> {
            // Explicit additions/deletions and multiple protocols retain their protocol + URL identities.
            List<Upstream> sameUrlCached = cachedByUrl.getOrDefault(upstream.getUrl(), List.of());
            if (changesByUrl.get(upstream.getUrl()) == 1 && sameUrlCached.size() == 1
                    && !Objects.equals(sameUrlCached.get(0).getProtocol(), upstream.getProtocol())) {
                sameUrlCached.get(0).setProtocol(upstream.getProtocol());
            }
        });
    }

    /**
     * Submit .
     *
     * @param selectorId   the selector id
     * @param upstreamList the upstream list
     */
    public void submit(final String selectorId, final List<Upstream> upstreamList) {
        task.withBatch(() -> doSubmit(selectorId, upstreamList));
    }

    /**
     * Apply the namespace's required readiness policies against the existing discovery cache.
     * @param namespace namespace of the Divide plugin
     * @param policies required selector policies
     */
    public void configureReadiness(final String namespace, final Map<String, ReadinessProbePolicy> policies) {
        task.withLock(() -> {
            readiness.configure(namespace, policies);
            policies.keySet().forEach(id -> readiness.members(id, registeredProbeSources.getOrDefault(id, List.of()).stream()));
        });
    }

    /**
     * Recheck the originally selected target before a same-target retry dispatch.
     * @param selectorId selector which made the original selection
     * @param domain originally selected upstream origin
     * @return whether business readiness allows another attempt
     */
    public boolean allowsReadinessRetry(final String selectorId, final String domain) {
        return Objects.isNull(selectorId) || readiness.allowsDomain(selectorId, domain);
    }

    private void doSubmit(final String selectorId, final List<Upstream> upstreamList) {
        List<Upstream> actualUpstreamList = Objects.isNull(upstreamList) ? Lists.newArrayList() : upstreamList;

        // Check if the list is empty first to avoid unnecessary processing
        if (actualUpstreamList.isEmpty()) {
            removeByKey(selectorId);
            return;
        }

        LEGACY_GRAY_SELECTORS.put(selectorId, actualUpstreamList.stream().anyMatch(Upstream::isGray));
        reconcileProbeSources(selectorId, actualUpstreamList);
        initializeUpstreamHealthStatus(actualUpstreamList);

        Predicate<Upstream> admitted = upstream -> !upstream.isDraining() && upstream.isReady();
        Map<Boolean, List<Upstream>> partitionedUpstreams = actualUpstreamList.stream()
                .collect(Collectors.partitioningBy(upstream -> upstream.isStatus() && admitted.test(upstream)));
        final List<Upstream> validUpstreamList = partitionedUpstreams.get(true);
        final List<Upstream> excludedUpstreamList = actualUpstreamList.stream()
                .filter(admitted.negate()).collect(Collectors.toList());
        final List<Upstream> offlineUpstreamList = partitionedUpstreams.get(false).stream()
                .filter(admitted).collect(Collectors.toList());
        List<Upstream> existUpstreamList = task.getHealthyUpstream().getOrDefault(selectorId, Lists.newArrayList());

        removeStaleUpstreams(selectorId, actualUpstreamList, existUpstreamList);
        updateUpstreamMetadata(selectorId, actualUpstreamList, existUpstreamList);
        processOfflineUpstreams(selectorId, offlineUpstreamList, existUpstreamList);
        processValidUpstreams(selectorId, validUpstreamList, existUpstreamList);
        processExcludedUpstreams(selectorId, excludedUpstreamList);
    }

    private void reconcileProbeSources(final String selectorId, final List<Upstream> upstreams) {
        if (upstreams.stream().anyMatch(upstream -> Objects.nonNull(upstream.getReadinessMembership()))) {
            registeredProbeSources.put(selectorId, List.copyOf(upstreams));
        } else {
            registeredProbeSources.remove(selectorId);
        }
        readiness.members(selectorId, upstreams.stream());
    }

    private void removeStaleUpstreams(final String selectorId, final List<Upstream> actualUpstreamList,
                                      final List<Upstream> existUpstreamList) {
        Set<UpstreamIdentity> actualIdentities = actualUpstreamList.stream()
                .map(Upstream::identity)
                .collect(Collectors.toSet());
        for (Upstream existUp : Lists.newArrayList(existUpstreamList)) {
            if (!actualIdentities.contains(existUp.identity())) {
                task.triggerRemoveOne(selectorId, existUp);
                existUpstreamList.remove(existUp);
            }
        }
        List<Upstream> healthyList = task.getHealthyUpstream().get(selectorId);
        if (Objects.nonNull(healthyList)) {
            for (Upstream healthyUp : Lists.newArrayList(healthyList)) {
                if (!actualIdentities.contains(healthyUp.identity())) {
                    task.removeFromMap(task.getHealthyUpstream(), selectorId, healthyUp);
                }
            }
        }
        List<Upstream> unhealthyList = task.getUnhealthyUpstream().get(selectorId);
        if (Objects.nonNull(unhealthyList)) {
            for (Upstream unhealthyUp : Lists.newArrayList(unhealthyList)) {
                if (!actualIdentities.contains(unhealthyUp.identity())) {
                    task.removeFromMap(task.getUnhealthyUpstream(), selectorId, unhealthyUp);
                }
            }
        }
    }

    /**
     * Takes over what Admin reports for the cached instances of both health pools.
     *
     * <p>The status of Admin and the local probe answer different questions, and neither overrides the other: the probe
     * decides in which pool an instance is, and the effective weight is 0 as long as Admin reports the instance offline.
     * An instance that was switched off in Admin therefore does not become selectable by weight because its port answers.
     */
    private void updateUpstreamMetadata(final String selectorId, final List<Upstream> upstreams, final List<Upstream> existingHealthy) {
        Map<UpstreamIdentity, Upstream> existing = new HashMap<>(getCurrentUnhealthyMap(selectorId));
        existingHealthy.forEach(upstream -> existing.put(upstream.identity(), upstream));
        upstreams.forEach(upstream -> {
            Upstream cached = existing.get(upstream.identity());
            if (Objects.nonNull(cached)) {
                cached.setReadinessMembership(upstream.getReadinessMembership());
                cached.setMetadata(Collections.unmodifiableMap(new HashMap<>(upstream.getMetadata())));
                if (!cached.getLabels().equals(upstream.getLabels())) {
                    cached.setLabels(upstream.getLabels());
                    task.markHealthyUpstreamChanged(selectorId);
                }
                cached.setStatus(upstream.isStatus());
                cached.setGray(upstream.isGray());
                cached.setDraining(upstream.isDraining());
                cached.setReady(upstream.isReady());
            }
        });
    }

    private void initializeUpstreamHealthStatus(final List<Upstream> upstreamList) {
        upstreamList.forEach(upstream -> {
            if (!upstream.isHealthCheckEnabled()) {
                upstream.setStatus(true);
                upstream.setHealthy(true);
            }
        });
    }

    private void processOfflineUpstreams(final String selectorId, final List<Upstream> offlineUpstreamList,
                                         final List<Upstream> existUpstreamList) {
        if (!checkEnable) {
            // Without local probes, only a subsequent online update can re-admit an offline node.
            offlineUpstreamList.forEach(upstream -> task.triggerRemoveOne(selectorId, upstream));
            return;
        }
        Map<UpstreamIdentity, Upstream> currentUnhealthyMap = getCurrentUnhealthyMap(selectorId);
        Set<UpstreamIdentity> existUpstreamSet = existUpstreamList.stream().map(Upstream::identity).collect(Collectors.toSet());

        offlineUpstreamList.forEach(offlineUp -> {
            if (existUpstreamSet.contains(offlineUp.identity())) {
                if (currentUnhealthyMap.containsKey(offlineUp.identity()) && offlineUp.isHealthCheckEnabled()) {
                    task.putToMap(task.getUnhealthyUpstream(), selectorId, offlineUp);
                    task.removeFromMap(task.getHealthyUpstream(), selectorId, offlineUp);
                } else {
                    task.triggerRemoveOne(selectorId, offlineUp);
                }
            } else if (offlineUp.isHealthCheckEnabled()) {
                task.putToMap(task.getUnhealthyUpstream(), selectorId, offlineUp);
            }
        });
    }

    private void processExcludedUpstreams(final String selectorId, final List<Upstream> excludedUpstreamList) {
        // A draining or not-ready upstream leaves both health pools, so no new selection
        // returns it and no probe can restore it; it stays in the configured set, and a
        // later sync without the marker re-admits it through the regular paths (#8042).
        excludedUpstreamList.forEach(excludedUp -> task.triggerRemoveOne(selectorId, excludedUp));
    }

    private void processValidUpstreams(final String selectorId, final List<Upstream> validUpstreamList,
                                       final List<Upstream> existUpstreamList) {
        if (validUpstreamList.isEmpty()) {
            return;
        }

        updateExistingUpstreams(validUpstreamList, existUpstreamList);
        updateExistingUpstreams(validUpstreamList, task.getUnhealthyUpstream().getOrDefault(selectorId, List.of()));
        addNewUpstreams(selectorId, validUpstreamList, existUpstreamList);
    }

    private void updateExistingUpstreams(final List<Upstream> validUpstreamList, final List<Upstream> existUpstreamList) {
        Map<UpstreamIdentity, Upstream> existUpstreamMap = existUpstreamList.stream()
            .collect(Collectors.toMap(Upstream::identity, existUp -> existUp, (existing, replacement) -> existing));

        validUpstreamList.forEach(validUp -> {
            Upstream matchedExistUp = existUpstreamMap.get(validUp.identity());
            if (Objects.nonNull(matchedExistUp)) {
                matchedExistUp.setWeight(validUp.getWeight());
                matchedExistUp.setWarmup(validUp.getWarmup());
                matchedExistUp.setHealthCheckEnabled(validUp.isHealthCheckEnabled());
                if (!matchedExistUp.isHealthCheckEnabled()) {
                    matchedExistUp.setHealthy(true);
                }
            }
        });
    }

    private void addNewUpstreams(final String selectorId, final List<Upstream> validUpstreamList,
                                 final List<Upstream> existUpstreamList) {
        Map<UpstreamIdentity, Upstream> currentUnhealthyMap = getCurrentUnhealthyMap(selectorId);

        validUpstreamList.stream()
            .filter(validUp -> !existUpstreamList.contains(validUp))
            .forEach(up -> {
                Upstream prevUnhealthy = currentUnhealthyMap.get(up.identity());
                if (Objects.nonNull(prevUnhealthy)) {
                    task.putToMap(task.getUnhealthyUpstream(), selectorId, up);
                } else {
                    task.triggerAddOne(selectorId, up);
                }
            });
    }

    private Map<UpstreamIdentity, Upstream> getCurrentUnhealthyMap(final String selectorId) {
        List<Upstream> currentUnhealthy = task.getUnhealthyUpstream().get(selectorId);
        return Objects.isNull(currentUnhealthy)
            ? Maps.newConcurrentMap()
            : currentUnhealthy.stream().collect(Collectors.toMap(Upstream::identity, u -> u, (a, b) -> a));
    }
}
