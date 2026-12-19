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

package org.apache.shenyu.plugin.base.concurrency;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.dto.convert.rule.concurrency.AdaptiveConcurrencyConfig;
import org.apache.shenyu.common.dto.convert.rule.concurrency.AdaptiveConcurrencyConfig.Mode;
import org.apache.shenyu.common.metrics.AdaptiveConcurrencyMetrics;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.List;
import java.util.Map;
import java.util.NavigableMap;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;
import java.util.concurrent.ConcurrentHashMap;
import java.util.function.LongSupplier;

/**
 * Authoritative registry of adaptive upstream concurrency controllers bound to Divide rules.
 *
 * <p>Only configuration-sync handlers mutate bindings; request-path lookups are strictly read-only
 * so deleted rules can never be resurrected by late exchanges. Multiple rules sharing an explicit
 * group name share one {@link AdaptiveConcurrencyLimiter} while keeping each rule's own
 * {@link Mode} and rejection status code on its {@link RuleBinding}, and group bounds are resolved
 * deterministically by sorted {@code ruleKey}.</p>
 */
public final class AdaptiveConcurrencyRegistry implements AutoCloseable {

    private static final Logger LOG = LoggerFactory.getLogger(AdaptiveConcurrencyRegistry.class);

    private static final String RULE_GROUP_PREFIX = "rule:";

    private static final AdaptiveConcurrencyRegistry INSTANCE =
            new AdaptiveConcurrencyRegistry(System::nanoTime, true, AdaptiveConcurrencyLimiter::randomJitterSeed);

    private final LongSupplier nanoClock;

    private final LongSupplier jitterSeedSupplier;

    private final Object bindLock = new Object();

    private final Map<String, RuleBinding> ruleBindings = new ConcurrentHashMap<>();

    private final Map<String, Set<String>> selectorRules = new ConcurrentHashMap<>();

    private final Map<String, String> ruleSelectors = new ConcurrentHashMap<>();

    private final Map<String, GroupEntry> groups = new ConcurrentHashMap<>();

    private final AdaptiveConcurrencyMetrics metricsRegistration;

    private AdaptiveConcurrencyRegistry(final LongSupplier nanoClock,
                                        final boolean registerMetrics,
                                        final LongSupplier jitterSeedSupplier) {
        this.nanoClock = Objects.requireNonNull(nanoClock, "nanoClock");
        this.jitterSeedSupplier = Objects.requireNonNull(jitterSeedSupplier, "jitterSeedSupplier");
        this.metricsRegistration = registerMetrics ? AdaptiveConcurrencyMetrics.register(this::snapshots) : null;
    }

    /**
     * Get the shared gateway singleton registry.
     *
     * @return the shared registry
     */
    public static AdaptiveConcurrencyRegistry getInstance() {
        return INSTANCE;
    }

    /**
     * Create an isolated registry instance for tests.
     *
     * @param nanoClock monotonic nanosecond clock
     * @param registerMetrics whether to register with global {@link AdaptiveConcurrencyMetrics}
     * @return new standalone registry
     */
    public static AdaptiveConcurrencyRegistry create(final LongSupplier nanoClock, final boolean registerMetrics) {
        return new AdaptiveConcurrencyRegistry(nanoClock, registerMetrics, () -> 0L);
    }

    /**
     * Bind or update a Divide rule's adaptive concurrency configuration.
     *
     * @param ruleKey the rule cache key
     * @param selectorId the owning selector id (may be null)
     * @param config the adaptive concurrency config, or null/disabled to unbind
     */
    public void bindRule(final String ruleKey, final String selectorId, final AdaptiveConcurrencyConfig config) {
        if (StringUtils.isBlank(ruleKey)) {
            return;
        }
        synchronized (bindLock) {
            if (Objects.isNull(config) || !config.isUsable()) {
                unbindRuleLocked(ruleKey);
                return;
            }
            String targetGroup = resolveGroupKey(ruleKey, config);
            RuleBinding previous = ruleBindings.get(ruleKey);
            if (Objects.nonNull(previous) && !previous.groupKey().equals(targetGroup)) {
                detachRuleFromGroupLocked(ruleKey, previous.groupKey());
            }
            GroupEntry entry = groups.computeIfAbsent(targetGroup,
                    key -> new GroupEntry(new AdaptiveConcurrencyLimiter(
                            key, config, nanoClock, jitterSeedSupplier.getAsLong())));
            AdaptiveConcurrencyConfig canonical = entry.putRule(ruleKey, config);
            if (entry.hasConflictingBounds(config)) {
                LOG.warn("Adaptive concurrency group '{}' has multiple rules with differing parameters; "
                        + "applying deterministic config from rule '{}'", targetGroup, entry.canonicalRuleKey());
            }
            entry.limiter.updateConfig(canonical);
            RuleBinding binding = new RuleBinding(ruleKey, targetGroup, entry.limiter,
                    config.resolveMode(), config.getRejectStatusCode());
            ruleBindings.put(ruleKey, binding);
            reindexSelectorLocked(ruleKey, selectorId);
        }
    }

    /**
     * Unbind a single rule and evict its controller when no rules remain attached.
     *
     * @param ruleKey the rule cache key
     */
    public void unbindRule(final String ruleKey) {
        if (StringUtils.isBlank(ruleKey)) {
            return;
        }
        synchronized (bindLock) {
            unbindRuleLocked(ruleKey);
        }
    }

    /**
     * Unbind all rules associated with a removed selector.
     *
     * @param selectorId the removed selector id
     */
    public void unbindSelector(final String selectorId) {
        if (StringUtils.isBlank(selectorId)) {
            return;
        }
        synchronized (bindLock) {
            Set<String> bound = selectorRules.remove(selectorId);
            if (Objects.isNull(bound)) {
                return;
            }
            for (String ruleKey : List.copyOf(bound)) {
                unbindRuleLocked(ruleKey);
            }
        }
    }

    /**
     * Read-only lookup of a rule's active binding on the request hot path.
     *
     * @param ruleKey the rule cache key
     * @return the active binding, or null when disabled or unbound
     */
    public RuleBinding findBinding(final String ruleKey) {
        return Objects.isNull(ruleKey) ? null : ruleBindings.get(ruleKey);
    }

    /**
     * Current number of live group controllers in this registry.
     *
     * @return active group count
     */
    public int activeGroupCount() {
        return groups.size();
    }

    /**
     * Collect snapshots for all live groups in this registry.
     *
     * @return immutable snapshot list
     */
    public List<AdaptiveConcurrencyMetrics.Snapshot> snapshots() {
        return groups.values().stream()
                .map(entry -> entry.limiter.snapshot())
                .toList();
    }

    /**
     * Remove all bindings and controllers (intended for test teardown).
     */
    public void clear() {
        synchronized (bindLock) {
            ruleBindings.clear();
            selectorRules.clear();
            ruleSelectors.clear();
            groups.clear();
        }
    }

    @Override
    public void close() {
        clear();
        if (Objects.nonNull(metricsRegistration)) {
            metricsRegistration.close();
        }
    }

    private void reindexSelectorLocked(final String ruleKey, final String selectorId) {
        String targetSelector = StringUtils.isNotBlank(selectorId) ? selectorId : null;
        String previousSelector = Objects.nonNull(targetSelector)
                ? ruleSelectors.put(ruleKey, targetSelector)
                : ruleSelectors.remove(ruleKey);
        if (Objects.nonNull(previousSelector) && !Objects.equals(previousSelector, targetSelector)) {
            detachFromSelectorLocked(ruleKey, previousSelector);
        }
        if (Objects.nonNull(targetSelector)) {
            selectorRules.computeIfAbsent(targetSelector, ignored -> ConcurrentHashMap.newKeySet()).add(ruleKey);
        }
    }

    private void unbindRuleLocked(final String ruleKey) {
        RuleBinding removed = ruleBindings.remove(ruleKey);
        if (Objects.isNull(removed)) {
            return;
        }
        detachRuleFromGroupLocked(ruleKey, removed.groupKey());
        String previousSelector = ruleSelectors.remove(ruleKey);
        if (Objects.nonNull(previousSelector)) {
            detachFromSelectorLocked(ruleKey, previousSelector);
        }
    }

    private void detachFromSelectorLocked(final String ruleKey, final String selectorId) {
        Set<String> keys = selectorRules.get(selectorId);
        if (Objects.nonNull(keys)) {
            keys.remove(ruleKey);
            if (keys.isEmpty()) {
                selectorRules.remove(selectorId);
            }
        }
    }

    private void detachRuleFromGroupLocked(final String ruleKey, final String groupKey) {
        GroupEntry entry = groups.get(groupKey);
        if (Objects.isNull(entry)) {
            return;
        }
        AdaptiveConcurrencyConfig remaining = entry.removeRule(ruleKey);
        if (Objects.isNull(remaining)) {
            groups.remove(groupKey);
        } else {
            entry.limiter.updateConfig(remaining);
        }
    }

    private static String resolveGroupKey(final String ruleKey, final AdaptiveConcurrencyConfig config) {
        return StringUtils.isNotBlank(config.getGroup()) ? config.getGroup() : RULE_GROUP_PREFIX + ruleKey;
    }

    /**
     * Per-rule binding preserving rule-scoped mode and rejection status while sharing group state.
     *
     * @param ruleKey the rule key
     * @param groupKey the effective concurrency group key
     * @param limiter the shared limiter instance
     * @param mode the rule's own execution mode (OBSERVE or ENFORCE)
     * @param rejectStatusCode the rule's configured rejection HTTP status code
     */
    public record RuleBinding(
            String ruleKey,
            String groupKey,
            AdaptiveConcurrencyLimiter limiter,
            Mode mode,
            int rejectStatusCode) {

        /**
         * Acquire a permit using this rule's own execution mode.
         *
         * @return active permit, or null if rejected in ENFORCE mode
         */
        public AdaptiveConcurrencyPermit tryAcquire() {
            return limiter.tryAcquire(mode);
        }
    }

    private static final class GroupEntry {

        private final AdaptiveConcurrencyLimiter limiter;

        private final NavigableMap<String, AdaptiveConcurrencyConfig> ruleConfigs = new TreeMap<>();

        private GroupEntry(final AdaptiveConcurrencyLimiter limiter) {
            this.limiter = limiter;
        }

        private AdaptiveConcurrencyConfig putRule(final String ruleKey, final AdaptiveConcurrencyConfig config) {
            ruleConfigs.put(ruleKey, config);
            return ruleConfigs.firstEntry().getValue();
        }

        private AdaptiveConcurrencyConfig removeRule(final String ruleKey) {
            ruleConfigs.remove(ruleKey);
            return ruleConfigs.isEmpty() ? null : ruleConfigs.firstEntry().getValue();
        }

        private String canonicalRuleKey() {
            return ruleConfigs.firstKey();
        }

        private boolean hasConflictingBounds(final AdaptiveConcurrencyConfig incoming) {
            if (ruleConfigs.size() <= 1) {
                return false;
            }
            AdaptiveConcurrencyConfig canonical = ruleConfigs.firstEntry().getValue();
            return limitsDiffer(canonical, incoming)
                    || windowDiffers(canonical, incoming)
                    || tuningDiffers(canonical, incoming);
        }

        private static boolean limitsDiffer(final AdaptiveConcurrencyConfig canonical,
                                            final AdaptiveConcurrencyConfig incoming) {
            return canonical.getMinLimit() != incoming.getMinLimit()
                    || canonical.getMaxLimit() != incoming.getMaxLimit()
                    || canonical.resolveInitialLimit() != incoming.resolveInitialLimit();
        }

        private static boolean windowDiffers(final AdaptiveConcurrencyConfig canonical,
                                             final AdaptiveConcurrencyConfig incoming) {
            return canonical.getSamplingIntervalMillis() != incoming.getSamplingIntervalMillis()
                    || canonical.getMinSamples() != incoming.getMinSamples()
                    || canonical.getProbeIntervalWindows() != incoming.getProbeIntervalWindows();
        }

        private static boolean tuningDiffers(final AdaptiveConcurrencyConfig canonical,
                                             final AdaptiveConcurrencyConfig incoming) {
            return tuningThresholdDiffers(canonical, incoming)
                    || Double.compare(canonical.getBackoffRatio(), incoming.getBackoffRatio()) != 0
                    || Double.compare(canonical.getDropRatioThreshold(), incoming.getDropRatioThreshold()) != 0;
        }

        private static boolean tuningThresholdDiffers(final AdaptiveConcurrencyConfig canonical,
                                                      final AdaptiveConcurrencyConfig incoming) {
            return canonical.getAlpha() != incoming.getAlpha()
                    || canonical.getBeta() != incoming.getBeta();
        }
    }
}
