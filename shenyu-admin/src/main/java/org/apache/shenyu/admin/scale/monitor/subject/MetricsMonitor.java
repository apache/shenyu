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

package org.apache.shenyu.admin.scale.monitor.subject;

import org.apache.shenyu.admin.model.entity.ScaleRuleDO;
import org.apache.shenyu.admin.scale.collector.PrometheusMetricsProvider;
import org.apache.shenyu.admin.scale.collector.provider.MetricData;
import org.apache.shenyu.admin.scale.config.ScaleControllerMode;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.monitor.observer.Observer;
import org.apache.shenyu.admin.scale.monitor.observer.RuleObservation;
import org.apache.shenyu.admin.scale.monitor.observer.ScaleObserver;
import org.apache.shenyu.admin.scale.monitor.subject.cache.ScaleRuleCache;
import org.apache.shenyu.admin.scale.scaler.DeploymentPodDiscovery;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Component;

import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Objects;
import java.util.Optional;
import java.util.function.BooleanSupplier;
import java.util.function.Predicate;

@Component
public class MetricsMonitor implements Subject {

    private final List<Observer> observers;

    private final PrometheusMetricsProvider metricsProvider;

    private final ScaleRuleCache scaleRuleCache;

    private final ScaleProperties scaleProperties;

    private final DeploymentPodDiscovery podDiscovery;

    public MetricsMonitor(final PrometheusMetricsProvider metricsProvider,
                          final ScaleRuleCache scaleRuleCache,
                          final List<Observer> observers,
                          final ScaleProperties scaleProperties) {
        this(metricsProvider, scaleRuleCache, observers, scaleProperties, Optional.empty());
    }

    @Autowired
    public MetricsMonitor(final PrometheusMetricsProvider metricsProvider,
                          final ScaleRuleCache scaleRuleCache,
                          final List<Observer> observers,
                          final ScaleProperties scaleProperties,
                          final Optional<DeploymentPodDiscovery> podDiscovery) {
        this.metricsProvider = metricsProvider;
        this.scaleRuleCache = scaleRuleCache;
        this.observers = new ArrayList<>(observers);
        this.scaleProperties = scaleProperties;
        this.podDiscovery = podDiscovery.orElse(null);
    }

    @Override
    public void addObserver(final Observer observer) {
        observers.add(observer);
    }

    @Override
    public void removeObserver(final Observer observer) {
        observers.remove(observer);
    }

    @Override
    public void notifyObservers(final MetricData metricData, final ScaleRuleDO rule) {
        for (Observer observer : observers) {
            observer.update(metricData, rule);
        }
    }

    /**
     * Notify scaling observers that scaling lifecycle has started (arms cold-start grace window).
     */
    public void onScalingStarted() {
        for (Observer observer : observers) {
            if (observer instanceof ScaleObserver scaleObserver) {
                scaleObserver.markScalingStarted();
            }
        }
    }

    /**
     * Notify scaling observers that an explicit policy (fixed or time-window) applied a target replica count.
     */
    public void onExternalScaleApplied() {
        for (Observer observer : observers) {
            if (observer instanceof ScaleObserver scaleObserver) {
                scaleObserver.recordExternalScaleUp();
            }
        }
    }

    /**
     * Query all enabled rules for the current monitoring tick and evaluate them holistically.
     */
    public void monitorMetrics() {
        monitorMetrics(null);
    }

    /**
     * Query all enabled rules for the current monitoring tick and evaluate them holistically,
     * fencing the final Kubernetes write with an optional gate.
     *
     * @param writeGate optional gate wrapping the final Kubernetes scale write
     */
    public void monitorMetrics(final Predicate<BooleanSupplier> writeGate) {
        if (!isAdminOwned()) {
            return;
        }
        List<ScaleRuleDO> sortedRules = scaleRuleCache.getAllRules().stream()
                .filter(rule -> Integer.valueOf(1).equals(rule.getStatus()))
                .sorted(Comparator.comparingInt(ScaleRuleDO::getSort))
                .toList();
        if (sortedRules.isEmpty()) {
            return;
        }
        try (DeploymentPodDiscovery.RoundScope ignored = openRoundScope()) {
            List<RuleObservation> observations = new ArrayList<>(sortedRules.size());
            for (ScaleRuleDO rule : sortedRules) {
                MetricData metricData = metricsProvider.getMetricData(rule.getMetricName());
                observations.add(new RuleObservation(rule, metricData));
            }
            notifyScaleObservers(observations, writeGate);
        }
    }

    private void notifyScaleObservers(final List<RuleObservation> observations,
                                      final Predicate<BooleanSupplier> writeGate) {
        for (Observer observer : observers) {
            if (observer instanceof ScaleObserver scaleObserver) {
                if (Objects.nonNull(writeGate)) {
                    scaleObserver.onEvaluationRound(observations, writeGate);
                } else {
                    scaleObserver.onEvaluationRound(observations);
                }
            } else {
                for (RuleObservation observation : observations) {
                    if (Objects.nonNull(observation.metricData())) {
                        observer.update(observation.metricData(), observation.rule());
                    }
                }
            }
        }
    }

    private DeploymentPodDiscovery.RoundScope openRoundScope() {
        return Objects.nonNull(podDiscovery) ? podDiscovery.openRoundScope() : () -> { };
    }

    private boolean isAdminOwned() {
        return Objects.nonNull(scaleProperties)
                && scaleProperties.resolveControllerMode() == ScaleControllerMode.ADMIN;
    }
}
