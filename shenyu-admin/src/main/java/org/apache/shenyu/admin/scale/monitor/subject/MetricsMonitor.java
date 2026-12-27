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
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery;
import org.apache.shenyu.admin.scale.monitor.observer.Observer;
import org.apache.shenyu.admin.scale.monitor.observer.RuleObservation;
import org.apache.shenyu.admin.scale.monitor.subject.cache.ScaleRuleCache;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.stereotype.Component;

import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Objects;

/**
 * Monitors enabled scaling rules and dispatches complete tick observations to registered observers.
 */
@Component
public class MetricsMonitor implements Subject {

    private static final Logger LOG = LoggerFactory.getLogger(MetricsMonitor.class);

    private final List<Observer> observers;

    private final PrometheusMetricsProvider metricsProvider;

    private final ScaleRuleCache scaleRuleCache;

    private final ScaleProperties scaleProperties;

    private final DeploymentPodDiscovery podDiscovery;

    public MetricsMonitor(final PrometheusMetricsProvider metricsProvider,
                          final ScaleRuleCache scaleRuleCache,
                          final List<Observer> observers,
                          final ScaleProperties scaleProperties,
                          final DeploymentPodDiscovery podDiscovery) {
        this.metricsProvider = metricsProvider;
        this.scaleRuleCache = scaleRuleCache;
        this.observers = new ArrayList<>(observers);
        this.scaleProperties = Objects.requireNonNull(scaleProperties, "scaleProperties must not be null");
        this.podDiscovery = Objects.requireNonNull(podDiscovery, "podDiscovery must not be null");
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
    public void notifyObservers(final List<RuleObservation> observations) {
        for (Observer observer : observers) {
            observer.updateRound(observations);
        }
    }

    /**
     * Notify registered observers that scaling lifecycle has started (arms cold-start grace window).
     */
    public void onScalingStarted() {
        for (Observer observer : observers) {
            observer.onScalingStarted();
        }
    }

    /**
     * Notify registered observers that a fixed or time-window policy was applied
     * (arms the scale-down grace window without blocking urgent scale-up).
     */
    public void onExternalScaleApplied() {
        for (Observer observer : observers) {
            observer.onExternalScaleApplied();
        }
    }

    /**
     * Query all enabled rules for the current monitoring tick and evaluate them holistically.
     */
    public void monitorMetrics() {
        if (!scaleProperties.isAdminManaged()) {
            return;
        }
        List<ScaleRuleDO> sortedRules = scaleRuleCache.getAllRules().stream()
                .filter(rule -> Integer.valueOf(1).equals(rule.getStatus()))
                .sorted(Comparator.comparingInt(ScaleRuleDO::getSort))
                .toList();
        if (sortedRules.isEmpty()) {
            return;
        }
        List<RuleObservation> observations = new ArrayList<>(sortedRules.size());
        try (DeploymentPodDiscovery.RoundScope ignored = podDiscovery.openRoundScope()) {
            for (ScaleRuleDO rule : sortedRules) {
                MetricData metricData = fetchMetricData(rule.getMetricName());
                observations.add(new RuleObservation(rule, metricData));
            }
            notifyObservers(observations);
        }
    }

    private MetricData fetchMetricData(final String metricName) {
        try {
            return metricsProvider.getMetricData(metricName);
        } catch (Exception ex) {
            LOG.warn("Failed to collect metric {}: {}", metricName, ex.getMessage());
            return null;
        }
    }
}
