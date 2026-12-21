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

package org.apache.shenyu.admin.scale.monitor.observer;

import org.apache.shenyu.admin.model.entity.ScaleRuleDO;
import org.apache.shenyu.admin.scale.collector.provider.MetricData;

import java.util.List;
import java.util.Objects;

public interface Observer {

    /**
     * Handle a single rule metric update.
     *
     * @param metricData metric sample
     * @param rule scaling rule
     */
    void update(MetricData metricData, ScaleRuleDO rule);

    /**
     * Handle a complete monitoring round of enabled rule observations.
     *
     * @param observations all enabled rule observations for the current tick
     */
    default void updateRound(final List<RuleObservation> observations) {
        if (Objects.isNull(observations)) {
            return;
        }
        for (RuleObservation observation : observations) {
            if (Objects.nonNull(observation) && Objects.nonNull(observation.metricData())) {
                update(observation.metricData(), observation.rule());
            }
        }
    }

    /**
     * Notify the observer that scaling lifecycle has started (arms cold-start grace window).
     */
    default void onScalingStarted() {
    }

    /**
     * Notify the observer that a fixed or time-window policy was applied
     * (arms the scale-down grace window without blocking urgent scale-up).
     */
    default void onExternalScaleApplied() {
    }
}
