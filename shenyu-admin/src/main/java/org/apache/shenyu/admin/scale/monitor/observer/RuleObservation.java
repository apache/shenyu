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

/**
 * Result of querying one enabled scaling rule during a monitoring tick.
 * {@code metricData} is {@code null} only when the sample is missing, fails response validation,
 * or throws during collection; stale, future-skewed, and warned samples are retained for observer evaluation.
 *
 * @param rule enabled scale rule
 * @param metricData collected metric sample (including stale or warned samples), or {@code null} when unavailable
 */
public record RuleObservation(ScaleRuleDO rule, MetricData metricData) {
}
