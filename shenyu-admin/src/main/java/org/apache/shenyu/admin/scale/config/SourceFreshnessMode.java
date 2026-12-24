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

package org.apache.shenyu.admin.scale.config;

/**
 * Policy governing how dynamic scale-down evaluates rule-metric source-age probes.
 */
public enum SourceFreshnessMode {

    /**
     * Veto dynamic scale-down when a rule metric has no configured freshness probe or its probe fails or is stale.
     */
    STRICT,

    /**
     * Evaluate configured source-age probes and veto dynamic scale-down on failure or staleness;
     * warn and allow dynamic scale-down when a rule metric has no configured probe.
     */
    BEST_EFFORT,

    /**
     * Skip rule-metric source-age probes; only response timestamp and warning checks apply.
     */
    OFF
}
