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
 * How dynamic scale-down treats Prometheus source scrape freshness.
 */
public enum SourceFreshnessMode {

    /**
     * Veto scale-down whenever source freshness cannot be enforced or verified on a query.
     */
    STRICT,

    /**
     * Enforce source freshness on rule queries that can be rewritten or carry a verified bound,
     * otherwise fall back to the response timestamp check.
     */
    BEST_EFFORT,

    /**
     * Never rewrite queries and skip source-freshness checks; only response timestamps apply.
     */
    OFF
}
