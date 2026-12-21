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

package org.apache.shenyu.sync.data.api;

/**
 * Per-instance lifecycle stages separating transport receipt from active graph execution.
 */
public enum GraphSyncStage {

    /**
     * No graph revision has been received for the bound namespace.
     */
    UNINITIALIZED,

    /**
     * A transport channel received graph data, before local application finishes.
     */
    RECEIVED,

    /**
     * Graph configuration was applied locally, still awaiting plugin readiness and compilation.
     */
    APPLIED,

    /**
     * Required installed plugins for the applied graph revision are available.
     */
    PLUGIN_READY,

    /**
     * The candidate graph validated and compiled into an immutable execution plan.
     */
    COMPILED,

    /**
     * The compiled plan has been atomically activated on this gateway instance.
     */
    ACTIVE,

    /**
     * The latest candidate revision failed validation or compilation.
     */
    FAILED
}
