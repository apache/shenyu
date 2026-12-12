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

package org.apache.shenyu.web.handler;

/**
 * Listener notified by {@link ShenyuPluginCatalog} on authoritative plugin lifecycle changes.
 *
 * <p>Secondary executors (such as a future graph executor) register here so both LEGACY and
 * GRAPH observe installation, enable, disable, removal, replacement, and handler reconciliation
 * through one boundary without duplicating plugin instances.</p>
 */
@FunctionalInterface
public interface PluginLifecycleListener {

    /**
     * Handle an authoritative plugin lifecycle transition.
     *
     * @param event immutable snapshot describing the transition
     */
    void onPluginLifecycleChange(PluginLifecycleEvent event);
}
