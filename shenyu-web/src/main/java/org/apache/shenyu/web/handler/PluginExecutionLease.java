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
 * Resource lease pinning extension plugin class loaders while an execution is active.
 *
 * <p>Implementations must be idempotent so repeated {@link #close()} calls on terminal
 * reactive signals are safe.</p>
 */
@FunctionalInterface
public interface PluginExecutionLease extends AutoCloseable {

    /**
     * Shared no-op lease used when no dynamically unloadable plugin class loaders participate.
     */
    PluginExecutionLease NOOP = () -> { };

    /**
     * Release the lease. Safe to invoke more than once.
     */
    @Override
    void close();
}
