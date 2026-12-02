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

package org.apache.shenyu.admin.service;

import java.util.function.Supplier;

/**
 * Applies dashboard and namespace permissions to graph operations.
 */
public interface GraphAccessService {

    /** Permission required by graph mutations and the dashboard password policy. */
    String EDIT = "system:graph:edit";

    /**
     * Read a graph while the caller has a continuous membership grant.
     *
     * @param namespaceId graph namespace
     * @param query graph read
     * @param <T> result type
     * @return the authorized result
     */
    <T> T read(String namespaceId, Supplier<T> query);

    /**
     * Hold the caller's membership lock until the graph write commits.
     * Graph reads must see commits made while the permission check waited for that lock.
     *
     * @param namespaceId graph namespace
     * @param command graph mutation
     * @param <T> result type
     * @return the committed result
     */
    <T> T write(String namespaceId, Supplier<T> command);
}
