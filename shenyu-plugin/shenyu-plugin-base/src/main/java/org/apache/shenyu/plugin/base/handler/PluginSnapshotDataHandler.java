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

package org.apache.shenyu.plugin.base.handler;

import org.apache.shenyu.common.dto.PluginData;

/** Plugin state that needs an authoritative namespace refresh before accepting ordinary updates. */
public interface PluginSnapshotDataHandler extends PluginDataHandler {

    /**
     * Install a row received through full refresh or reconnect.
     *
     * @param pluginData authoritative plugin data
     */
    void handlerPluginSnapshot(PluginData pluginData);

    /**
     * Revoke this namespace independently of the possibly stale last wire row in the general plugin cache.
     *
     * @param namespaceId namespace from the authoritative connection
     */
    void removePluginSnapshot(String namespaceId);
}
