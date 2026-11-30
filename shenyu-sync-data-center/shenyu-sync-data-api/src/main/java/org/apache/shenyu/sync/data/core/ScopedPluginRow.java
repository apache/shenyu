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

package org.apache.shenyu.sync.data.core;

import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;

import java.util.Objects;

/** Applies registry-bearing records only to the namespace from which the transport actually read them. */
final class ScopedPluginRow {

    private ScopedPluginRow() {
    }

    static boolean applySnapshot(final PluginDataSubscriber subscriber, final PluginData plugin, final String namespace, final boolean authoritative) {
        if (Objects.isNull(plugin) || !PluginEnum.AI_PROMPT.getName().equals(plugin.getName())) {
            return false;
        }
        if (Objects.nonNull(plugin.getPromptRegistry()) && !Objects.equals(plugin.getNamespaceId(), namespace)) {
            throw new IllegalArgumentException("Prompt registry row does not match the configuration namespace");
        }
        if (authoritative && Objects.nonNull(subscriber)) {
            subscriber.onPluginSnapshotRow(plugin);
            return true;
        }
        return false;
    }
}
