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

import org.apache.shenyu.plugin.api.ShenyuPlugin;

import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * Immutable snapshot emitted by {@link ShenyuPluginCatalog} when installed or enabled plugins change.
 *
 * <p>The snapshots describe installed plugin implementations and legacy-ordered enabled plugin
 * references at a point in time. They do not freeze live selector, rule, or plugin data caches.</p>
 */
public final class PluginLifecycleEvent {

    private final Type type;

    private final Set<String> affectedPlugins;

    private final Map<String, ShenyuPlugin> installedPlugins;

    private final List<ShenyuPlugin> enabledPlugins;

    private final long version;

    /**
     * Create a lifecycle event snapshot.
     *
     * @param type             the transition type
     * @param affectedPlugins  plugin names directly affected by this transition
     * @param installedPlugins immutable snapshot of all installed plugins keyed by name
     * @param enabledPlugins   immutable sorted snapshot of enabled legacy plugins
     * @param version          monotonic catalog version
     */
    public PluginLifecycleEvent(final Type type,
                                final Set<String> affectedPlugins,
                                final Map<String, ShenyuPlugin> installedPlugins,
                                final List<ShenyuPlugin> enabledPlugins,
                                final long version) {
        this.type = Objects.requireNonNull(type, "type must not be null");
        this.affectedPlugins = Objects.isNull(affectedPlugins)
                ? Collections.emptySet()
                : Collections.unmodifiableSet(Set.copyOf(affectedPlugins));
        this.installedPlugins = Objects.isNull(installedPlugins)
                ? Collections.emptyMap()
                : Collections.unmodifiableMap(new LinkedHashMap<>(installedPlugins));
        this.enabledPlugins = Objects.isNull(enabledPlugins)
                ? Collections.emptyList()
                : List.copyOf(enabledPlugins);
        this.version = version;
    }

    /**
     * Gets the lifecycle transition type.
     *
     * @return transition type
     */
    public Type getType() {
        return type;
    }

    /**
     * Gets plugin names affected by this transition.
     *
     * @return unmodifiable set of plugin names
     */
    public Set<String> getAffectedPlugins() {
        return affectedPlugins;
    }

    /**
     * Gets the installed plugin catalog snapshot keyed by plugin name.
     *
     * @return unmodifiable map of installed plugins
     */
    public Map<String, ShenyuPlugin> getInstalledPlugins() {
        return installedPlugins;
    }

    /**
     * Gets the sorted snapshot of enabled plugins for legacy execution.
     *
     * @return unmodifiable list of enabled plugins
     */
    public List<ShenyuPlugin> getEnabledPlugins() {
        return enabledPlugins;
    }

    /**
     * Gets the monotonic catalog version for this snapshot.
     *
     * @return catalog version
     */
    public long getVersion() {
        return version;
    }

    /**
     * Authoritative plugin lifecycle transition kinds.
     */
    public enum Type {

        /**
         * Initial catalog construction.
         */
        INITIALIZED,

        /**
         * Extension plugins were added or replaced in the catalog.
         */
        EXTENSION_UPDATED,

        /**
         * Extension plugins were removed from the catalog.
         */
        EXTENSION_REMOVED,

        /**
         * Extension {@code PluginDataHandler} registrations were reconciled after plugin updates.
         */
        HANDLERS_RECONCILED,

        /**
         * A plugin was enabled via configuration sync.
         */
        ENABLED,

        /**
         * A plugin was disabled via configuration sync.
         */
        DISABLED,

        /**
         * A plugin was deleted via configuration sync.
         */
        DELETED,

        /**
         * Legacy plugin ordering changed.
         */
        SORTED
    }
}
