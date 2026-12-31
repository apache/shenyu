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

package org.apache.shenyu.plugin.base.lifecycle;

import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.plugin.api.ShenyuPlugin;

import java.util.Map;
import java.util.function.BooleanSupplier;

/** Read-only, context-local observations supplied by a resource owner. */
public interface ResourceRetirementSource {

    /**
     * Check the exact identity provider that created this source.
     *
     * @param references expected context
     * @return whether the owner matches
     */
    boolean ownedBy(References references);

    /**
     * Read the stamp changed on scope invalidation or context close.
     *
     * @return current invalidation version
     */
    long invalidationVersion();

    /**
     * Identify the installed plugin by instance identity.
     *
     * @param plugin inventory entry
     * @return anonymous reference or null for a different instance
     */
    String pluginRef(ShenyuPlugin plugin);

    /**
     * Identify a cache row observed by the owning plugin.
     *
     * @param selector selector instance
     * @return anonymous reference or null when unavailable
     */
    SelectorLink selectorLink(SelectorData selector);

    /**
     * Collect bounded, sanitized rows without requesting resource cleanup.
     *
     * @param cancelled collection deadline or cancellation
     * @return coverage and generation observations
     */
    Map<String, Object> snapshot(BooleanSupplier cancelled);

    /** A selector reference can survive ID reuse, so also identify the publishing generation. */
    record SelectorLink(String selectorRef, String generationRef) {
    }

    /** Shared identity and digest rules owned by the diagnostic context. */
    interface References {

        /**
         * Identify a selector within the current boot.
         *
         * @param namespace namespace
         * @param plugin plugin name
         * @param id selector identifier
         * @return anonymous reference or null when unavailable
         */
        String selectorRef(String namespace, String plugin, String id);

        /**
         * Compare a bounded selector field with config-digest.
         *
         * @param handle creation-time selector field
         * @return digest or empty when unavailable
         */
        String handleDigest(String handle);
    }
}
