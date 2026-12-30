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

package org.apache.shenyu.admin.service.impl;

import com.github.benmanes.caffeine.cache.Caffeine;
import com.github.benmanes.caffeine.cache.LoadingCache;
import org.apache.shenyu.admin.config.properties.MachineAuthProperties;
import org.apache.shenyu.admin.service.NamespaceUserService;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.stereotype.Component;

import java.time.Duration;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

/**
 * Bounded short-TTL cache of per-user namespace memberships used by the machine access
 * policy. Lookups are immutable snapshots; a failed load yields an empty index so a
 * backend outage can never widen access. Membership mutations evict explicitly.
 */
@Component
public class MachineMembershipCache {

    private final LoadingCache<String, List<String>> cache;

    public MachineMembershipCache(final MachineAuthProperties properties,
                                  final ObjectProvider<NamespaceUserService> namespaceUserServiceProvider) {
        // the provider breaks the construction cycle NamespaceUserServiceImpl -> this cache -> NamespaceUserService
        this.cache = Caffeine.newBuilder()
                .maximumSize(properties.getCacheMaximumSize())
                .expireAfterWrite(Duration.ofSeconds(properties.getCacheTtlSeconds()))
                .build(userId -> {
                    try {
                        return Collections.unmodifiableList(new ArrayList<>(namespaceUserServiceProvider.getObject().listNamespaceIdByUserId(userId)));
                    } catch (Exception e) {
                        // fail closed: a broken membership lookup denies instead of admitting
                        return Collections.emptyList();
                    }
                });
    }

    /**
     * Returns the immutable namespace membership index of the user.
     *
     * @param userId caller user id
     * @return the namespace ids of the user, never null
     */
    public List<String> namespacesOf(final String userId) {
        try {
            return cache.get(userId);
        } catch (Exception e) {
            // fail closed: a broken membership lookup denies instead of admitting
            return Collections.emptyList();
        }
    }

    /**
     * Evicts the cached membership index of the user after a membership change.
     *
     * @param userId caller user id
     */
    public void evict(final String userId) {
        cache.invalidate(userId);
    }
}
