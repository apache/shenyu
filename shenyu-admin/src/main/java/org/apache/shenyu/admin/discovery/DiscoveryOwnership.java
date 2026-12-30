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

package org.apache.shenyu.admin.discovery;

import com.google.common.collect.MapMaker;
import org.apache.shenyu.registry.api.ShenyuInstanceRegisterRepository;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.HashMap;
import java.util.HashSet;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ConcurrentMap;

/**
 * Registration locks and outstanding provider calls in one Admin ownership term.
 * A blocked provider must neither delay demotion nor share a lock with the next term.
 */
final class DiscoveryOwnership {

    private static final Logger LOG = LoggerFactory.getLogger(DiscoveryOwnership.class);

    // The monitor is strongly held while in use; removed discovery ids need no separate lock eviction.
    private final ConcurrentMap<String, Object> registrations = new MapMaker().weakValues().makeMap();

    private final Map<ShenyuInstanceRegisterRepository, Integer> calls = new HashMap<>();

    private final Set<ShenyuInstanceRegisterRepository> retiring = new HashSet<>();

    Object registrationLock(final String discoveryId) {
        return registrations.computeIfAbsent(discoveryId, ignored -> new Object());
    }

    synchronized void retain(final ShenyuInstanceRegisterRepository repository) {
        calls.merge(repository, 1, Integer::sum);
    }

    void release(final ShenyuInstanceRegisterRepository repository) {
        synchronized (this) {
            Integer remaining = calls.compute(repository, (key, count) -> count == 1 ? null : count - 1);
            if (Objects.nonNull(remaining) || !retiring.remove(repository)) {
                return;
            }
        }
        close(repository);
    }

    void retire(final ShenyuInstanceRegisterRepository repository) {
        synchronized (this) {
            if (calls.containsKey(repository)) {
                retiring.add(repository);
                return;
            }
        }
        close(repository);
    }

    private void close(final ShenyuInstanceRegisterRepository repository) {
        try {
            repository.close();
        } catch (RuntimeException ex) {
            LOG.warn("Failed to close discovery repository", ex);
        }
    }
}
