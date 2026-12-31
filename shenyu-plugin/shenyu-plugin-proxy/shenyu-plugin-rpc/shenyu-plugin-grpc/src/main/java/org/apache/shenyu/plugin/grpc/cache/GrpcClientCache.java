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

package org.apache.shenyu.plugin.grpc.cache;

import com.google.common.util.concurrent.ThreadFactoryBuilder;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.plugin.GrpcRegisterConfig;
import org.apache.shenyu.plugin.grpc.client.GrpcClientBuilder;
import org.apache.shenyu.plugin.grpc.client.ShenyuGrpcClient;

import java.time.Duration;
import java.util.Objects;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentMap;
import java.util.concurrent.Executors;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;

/**
 * The Grpc client cache.
 */
public final class GrpcClientCache {
    
    private static final Duration RETIREMENT_GRACE = Duration.ofSeconds(30);

    private static final int MAX_RETIRED_PER_SELECTOR = 2;

    private static final long REAPER_INTERVAL_SECONDS = 1;

    private static final ConcurrentMap<String, ShenyuGrpcClient> CLIENT_CACHE = new ConcurrentHashMap<>();

    private static final GrpcClientRegistry REGISTRY = new GrpcClientRegistry(
            CLIENT_CACHE, GrpcClientBuilder::buildClient, System::nanoTime, RETIREMENT_GRACE, MAX_RETIRED_PER_SELECTOR);

    private static final ScheduledExecutorService REAPER = Executors.newSingleThreadScheduledExecutor(
            new ThreadFactoryBuilder().setDaemon(true).setNameFormat("shenyu-grpc-retirement").build());
    
    static {
        REAPER.scheduleWithFixedDelay(REGISTRY::reap, REAPER_INTERVAL_SECONDS, REAPER_INTERVAL_SECONDS, TimeUnit.SECONDS);
        Runtime.getRuntime().addShutdownHook(new Thread(() -> {
            REAPER.shutdownNow();
            REGISTRY.setEnabled(false);
        }, "shenyu-grpc-retirement-shutdown"));
    }
    
    private GrpcClientCache() {
    }
    
    /**
     * Init client.
     *
     * @param selectorId selectorId
     */
    public static void initGrpcClient(final String selectorId) {
        REGISTRY.init(selectorId);
    }
    
    /**
     * Publish a client with optional creation evidence.
     *
     * @param selectorId selector identifier
     * @param binding verified callback fields
     */
    static void publish(final String selectorId, final GrpcRetirement.Binding binding) {
        REGISTRY.init(selectorId, binding);
    }

    /**
     * Read a client and check observation scope independently of admission.
     *
     * @param selector selected configuration
     * @param source caller's diagnostic context
     * @return current client
     */
    public static ShenyuGrpcClient getGrpcClient(final SelectorData selector, final GrpcRetirement source) {
        return REGISTRY.get(selector.getId(), source, selector.getNamespaceId());
    }

    /**
     * Get the client.
     *
     * @param selectorId selectorId
     * @return ShenyuGrpcClient shenyuGrpcClient
     */
    public static ShenyuGrpcClient getGrpcClient(final String selectorId) {
        return REGISTRY.get(selectorId);
    }
    
    /**
     * Remove client.
     *
     * @param selectorId selectorId
     */
    public static void removeClient(final String selectorId) {
        REGISTRY.remove(selectorId);
    }

    /**
     * Update whether the gRPC plugin can own active clients.
     *
     * @param enabled plugin enablement
     */
    public static void setEnabled(final boolean enabled) {
        REGISTRY.setEnabled(enabled);
    }

    /**
     * Apply configured limits to new admission decisions and retirements.
     *
     * @param config plugin configuration
     */
    public static void configureRetirement(final GrpcRegisterConfig config) {
        Long grace = config.getRetirementGraceMillis();
        Integer limit = config.getMaxRetiredClientsPerSelector();
        REGISTRY.configure(Objects.nonNull(grace) && grace > 0 ? TimeUnit.MILLISECONDS.toNanos(grace) : RETIREMENT_GRACE.toNanos(),
                Objects.nonNull(limit) && limit > 0 ? limit : MAX_RETIRED_PER_SELECTOR);
    }

    /**
     * Retire all active clients and forget pending selectors when the plugin is removed.
     */
    public static void removePlugin() {
        REGISTRY.removePlugin();
    }
}
