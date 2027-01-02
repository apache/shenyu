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

package org.apache.shenyu.plugin.divide.handler;

import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.base.cache.MetaDataCache;
import org.apache.shenyu.plugin.base.cache.DivideEligibilityEvidence;
import org.apache.shenyu.plugin.base.circuitbreaker.UpstreamCircuitBreaker;
import org.apache.shenyu.plugin.base.handler.AbstractDiscoveryUpstreamDataHandler;
import org.apache.shenyu.plugin.base.utils.UpstreamProps;
import org.apache.shenyu.plugin.divide.DivideProfileRoutes;
import org.springframework.util.ObjectUtils;

import java.sql.Timestamp;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.stream.Collectors;

/**
 * upstreamList data change.
 */
public class DivideUpstreamDataHandler extends AbstractDiscoveryUpstreamDataHandler<Upstream> {

    private final DivideEligibilityEvidence evidence;

    private final DivideProfileRoutes profileRoutes;

    private final UpstreamCircuitBreaker circuitBreaker;

    private final DivideStreamRetirement streamRetirement;

    public DivideUpstreamDataHandler() {
        this(null);
    }

    public DivideUpstreamDataHandler(final DivideEligibilityEvidence evidence) {
        this(evidence, Objects.isNull(evidence) ? UpstreamCircuitBreaker.getInstance() : evidence.getBreaker());
    }

    /**
     * Retire removed upstreams in the same breaker that Divide uses for admission.
     *
     * @param evidence optional diagnostic store
     * @param circuitBreaker the gateway's upstream circuit breaker
     */
    public DivideUpstreamDataHandler(final DivideEligibilityEvidence evidence, final UpstreamCircuitBreaker circuitBreaker) {
        this(evidence, DivideProfileRoutes.DEFAULT, circuitBreaker);
    }

    /**
     * Apply discovery updates to both the namespace profile and the gateway breaker.
     *
     * @param evidence optional diagnostic store
     * @param profileRoutes namespace profile policy
     * @param circuitBreaker the gateway's upstream circuit breaker
     */
    public DivideUpstreamDataHandler(final DivideEligibilityEvidence evidence, final DivideProfileRoutes profileRoutes,
                                     final UpstreamCircuitBreaker circuitBreaker) {
        this(evidence, profileRoutes, circuitBreaker, null);
    }

    /**
     * Apply discovery updates to the namespace profile, gateway breaker, and optional stream retirement policy.
     *
     * @param evidence optional diagnostic store
     * @param profileRoutes namespace profile policy
     * @param circuitBreaker the gateway's upstream circuit breaker
     * @param streamRetirement optional stream retirement coordinator
     */
    public DivideUpstreamDataHandler(final DivideEligibilityEvidence evidence, final DivideProfileRoutes profileRoutes,
                                     final UpstreamCircuitBreaker circuitBreaker, final DivideStreamRetirement streamRetirement) {
        this.evidence = evidence;
        this.profileRoutes = Objects.requireNonNull(profileRoutes);
        this.circuitBreaker = Objects.requireNonNull(circuitBreaker);
        this.streamRetirement = streamRetirement;
    }

    @Override
    public void handlerDiscoveryUpstreamData(final DiscoverySyncData discoverySyncData) {
        if (Objects.isNull(discoverySyncData) || Objects.isNull(discoverySyncData.getSelectorId())) {
            return;
        }
        // A selector may serve both Canary and legacy rules; retain both pools for per-request selection.
        String selector = discoverySyncData.getSelectorId();
        List<Upstream> endpoints = convertUpstreamList(discoverySyncData.getUpstreamDataList());
        String namespace = discoverySyncData.getNamespaceId();
        boolean scoped = Objects.isNull(discoverySyncData.getUpstreamDataList()) || discoverySyncData.getUpstreamDataList().stream()
                .allMatch(member -> Objects.isNull(member.getNamespaceId()) || member.getNamespaceId().equals(namespace));
        String scopeNamespace = scoped ? namespace : null;
        Runnable apply = () -> profileRoutes.applyDiscovery(selector, scopeNamespace, () -> applyMembership(namespace, selector, endpoints));
        if (Objects.isNull(streamRetirement)) {
            apply.run();
        } else {
            streamRetirement.upstreamsUpdated(scopeNamespace, selector, endpoints, apply);
        }
        afterSubmitUpstreamData(selector);
    }

    private void applyMembership(final String namespace, final String selector, final List<Upstream> endpoints) {
        if (Objects.isNull(evidence)) {
            submitUpstreamData(selector, endpoints);
        } else {
            evidence.apply(namespace, selector, endpoints, () -> submitUpstreamData(selector, endpoints));
        }
    }

    @Override
    public String pluginName() {
        return PluginEnum.DIVIDE.getName();
    }

    @Override
    protected List<Upstream> convertUpstreamList(final List<DiscoveryUpstreamData> upstreamList) {
        if (ObjectUtils.isEmpty(upstreamList)) {
            return Collections.emptyList();
        }
        return upstreamList.stream().map(u -> {
            UpstreamProps props = UpstreamProps.parse(u.getProps());
            Map<String, String> metadata = props.toMap();
            Upstream upstream = Upstream.builder()
                    .protocol(u.getProtocol())
                    .url(u.getUrl())
                    .weight(u.getWeight())
                    .warmup(props.getWarmup())
                    .gray(props.isGray())
                    .healthCheckEnabled(props.isHealthCheckEnabled())
                    .draining(props.isDraining())
                    .ready(props.isReady())
                    .instanceId(props.getInstanceId())
                    .status(0 == u.getStatus())
                    .timestamp(Optional.ofNullable(u.getDateCreated()).map(Timestamp::getTime).orElse(System.currentTimeMillis()))
                    .build();
            upstream.setMetadata(metadata);
            upstream.setLabels(props.getLabels());
            return upstream;
        }).collect(Collectors.toList());
    }

    @Override
    protected boolean isGray(final Upstream upstream) {
        return upstream.isGray();
    }

    @Override
    protected void submitUpstreamData(final String selectorId, final List<Upstream> upstreamList) {
        UpstreamCacheManager.getInstance().submitDiscovery(selectorId, upstreamList);
        circuitBreaker.evictRemoved(selectorId, upstreamList);
    }

    @Override
    protected void afterSubmitUpstreamData(final String selectorId) {
        // the update is also need to clean, but there is no way to
        // distinguish between crate and update, so it is always clean
        MetaDataCache.getInstance().clean();
    }

    @Override
    protected void removeUpstreamData(final String selectorId) {
        Runnable clear = () -> profileRoutes.applyDiscovery(selectorId, null, () -> {
            if (Objects.isNull(evidence)) {
                clearUpstreams(selectorId);
            } else {
                evidence.apply(null, selectorId, List.of(), () -> clearUpstreams(selectorId));
            }
        });
        if (Objects.isNull(streamRetirement)) {
            clear.run();
        } else {
            streamRetirement.upstreamsRemoved(selectorId, clear);
        }
    }

    private void clearUpstreams(final String selectorId) {
        UpstreamCacheManager.getInstance().removeByKey(selectorId);
        circuitBreaker.evictRemoved(selectorId, Collections.emptyList());
    }
}
