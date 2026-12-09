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

package org.apache.shenyu.plugin.base.cache;

import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.loadbalancer.entity.UpstreamIdentity;
import org.apache.shenyu.plugin.base.circuitbreaker.UpstreamCircuitBreaker;

import javax.crypto.KeyGenerator;
import javax.crypto.Mac;
import javax.crypto.SecretKey;
import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;
import java.security.GeneralSecurityException;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.function.BooleanSupplier;
import java.util.function.Predicate;
import java.util.regex.Pattern;

/**
 * Samples successfully applied Divide discovery on this gateway. All retained state is
 * bounded independently of the size of discovery and no request path consults this store.
 */
public final class DivideEligibilityEvidence {

    private static final int MAX_SELECTORS = 16;

    private static final int MAX_ENDPOINTS = 16;

    private static final int MAX_POOL_SCAN = 64;

    private static final int MAX_COMPONENT_LENGTH = 256;

    private static final String UNKNOWN = "UNKNOWN";

    private static final Pattern SCHEME = Pattern.compile("[a-zA-Z][a-zA-Z0-9+.-]*(?:://)?");

    private static final String MAC_ALGORITHM = "HmacSHA256";

    private final String namespace;

    private final UpstreamCircuitBreaker breaker;

    private final SecretKey key;

    private final Map<String, SelectorSample> recent = new LinkedHashMap<>();

    private final Set<String> ambiguousSelectors = new HashSet<>();

    private boolean scopeHistoryIncomplete;

    private boolean coverageLost;

    private volatile Snapshot snapshot = new Snapshot(List.of(), false);

    /**
     * Create the store for the namespace that this gateway synchronizes.
     * @param namespace gateway namespace
     */
    public DivideEligibilityEvidence(final String namespace) {
        this(namespace, UpstreamCircuitBreaker.getInstance());
    }

    /**
     * Create the store using the gateway's configured breaker.
     * @param namespace gateway namespace
     * @param breaker the breaker used for request admission
     */
    public DivideEligibilityEvidence(final String namespace, final UpstreamCircuitBreaker breaker) {
        this.namespace = namespace;
        this.breaker = breaker;
        try {
            key = KeyGenerator.getInstance(MAC_ALGORITHM).generateKey();
        } catch (GeneralSecurityException ex) {
            throw new IllegalStateException("Diagnostic reference generation unavailable", ex);
        }
    }

    /**
     * The breaker observed by this evidence store.
     * @return the gateway's upstream circuit breaker
     */
    public UpstreamCircuitBreaker getBreaker() {
        return breaker;
    }

    /**
     * Apply and publish in the same order, retaining no candidate on failed application.
     * @param appliedNamespace namespace from discovery
     * @param selector selector id from discovery
     * @param endpoints converted membership, or empty on removal
     * @param apply the existing owner operation
     */
    public synchronized void apply(final String appliedNamespace, final String selector, final List<Upstream> endpoints, final Runnable apply) {
        recent.remove(selector);
        publish(true);
        try {
            apply.run();
        } catch (RuntimeException ex) {
            // The owner may have failed after changing part of its state.
            coverageLost = true;
            throw ex;
        }
        if (!endpoints.isEmpty() && validScope(selector)) {
            recent.put(selector, sample(appliedNamespace, selector, endpoints));
            if (recent.size() > MAX_SELECTORS) {
                recent.remove(recent.keySet().iterator().next());
                coverageLost = true;
            }
        } else if (!endpoints.isEmpty()) {
            coverageLost = true;
        }
        publish(coverageLost);
    }

    private void publish(final boolean partial) {
        snapshot = new Snapshot(List.copyOf(recent.values()), partial);
    }

    private SelectorSample sample(final String appliedNamespace, final String selector, final List<Upstream> endpoints) {
        long appliedAt = System.currentTimeMillis();
        if (!validScope(appliedNamespace) || !appliedNamespace.equals(namespace)) {
            if (ambiguousSelectors.size() < MAX_SELECTORS) {
                ambiguousSelectors.add(selector);
            } else if (!ambiguousSelectors.contains(selector)) {
                scopeHistoryIncomplete = true;
            }
        }
        if (scopeHistoryIncomplete || ambiguousSelectors.contains(selector)) {
            return new SelectorSample(selector, null, appliedAt, List.of(), true);
        }
        String selectorRef = reference(appliedNamespace, selector);
        List<Member> members = new ArrayList<>();
        int count = Math.min(endpoints.size(), MAX_ENDPOINTS);
        for (int index = 0; index < count; index++) {
            Upstream upstream = endpoints.get(index);
            if (safeIdentity(upstream)) {
                UpstreamIdentity identity = upstream.identity();
                members.add(new Member(identity, reference(selectorRef, identity.markerKey()), upstream.buildSelectorKey(selector),
                        upstream.isReady(), upstream.isDraining()));
            }
        }
        return new SelectorSample(selector, selectorRef, appliedAt, List.copyOf(members), members.size() < endpoints.size());
    }

    private static boolean validScope(final String value) {
        return Objects.nonNull(value) && value.length() <= MAX_COMPONENT_LENGTH && !value.isBlank();
    }

    private static boolean safeIdentity(final Upstream upstream) {
        if (Objects.isNull(upstream) || !validScope(upstream.getUrl())) {
            return false;
        }
        String url = upstream.getUrl();
        return url.chars().noneMatch(character -> "/@?#".indexOf(character) >= 0 || Character.isISOControl(character))
                && safeProtocol(upstream.getProtocol()) && bounded(upstream.getGroup()) && bounded(upstream.getVersion());
    }

    private static boolean safeProtocol(final String protocol) {
        return Objects.isNull(protocol) || protocol.isEmpty() || (bounded(protocol) && SCHEME.matcher(protocol).matches());
    }

    private static boolean bounded(final String value) {
        return Objects.isNull(value) || value.length() <= MAX_COMPONENT_LENGTH;
    }

    private String reference(final String scope, final String value) {
        try {
            Mac mac = Mac.getInstance(MAC_ALGORITHM);
            mac.init(key);
            byte[] prefix = scope.getBytes(StandardCharsets.UTF_8);
            mac.update(ByteBuffer.allocate(Integer.BYTES).putInt(prefix.length).array());
            mac.update(prefix);
            return HexFormat.of().formatHex(mac.doFinal(value.getBytes(StandardCharsets.UTF_8)));
        } catch (GeneralSecurityException ex) {
            throw new IllegalStateException("Diagnostic reference generation unavailable", ex);
        }
    }

    /**
     * Inspect only bounded samples and stop when the caller's deadline or byte allowance is exhausted.
     * @param shouldStop budget/cancellation notification
     * @param accept receives one immutable redacted row and returns whether the row fits
     * @return true only when the current sample and scans are complete
     */
    public boolean observe(final BooleanSupplier shouldStop, final Predicate<Row> accept) {
        Snapshot observed = snapshot;
        BooleanSupplier interrupted = () -> observed != snapshot || shouldStop.getAsBoolean();
        boolean complete = !observed.partial();
        for (SelectorSample sample : observed.selectors()) {
            if (interrupted.getAsBoolean()) {
                return false;
            }
            if (Objects.isNull(sample.reference())) {
                if (!accept.test(Row.unknownScope(sample.appliedAt()))) {
                    return false;
                }
                complete = false;
                continue;
            }
            List<Upstream> pool = UpstreamCacheManager.getInstance().findAllUpstreamListBySelectorId(sample.selector());
            PoolScan scan = PoolScan.inspect(pool, interrupted);
            if (!emitMembers(sample, scan, interrupted, accept)) {
                return false;
            }
            complete &= !sample.partial() && !scan.partial();
        }
        return complete && !interrupted.getAsBoolean();
    }

    private boolean emitMembers(final SelectorSample sample, final PoolScan scan, final BooleanSupplier interrupted,
                                final Predicate<Row> accept) {
        for (Member member : sample.members()) {
            if (interrupted.getAsBoolean()) {
                return false;
            }
            UpstreamCircuitBreaker.Admission admission = breaker.inspectAdmission(member.breakerKey());
            DiscoveryFacts discovery = new DiscoveryFacts(member.ready(), member.draining(), sample.appliedAt());
            Row row = new Row(sample.reference(), member.reference(), discovery, scan.membership(member.identity()), admission);
            if (interrupted.getAsBoolean() || !accept.test(row)) {
                return false;
            }
        }
        return true;
    }

    private record Member(UpstreamIdentity identity, String reference, String breakerKey, boolean ready, boolean draining) {
    }

    private record SelectorSample(String selector, String reference, long appliedAt, List<Member> members, boolean partial) {
    }

    private record Snapshot(List<SelectorSample> selectors, boolean partial) {
    }

    private record PoolScan(Set<UpstreamIdentity> identities, boolean missing, boolean partial) {

        static PoolScan inspect(final List<Upstream> pool, final BooleanSupplier shouldStop) {
            if (Objects.isNull(pool)) {
                return new PoolScan(Set.of(), true, false);
            }
            Set<UpstreamIdentity> ids = new HashSet<>();
            int limit = Math.min(pool.size(), MAX_POOL_SCAN);
            for (int index = 0; index < limit; index++) {
                if (shouldStop.getAsBoolean()) {
                    return new PoolScan(ids, false, true);
                }
                Upstream upstream = pool.get(index);
                if (safeIdentity(upstream)) {
                    ids.add(upstream.identity());
                }
            }
            return new PoolScan(ids, false, limit < pool.size());
        }

        String membership(final UpstreamIdentity identity) {
            if (missing) {
                return "NO_PUBLISHED_POOL";
            }
            if (identities.contains(identity)) {
                return "IN_POOL";
            }
            return partial ? UNKNOWN : "OUT_OF_POOL";
        }
    }

    /**
     * Applied discovery evidence, independent of local checks and passive failure observations.
     * @param ready synced readiness when the namespace is known
     * @param draining synced drain flag when the namespace is known
     * @param appliedAtEpochMs successful local membership application time
     */
    public record DiscoveryFacts(Boolean ready, Boolean draining, long appliedAtEpochMs) {
    }

    /**
     * One redacted observation. Collection time belongs to the surrounding diagnostic section.
     * @param selectorRef opaque selector reference
     * @param endpointRef opaque selector-scoped endpoint reference
     * @param discovery facts supplied by discovery
     * @param poolMembership observation of this gateway's healthy pool
     * @param breaker observation of this gateway's circuit breaker
     */
    public record Row(String selectorRef, String endpointRef, DiscoveryFacts discovery, String poolMembership,
                      UpstreamCircuitBreaker.Admission breaker) {

        private static Row unknownScope(final long appliedAt) {
            return new Row(null, null, new DiscoveryFacts(null, null, appliedAt), UNKNOWN,
                    new UpstreamCircuitBreaker.Admission(UNKNOWN, 0));
        }
    }
}
