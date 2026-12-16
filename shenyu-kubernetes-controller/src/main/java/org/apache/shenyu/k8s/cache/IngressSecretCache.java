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

package org.apache.shenyu.k8s.cache;

import com.google.common.collect.Maps;
import org.apache.shenyu.common.exception.ShenyuException;

import java.util.HashSet;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * The cache for tls config.
 */
public final class IngressSecretCache {

    private static final IngressSecretCache INSTANCE = new IngressSecretCache();

    private static final Map<String, Set<String>> INGRESS_DOMAIN_MAP = Maps.newConcurrentMap();

    private static final Map<String, AtomicInteger> DOMAIN_NUMS_MAP = Maps.newConcurrentMap();

    private static final Map<String, Boolean> TLS_DIRTY_MAP = Maps.newConcurrentMap();

    private static final Map<String, String> TLS_REVISION_MAP = Maps.newConcurrentMap();

    private static final Map<String, String> DOMAIN_OWNER_MAP = Maps.newConcurrentMap();

    private IngressSecretCache() {
    }

    /**
     * Get singleton of IngressSecretCache.
     *
     * @return IngressSecretCache
     */
    public static IngressSecretCache getInstance() {
        return INSTANCE;
    }

    /**
     * Put tls domain by ingress.
     *
     * @param namespace namespace
     * @param ingressName name
     * @param domain tls domain
     */
    public void putDomainByIngress(final String namespace, final String ingressName, final String domain) {
        Set<String> set = INGRESS_DOMAIN_MAP.computeIfAbsent(getKey(namespace, ingressName), k -> new HashSet<>());
        set.add(domain);
    }

    /**
     * Put tls domain set by ingress.
     *
     * @param namespace namespace
     * @param ingressName name
     * @param domainSet domain set
     */
    public void putDomainByIngress(final String namespace, final String ingressName, final Set<String> domainSet) {
        INGRESS_DOMAIN_MAP.put(getKey(namespace, ingressName), domainSet);
    }

    /**
     * Get domain set by ingress.
     *
     * @param namespace namespace
     * @param ingressName ingressName
     * @return domain set
     */
    public Set<String> getDomainByIngress(final String namespace, final String ingressName) {
        return INGRESS_DOMAIN_MAP.get(getKey(namespace, ingressName));
    }

    /**
     * Remove domain set by ingress.
     *
     * @param namespace namespace
     * @param ingressName ingressName
     * @return domain set
     */
    public Set<String> removeDomainByIngress(final String namespace, final String ingressName) {
        return INGRESS_DOMAIN_MAP.remove(getKey(namespace, ingressName));
    }

    /**
     * Get and increment the number of the ingress that enables the domain name to take effect.
     *
     * @param domain tls domain
     * @return the previous number of the ingress that enables the domain name to take effect
     */
    public Integer getAndIncrementDomainNums(final String domain) {
        AtomicInteger count = DOMAIN_NUMS_MAP.computeIfAbsent(domain, k -> new AtomicInteger(0));
        return count.getAndIncrement();
    }

    /**
     * Get and decrement the number of the ingress that enables the domain name to take effect.
     *
     * @param domain tls domain
     * @return the previous number of the ingress that enables the domain name to take effect
     */
    public Integer getAndDecrementDomainNums(final String domain) {
        AtomicInteger count = DOMAIN_NUMS_MAP.computeIfAbsent(domain, k -> new AtomicInteger(0));
        if (count.intValue() > 0) {
            return count.getAndDecrement();
        }
        throw new ShenyuException("Decrement when domain ssl counts <= 0, an unknown exception has occurred.");
    }

    /**
     * Mark an Ingress whose referenced Secret changed so its next reconcile refreshes TLS.
     *
     * @param namespace namespace
     * @param ingressName ingress name
     */
    public void markTlsDirty(final String namespace, final String ingressName) {
        TLS_DIRTY_MAP.put(getKey(namespace, ingressName), Boolean.TRUE);
    }

    /**
     * Whether an Ingress is marked for a TLS refresh without clearing the marker.
     *
     * @param namespace namespace
     * @param ingressName ingress name
     * @return true when the marker is set
     */
    public boolean isTlsDirty(final String namespace, final String ingressName) {
        return Boolean.TRUE.equals(TLS_DIRTY_MAP.get(getKey(namespace, ingressName)));
    }

    /**
     * Consume the TLS refresh marker of an Ingress.
     *
     * @param namespace namespace
     * @param ingressName ingress name
     * @return true when the Ingress was marked and the marker is now cleared
     */
    public boolean consumeTlsDirty(final String namespace, final String ingressName) {
        return Boolean.TRUE.equals(TLS_DIRTY_MAP.remove(getKey(namespace, ingressName)));
    }

    /**
     * Claim the provider of a TLS domain for an Ingress.
     *
     * <p>The first Ingress that introduces a domain owns its mapping; another Ingress declaring the
     * same host does not overwrite it. The claim is released when the domain's last reference goes
     * away or when the owning Ingress is deleted.</p>
     *
     * @param domain tls domain
     * @param namespace namespace
     * @param ingressName ingress name
     * @return true when this Ingress owns the domain
     */
    public boolean claimDomain(final String domain, final String namespace, final String ingressName) {
        String owner = namespace + "/" + ingressName;
        String existing = DOMAIN_OWNER_MAP.putIfAbsent(domain, owner);
        return Objects.isNull(existing) || existing.equals(owner);
    }

    /**
     * Release the provider claim of a TLS domain for an Ingress.
     *
     * @param domain tls domain
     * @param namespace namespace
     * @param ingressName ingress name
     */
    public void releaseDomain(final String domain, final String namespace, final String ingressName) {
        DOMAIN_OWNER_MAP.remove(domain, namespace + "/" + ingressName);
    }

    /**
     * Whether an Ingress currently owns the provider of a TLS domain.
     *
     * @param domain tls domain
     * @return true when an Ingress owns the domain
     */
    public boolean hasDomainOwner(final String domain) {
        return DOMAIN_OWNER_MAP.containsKey(domain);
    }

    /**
     * Whether a specific Ingress owns the provider of a TLS domain.
     *
     * @param domain tls domain
     * @param namespace namespace
     * @param ingressName ingress name
     * @return true when this Ingress owns the domain
     */
    public boolean isDomainOwner(final String domain, final String namespace, final String ingressName) {
        return (namespace + "/" + ingressName).equals(DOMAIN_OWNER_MAP.get(domain));
    }

    /**
     * Get the content revision last activated for a domain of an Ingress.
     *
     * @param namespace namespace
     * @param ingressName ingress name
     * @param domain tls domain
     * @return the revision, or null when nothing was activated
     */
    public String getTlsRevision(final String namespace, final String ingressName, final String domain) {
        return TLS_REVISION_MAP.get(getRevisionKey(namespace, ingressName, domain));
    }

    /**
     * Record the content revision activated for a domain of an Ingress.
     *
     * @param namespace namespace
     * @param ingressName ingress name
     * @param domain tls domain
     * @param revision content revision
     */
    public void putTlsRevision(final String namespace, final String ingressName, final String domain, final String revision) {
        TLS_REVISION_MAP.put(getRevisionKey(namespace, ingressName, domain), revision);
    }

    /**
     * Remove the content revision recorded for a domain of an Ingress.
     *
     * @param namespace namespace
     * @param ingressName ingress name
     * @param domain tls domain
     */
    public void removeTlsRevision(final String namespace, final String ingressName, final String domain) {
        TLS_REVISION_MAP.remove(getRevisionKey(namespace, ingressName, domain));
    }

    private String getKey(final String namespace, final String name) {
        return namespace + "-" + name;
    }

    private String getRevisionKey(final String namespace, final String ingressName, final String domain) {
        return namespace + "-" + ingressName + "-" + domain;
    }
}
