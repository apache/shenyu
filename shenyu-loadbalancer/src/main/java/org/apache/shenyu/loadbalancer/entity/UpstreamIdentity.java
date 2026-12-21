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

package org.apache.shenyu.loadbalancer.entity;

import org.apache.shenyu.common.utils.GsonUtils;

import java.util.Objects;

/**
 * Immutable identity of a logical upstream target.
 */
public final class UpstreamIdentity {

    private final String protocol;

    private final String url;

    private final String group;

    private final String version;

    private final String instanceId;

    private final String domain;

    private final String hashKey;

    private final String leastActiveKey;

    private final String markerKey;

    UpstreamIdentity(final String protocol, final String url, final String group, final String version, final String domain) {
        this.protocol = protocol;
        this.url = url;
        this.group = group;
        this.version = version;
        this.domain = domain;
        this.instanceId = null;
        boolean hasVariant = Objects.nonNull(group) || Objects.nonNull(version);
        // the marker serialises the full identity once; the hash ring key only needs its own
        // JSON array when a group or version actually widens the bare address (#8441 review)
        this.markerKey = GsonUtils.getInstance().toJson(new String[]{protocol, url, group, version});
        this.hashKey = hasVariant ? markerKey : url;
        this.leastActiveKey = hasVariant ? GsonUtils.getInstance().toJson(new String[]{domain, group, version}) : domain;
    }

    private UpstreamIdentity(final UpstreamIdentity base, final String instanceId) {
        this.protocol = base.protocol;
        this.url = base.url;
        this.group = base.group;
        this.version = base.version;
        this.domain = base.domain;
        this.instanceId = instanceId;
        this.hashKey = base.hashKey;
        this.leastActiveKey = base.leastActiveKey;
        this.markerKey = Objects.nonNull(instanceId)
                ? GsonUtils.getInstance().toJson(new String[]{protocol, url, group, version, instanceId})
                : GsonUtils.getInstance().toJson(new String[]{protocol, url, group, version});
    }

    UpstreamIdentity withInstanceId(final String targetInstanceId) {
        if (Objects.equals(this.instanceId, targetInstanceId)) {
            return this;
        }
        return new UpstreamIdentity(this, targetInstanceId);
    }

    /**
     * Get the optional backing instance identifier (such as a Kubernetes Pod UID).
     *
     * @return instance identifier, or {@code null} when unspecified
     */
    public String instanceId() {
        return instanceId;
    }

    /**
     * Get the hash ring key, preserving the address key for targets without a group or version.
     * Intentionally address-scoped (excludes {@code instanceId}) so consistent-hash ring placement
     * remains bound to the network address rather than splitting one address across Pod incarnations.
     *
     * @return the hash ring key
     */
    public String hashKey() {
        return hashKey;
    }

    /**
     * A marker serialization that preserves the complete logical identity —
     * protocol, address, group, version, and optional instanceId — even when the hash ring key
     * collapses to the bare address for targets without a group or version.
     *
     * @return the full identity marker
     */
    public String markerKey() {
        return markerKey;
    }

    /**
     * Get the least active key, preserving the domain key for targets without a group or version.
     * Intentionally address-scoped (excludes {@code instanceId}) so least-active tracking stays
     * bound to the target address.
     *
     * @return the least active key
     */
    public String leastActiveKey() {
        return leastActiveKey;
    }

    boolean matches(final String protocol, final String url, final String group, final String version) {
        return Objects.equals(this.protocol, protocol) && Objects.equals(this.url, url)
                && Objects.equals(this.group, group) && Objects.equals(this.version, version);
    }

    @Override
    public boolean equals(final Object o) {
        if (this == o) {
            return true;
        }
        if (Objects.isNull(o) || getClass() != o.getClass()) {
            return false;
        }
        UpstreamIdentity that = (UpstreamIdentity) o;
        return Objects.equals(protocol, that.protocol) && Objects.equals(url, that.url)
                && Objects.equals(group, that.group) && Objects.equals(version, that.version)
                && Objects.equals(instanceId, that.instanceId);
    }

    @Override
    public int hashCode() {
        return Objects.nonNull(instanceId)
                ? Objects.hash(protocol, url, group, version, instanceId)
                : Objects.hash(protocol, url, group, version);
    }
}
