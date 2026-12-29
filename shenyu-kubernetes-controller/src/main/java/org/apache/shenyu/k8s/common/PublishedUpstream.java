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

package org.apache.shenyu.k8s.common;

import java.util.Objects;

/**
 * Immutable structured upstream entry published separately from {@code SelectorData.handle}.
 *
 * @param url upstream address, such as {@code host:port} or {@code [ipv6]:port}
 * @param protocol upstream protocol prefix, such as {@code http://} or {@code ws://}
 * @param weight upstream load-balancing weight
 */
public record PublishedUpstream(String url, String protocol, int weight) implements Comparable<PublishedUpstream> {

    /**
     * Create a normalized upstream entry with non-null URL and protocol strings.
     *
     * @param url upstream address, may be null
     * @param protocol upstream protocol prefix, may be null
     * @param weight upstream load-balancing weight
     * @return normalized {@link PublishedUpstream}
     */
    public static PublishedUpstream of(final String url, final String protocol, final int weight) {
        return new PublishedUpstream(
                Objects.requireNonNullElse(url, ""),
                Objects.requireNonNullElse(protocol, ""),
                weight);
    }

    @Override
    public int compareTo(final PublishedUpstream other) {
        int protocolOrder = Objects.requireNonNullElse(protocol, "")
                .compareTo(Objects.requireNonNullElse(other.protocol, ""));
        if (protocolOrder != 0) {
            return protocolOrder;
        }
        int urlOrder = Objects.requireNonNullElse(url, "")
                .compareTo(Objects.requireNonNullElse(other.url, ""));
        if (urlOrder != 0) {
            return urlOrder;
        }
        return Integer.compare(weight, other.weight);
    }
}
