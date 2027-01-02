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

import org.apache.shenyu.common.dto.SelectorData;

import java.util.List;
import java.util.Objects;

/**
 * One plugin's selector configuration and the index built from it.
 *
 * <p>The index is a derived view of the selector list, so the two must never be
 * published separately. A reader that saw a new index with the old selector list, or
 * the old index with the new list, would be given a wrong answer. The list lives in
 * this one immutable object and the index is derived from that list, so the two
 * always agree by construction.
 *
 * <p>The index is built on demand rather than at publication time. A gateway that
 * does not use the index never asks for it, and pays nothing for it; a gateway that
 * uses it builds it once per configuration change, on the first request that needs
 * it. Building it on the request path keeps the cost away from the configuration
 * write path, which every gateway runs whether it uses the index or not.
 */
public final class SelectorSnapshot {

    /**
     * The plugin's selectors, in configuration order.
     */
    private final List<SelectorData> selectors;

    /**
     * The index built from {@link #selectors}, or {@code null} until it is built.
     */
    private volatile SelectorIndex index;

    // Only a frozen bucket can keep this decision across requests. Legacy DTOs remain mutable.
    private final Boolean publishedPathOnly;

    private SelectorSnapshot(final List<SelectorData> selectors, final boolean published) {
        this.selectors = selectors;
        this.publishedPathOnly = published ? MatchCacheEligibility.pathOnlySelectorSet(selectors) : null;
    }

    /**
     * A snapshot of a plugin's selectors. The index is built when it is first asked
     * for.
     *
     * @param selectors the plugin's selectors
     * @return the snapshot
     */
    public static SelectorSnapshot of(final List<SelectorData> selectors) {
        final List<SelectorData> safe = Objects.isNull(selectors) ? List.of() : selectors;
        return new SelectorSnapshot(safe, false);
    }

    static SelectorSnapshot of(final List<SelectorData> selectors, final boolean published) {
        return new SelectorSnapshot(selectors, published);
    }

    /**
     * Check the entire selector bucket, even when the index narrows the request candidates.
     * @return whether selector choice depends on the path alone
     */
    public boolean isPathOnly() {
        return Objects.nonNull(publishedPathOnly) ? publishedPathOnly : MatchCacheEligibility.pathOnlySelectorSet(selectors);
    }

    /**
     * The plugin's selectors, in configuration order.
     *
     * @return the selectors
     */
    public List<SelectorData> getSelectors() {
        return selectors;
    }

    /**
     * The index built from the selectors.
     *
     * <p>The index is built on the first call and kept. It is a pure function of the
     * selector list, so two builds of the same list are equivalent, and a concurrent
     * second build is harmless.
     *
     * @return the index
     */
    public SelectorIndex getIndex() {
        SelectorIndex current = index;
        if (Objects.isNull(current)) {
            synchronized (this) {
                current = index;
                if (Objects.isNull(current)) {
                    current = SelectorIndex.build(selectors);
                    index = current;
                }
            }
        }
        return current;
    }

    /**
     * Whether the index has been built.
     *
     * <p>This is what makes the default-off deployment free: a gateway that does not
     * use the index never asks for it, so it is never built.
     *
     * @return {@code true} when the index has been built
     */
    public boolean isIndexBuilt() {
        return Objects.nonNull(index);
    }
}
