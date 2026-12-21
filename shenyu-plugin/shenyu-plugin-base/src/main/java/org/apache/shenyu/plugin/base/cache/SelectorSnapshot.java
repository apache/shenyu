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
 * the old index with the new list, would be given a wrong answer. Both views live in
 * this one immutable object, so they always agree.
 */
public final class SelectorSnapshot {

    /**
     * The plugin's selectors, in configuration order.
     */
    private final List<SelectorData> selectors;

    /**
     * The index built from {@link #selectors}.
     */
    private final SelectorIndex index;

    private SelectorSnapshot(final List<SelectorData> selectors, final SelectorIndex index) {
        this.selectors = selectors;
        this.index = index;
    }

    /**
     * A snapshot of a plugin's selectors and the index built from them.
     *
     * @param selectors the plugin's selectors
     * @return the snapshot
     */
    public static SelectorSnapshot of(final List<SelectorData> selectors) {
        final List<SelectorData> safe = Objects.isNull(selectors) ? List.of() : selectors;
        return new SelectorSnapshot(safe, SelectorIndex.build(safe));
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
     * @return the index
     */
    public SelectorIndex getIndex() {
        return index;
    }
}
