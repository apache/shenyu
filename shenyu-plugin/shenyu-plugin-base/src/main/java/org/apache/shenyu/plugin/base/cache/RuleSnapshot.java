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

import org.apache.shenyu.common.dto.RuleData;

import java.util.List;
import java.util.Objects;

/**
 * One selector's rule configuration and the index built from it.
 *
 * <p>The index is a derived view of the rule list, so the two must never be
 * published separately. A reader that saw a new index with the old rule list, or
 * the old index with the new rule list, would be given a wrong answer. The list
 * lives in this one immutable object and the index is derived from that list, so
 * the two always agree by construction.
 *
 * <p>The index is built on demand rather than at publication time. A gateway that
 * does not use the index never asks for it, and pays nothing for it; a gateway that
 * uses it builds it once per configuration change, on the first request that needs
 * it. Building it on the request path keeps the cost away from the configuration
 * write path, which every gateway runs whether it uses the index or not.
 *
 * <p>This is the rule-side counterpart of {@link SelectorSnapshot}, and it carries
 * the same guarantee: the list and the index are read together or not at all.
 */
public final class RuleSnapshot {

    /**
     * The selector's rules, in the order they are matched in.
     */
    private final List<RuleData> rules;

    /**
     * The index built from {@link #rules}, or {@code null} until it is built.
     */
    private volatile RuleIndex index;

    private RuleSnapshot(final List<RuleData> rules) {
        this.rules = rules;
    }

    /**
     * A snapshot of a selector's rules. The index is built when it is first asked
     * for.
     *
     * @param rules the selector's rules
     * @return the snapshot
     */
    public static RuleSnapshot of(final List<RuleData> rules) {
        final List<RuleData> safe = Objects.isNull(rules) ? List.of() : List.copyOf(rules);
        return new RuleSnapshot(safe);
    }

    /**
     * The selector's rules, in the order they are matched in.
     *
     * @return the rules
     */
    public List<RuleData> getRules() {
        return rules;
    }

    /**
     * The index built from the rules.
     *
     * <p>The index is built on the first call and kept. It is a pure function of the
     * rule list, so two builds of the same list are equivalent, and a concurrent
     * second build is harmless.
     *
     * @return the index
     */
    public RuleIndex getIndex() {
        RuleIndex current = index;
        if (Objects.isNull(current)) {
            synchronized (this) {
                current = index;
                if (Objects.isNull(current)) {
                    current = RuleIndex.build(rules);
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
