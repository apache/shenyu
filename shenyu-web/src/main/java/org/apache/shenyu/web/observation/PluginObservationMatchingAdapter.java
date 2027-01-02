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

package org.apache.shenyu.web.observation;

import org.apache.shenyu.common.metrics.PluginObservationEvent;
import org.apache.shenyu.plugin.api.observation.PluginObservationContext;
import org.apache.shenyu.plugin.base.match.SelectorRuleMatchObservation;
import org.apache.shenyu.plugin.base.match.SelectorRuleMatchObservation.CacheResolution;
import org.apache.shenyu.plugin.base.match.SelectorRuleMatchObserver;

import java.util.Objects;

/**
 * Bridges actual base-plugin matching decisions into the sampled observation invocation
 * that is currently constructing the plugin, without rerunning predicates or retaining
 * the exchange.
 */
final class PluginObservationMatchingAdapter implements SelectorRuleMatchObserver {

    @Override
    public void onMatchDecision(final SelectorRuleMatchObservation observation) {
        PluginObservationContext.Invocation invocation = PluginObservationContext.current();
        if (Objects.isNull(invocation) || !invocation.acceptsMatching()) {
            return;
        }
        invocation.matching(convert(observation));
    }

    static PluginObservationEvent.Matching convert(final SelectorRuleMatchObservation observation) {
        return new PluginObservationEvent.Matching(observation.getPluginName(), observation.getSelectorId(),
                observation.getRuleId(), decision(observation), cache(observation.getSelectorCache()),
                cache(observation.getRuleCache()));
    }

    private static PluginObservationEvent.Decision decision(final SelectorRuleMatchObservation observation) {
        return switch (observation.getDecision()) {
            case NO_PLUGIN_DATA -> PluginObservationEvent.Decision.PLUGIN_MISSING;
            case PLUGIN_DISABLED -> PluginObservationEvent.Decision.PLUGIN_DISABLED;
            case NO_SELECTOR -> observation.getSelectorCache() == CacheResolution.NEGATIVE_HIT
                    ? PluginObservationEvent.Decision.SELECTOR_NEGATIVE_HIT : PluginObservationEvent.Decision.NO_SELECTORS;
            case SELECTOR_UNMATCHED -> PluginObservationEvent.Decision.SELECTOR_MISS;
            case SELECTOR_NOT_CONTINUED -> PluginObservationEvent.Decision.SYNTHETIC_RULE;
            case NO_RULE -> observation.getRuleCache() == CacheResolution.NEGATIVE_HIT
                    ? PluginObservationEvent.Decision.RULE_NEGATIVE_HIT : PluginObservationEvent.Decision.NO_RULES;
            case RULE_UNMATCHED -> PluginObservationEvent.Decision.RULE_MISS;
            case FULL_FLOW_NO_ENABLED_RULE -> PluginObservationEvent.Decision.NO_ENABLED_FULL_FLOW_RULE;
            case FULL_FLOW_RULE -> PluginObservationEvent.Decision.FULL_FLOW_RULE;
            case SELECTED -> PluginObservationEvent.Decision.SELECTED;
        };
    }

    private static PluginObservationEvent.Cache cache(final CacheResolution resolution) {
        return switch (resolution) {
            case NOT_CONSULTED -> PluginObservationEvent.Cache.NOT_CONSULTED;
            case POSITIVE_HIT -> PluginObservationEvent.Cache.POSITIVE_HIT;
            case NEGATIVE_HIT -> PluginObservationEvent.Cache.NEGATIVE_HIT;
            case EVALUATED -> PluginObservationEvent.Cache.MISS;
        };
    }
}
