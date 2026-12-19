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
import org.apache.shenyu.plugin.base.match.SelectorRuleMatchObservation;
import org.apache.shenyu.plugin.base.match.SelectorRuleMatchObservation.CacheResolution;
import org.apache.shenyu.plugin.base.match.SelectorRuleMatchObservation.Decision;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;

class PluginObservationMatchingAdapterTest {

    @Test
    void mapsEveryActualMatchingDecisionAndCacheResolution() {
        assertEquals(PluginObservationEvent.Decision.PLUGIN_MISSING, convert(Decision.NO_PLUGIN_DATA,
                CacheResolution.NOT_CONSULTED, CacheResolution.NOT_CONSULTED).decision());
        assertEquals(PluginObservationEvent.Decision.PLUGIN_DISABLED, convert(Decision.PLUGIN_DISABLED,
                CacheResolution.NOT_CONSULTED, CacheResolution.NOT_CONSULTED).decision());
        assertEquals(PluginObservationEvent.Decision.NO_SELECTORS, convert(Decision.NO_SELECTOR,
                CacheResolution.NOT_CONSULTED, CacheResolution.NOT_CONSULTED).decision());
        assertEquals(PluginObservationEvent.Decision.SELECTOR_NEGATIVE_HIT, convert(Decision.NO_SELECTOR,
                CacheResolution.NEGATIVE_HIT, CacheResolution.NOT_CONSULTED).decision());
        assertEquals(PluginObservationEvent.Decision.SELECTOR_MISS, convert(Decision.SELECTOR_UNMATCHED,
                CacheResolution.EVALUATED, CacheResolution.NOT_CONSULTED).decision());
        assertEquals(PluginObservationEvent.Decision.SYNTHETIC_RULE, convert(Decision.SELECTOR_NOT_CONTINUED,
                CacheResolution.POSITIVE_HIT, CacheResolution.NOT_CONSULTED).decision());
        assertEquals(PluginObservationEvent.Decision.NO_RULES, convert(Decision.NO_RULE,
                CacheResolution.POSITIVE_HIT, CacheResolution.NOT_CONSULTED).decision());
        assertEquals(PluginObservationEvent.Decision.RULE_NEGATIVE_HIT, convert(Decision.NO_RULE,
                CacheResolution.POSITIVE_HIT, CacheResolution.NEGATIVE_HIT).decision());
        assertEquals(PluginObservationEvent.Decision.RULE_MISS, convert(Decision.RULE_UNMATCHED,
                CacheResolution.POSITIVE_HIT, CacheResolution.EVALUATED).decision());
        assertEquals(PluginObservationEvent.Decision.NO_ENABLED_FULL_FLOW_RULE, convert(Decision.FULL_FLOW_NO_ENABLED_RULE,
                CacheResolution.NOT_CONSULTED, CacheResolution.NOT_CONSULTED).decision());
        assertEquals(PluginObservationEvent.Decision.FULL_FLOW_RULE, convert(Decision.FULL_FLOW_RULE,
                CacheResolution.NOT_CONSULTED, CacheResolution.NOT_CONSULTED).decision());
        PluginObservationEvent.Matching selected = convert(Decision.SELECTED,
                CacheResolution.POSITIVE_HIT, CacheResolution.EVALUATED);
        assertEquals(PluginObservationEvent.Decision.SELECTED, selected.decision());
        assertEquals(PluginObservationEvent.Cache.POSITIVE_HIT, selected.selectorCache());
        assertEquals(PluginObservationEvent.Cache.MISS, selected.ruleCache());
    }

    private PluginObservationEvent.Matching convert(final Decision decision, final CacheResolution selectorCache,
                                                    final CacheResolution ruleCache) {
        return PluginObservationMatchingAdapter.convert(SelectorRuleMatchObservation.of("fixture", decision,
                "selector-id", "rule-id", false, selectorCache, ruleCache));
    }
}
