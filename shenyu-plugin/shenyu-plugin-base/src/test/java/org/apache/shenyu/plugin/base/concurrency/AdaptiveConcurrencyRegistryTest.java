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

package org.apache.shenyu.plugin.base.concurrency;

import org.apache.shenyu.common.dto.convert.rule.concurrency.AdaptiveConcurrencyConfig;
import org.apache.shenyu.common.dto.convert.rule.concurrency.AdaptiveConcurrencyConfig.Mode;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;

/**
 * Tests for {@link AdaptiveConcurrencyRegistry}.
 */
public final class AdaptiveConcurrencyRegistryTest {

    @Test
    void testSharedGroupPreservesPerRuleModeAndDeterministicBounds() {
        try (AdaptiveConcurrencyRegistry registry = AdaptiveConcurrencyRegistry.create(System::nanoTime, false)) {
            AdaptiveConcurrencyConfig observeCfg = config(Mode.OBSERVE, "orders", 2, 10, 4);
            AdaptiveConcurrencyConfig enforceCfg = config(Mode.ENFORCE, "orders", 5, 50, 10);
            observeCfg.setAlpha(4);
            observeCfg.setBackoffRatio(0.7d);

            // Bind in reverse key order: rule-b first, rule-a second; canonical rule-a must win deterministically.
            registry.bindRule("rule-b", "sel-1", enforceCfg);
            registry.bindRule("rule-a", "sel-1", observeCfg);

            AdaptiveConcurrencyRegistry.RuleBinding bindingA = registry.findBinding("rule-a");
            AdaptiveConcurrencyRegistry.RuleBinding bindingB = registry.findBinding("rule-b");
            assertNotNull(bindingA);
            assertNotNull(bindingB);
            assertSame(bindingA.limiter(), bindingB.limiter());
            assertEquals(1, registry.activeGroupCount());
            assertEquals(Mode.OBSERVE, bindingA.mode());
            assertEquals(Mode.ENFORCE, bindingB.mode());
            // Deterministic canonical config comes from rule-a regardless of registration order (initialLimit=4).
            assertEquals(4, bindingA.limiter().getLimit());

            // Fill limit=4 using rule-b (ENFORCE): 5th on rule-b rejects, while rule-a (OBSERVE) still admits!
            AdaptiveConcurrencyPermit[] held = new AdaptiveConcurrencyPermit[4];
            for (int i = 0; i < 4; i++) {
                held[i] = bindingB.tryAcquire();
                assertNotNull(held[i]);
            }
            assertNull(bindingB.tryAcquire());
            AdaptiveConcurrencyPermit observed = bindingA.tryAcquire();
            assertNotNull(observed);
            observed.release();
            for (AdaptiveConcurrencyPermit permit : held) {
                permit.release();
            }
            assertEquals(0, bindingA.limiter().getInFlight());
        }

        // Forward order (rule-a then rule-b) yields the identical initial limit while cold.
        try (AdaptiveConcurrencyRegistry forward = AdaptiveConcurrencyRegistry.create(System::nanoTime, false)) {
            AdaptiveConcurrencyConfig observeCfg = config(Mode.OBSERVE, "orders", 2, 10, 4);
            AdaptiveConcurrencyConfig enforceCfg = config(Mode.ENFORCE, "orders", 5, 50, 10);
            forward.bindRule("rule-a", "sel-1", observeCfg);
            forward.bindRule("rule-b", "sel-1", enforceCfg);
            assertEquals(4, forward.findBinding("rule-a").limiter().getLimit());
        }
    }

    @Test
    void testRuleAndSelectorRemovalEvictsStateWithoutStrandingPermits() {
        try (AdaptiveConcurrencyRegistry registry = AdaptiveConcurrencyRegistry.create(System::nanoTime, false)) {
            registry.bindRule("sel-1_r1", "sel-1", config(Mode.ENFORCE, "shared", 2, 20, 5));
            registry.bindRule("sel-1_r2", "sel-1", config(Mode.ENFORCE, "shared", 2, 20, 5));
            registry.bindRule("sel-2_r1", "sel-2", config(Mode.ENFORCE, null, 2, 20, 5));
            assertEquals(2, registry.activeGroupCount());

            AdaptiveConcurrencyRegistry.RuleBinding b1 = registry.findBinding("sel-1_r1");
            AdaptiveConcurrencyPermit inFlightPermit = b1.tryAcquire();
            assertNotNull(inFlightPermit);

            // Unbind one rule of shared group -> group remains active.
            registry.unbindRule("sel-1_r1");
            assertNull(registry.findBinding("sel-1_r1"));
            assertEquals(2, registry.activeGroupCount());

            // Unbind selector sel-1 -> shared group evicted completely.
            registry.unbindSelector("sel-1");
            assertNull(registry.findBinding("sel-1_r2"));
            assertEquals(1, registry.activeGroupCount());

            // In-flight permit acquired before removal still releases cleanly onto its originating limiter.
            inFlightPermit.release();
            assertEquals(0, b1.limiter().getInFlight());

            // Disabling sel-2_r1 evicts the last group.
            registry.bindRule("sel-2_r1", "sel-2", config(Mode.DISABLED, null, 2, 20, 5));
            assertEquals(0, registry.activeGroupCount());
        }
    }

    @Test
    void testRebindingRuleToAnotherSelectorDetachesPreviousSelector() {
        try (AdaptiveConcurrencyRegistry registry = AdaptiveConcurrencyRegistry.create(System::nanoTime, false)) {
            AdaptiveConcurrencyConfig cfg = config(Mode.ENFORCE, "shared", 2, 20, 5);
            registry.bindRule("rule-1", "sel-A", cfg);
            AdaptiveConcurrencyRegistry.RuleBinding initial = registry.findBinding("rule-1");
            assertNotNull(initial);

            // Rebind rule-1 from sel-A to sel-B, then unbind sel-A: binding and group must remain active.
            registry.bindRule("rule-1", "sel-B", cfg);
            registry.unbindSelector("sel-A");
            AdaptiveConcurrencyRegistry.RuleBinding afterOldSelectorRemoved = registry.findBinding("rule-1");
            assertNotNull(afterOldSelectorRemoved);
            assertSame(initial.limiter(), afterOldSelectorRemoved.limiter());
            assertEquals(1, registry.activeGroupCount());

            // Unbinding sel-B now removes the rebound rule and evicts the group.
            registry.unbindSelector("sel-B");
            assertNull(registry.findBinding("rule-1"));
            assertEquals(0, registry.activeGroupCount());
        }
    }

    @Test
    void testSingletonRegistryEnablesNonZeroPerGroupProbeJitter() {
        AdaptiveConcurrencyRegistry singleton = AdaptiveConcurrencyRegistry.getInstance();
        try {
            singleton.bindRule("jitter-rule-a", "sel-j", config(Mode.ENFORCE, "jitter-group-a", 2, 20, 5));
            singleton.bindRule("jitter-rule-b", "sel-j", config(Mode.ENFORCE, "jitter-group-b", 2, 20, 5));
            long seedA = singleton.findBinding("jitter-rule-a").limiter().jitterSeed();
            long seedB = singleton.findBinding("jitter-rule-b").limiter().jitterSeed();
            assertNotEquals(0L, seedA);
            assertNotEquals(0L, seedB);
            assertNotEquals(seedA, seedB);
        } finally {
            singleton.unbindRule("jitter-rule-a");
            singleton.unbindRule("jitter-rule-b");
        }
    }

    private static AdaptiveConcurrencyConfig config(final Mode mode, final String group,
                                                    final int min, final int max, final int initial) {
        AdaptiveConcurrencyConfig cfg = new AdaptiveConcurrencyConfig();
        cfg.setMode(mode.name());
        cfg.setGroup(group);
        cfg.setMinLimit(min);
        cfg.setMaxLimit(max);
        cfg.setInitialLimit(initial);
        return cfg;
    }
}
