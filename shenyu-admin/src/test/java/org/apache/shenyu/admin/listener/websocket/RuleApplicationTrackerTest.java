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

package org.apache.shenyu.admin.listener.websocket;

import com.github.benmanes.caffeine.cache.Cache;
import jakarta.websocket.Session;
import org.apache.shenyu.common.dto.WebsocketRuleAcknowledgement;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;

import java.time.Duration;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

final class RuleApplicationTrackerTest {

    @Test
    void separatesAppliedRejectedDisconnectedAndUnsupportedGateways() {
        RuleApplicationTracker tracker = new RuleApplicationTracker();
        Session applied = openSession();
        Session rejected = openSession();
        Session legacy = openSession();
        tracker.disconnected("shop", new RuleApplicationTracker.Gateway("gateway-c", "boot-c", null));
        String update = tracker.begin("shop", "rule-1", List.of(
                new RuleApplicationTracker.Gateway("gateway-a", "boot-a", applied),
                new RuleApplicationTracker.Gateway("gateway-b", "boot-b", rejected),
                new RuleApplicationTracker.Gateway("gateway-d", null, legacy)));
        assertEquals(RuleApplicationTracker.State.PENDING, tracker.latest("shop").gateways().get(0).state());

        tracker.acknowledge("shop", applied, new WebsocketRuleAcknowledgement(update, true));
        tracker.acknowledge("shop", rejected, new WebsocketRuleAcknowledgement(update, false));
        tracker.acknowledge("shop", legacy, new WebsocketRuleAcknowledgement(update, true));
        assertEquals(List.of(RuleApplicationTracker.State.APPLIED, RuleApplicationTracker.State.FAILED,
                        RuleApplicationTracker.State.UNSUPPORTED, RuleApplicationTracker.State.UNKNOWN),
                tracker.latest("shop").gateways().stream().map(RuleApplicationTracker.GatewayStatus::state).toList());
        assertNull(tracker.latest("other"));
    }

    @Test
    void aNewConnectionAndUpdateIgnoreOldAndDuplicateAcknowledgements() {
        RuleApplicationTracker tracker = new RuleApplicationTracker();
        Session old = openSession();
        Session current = openSession();
        String previous = tracker.begin("shop", "rule", List.of(new RuleApplicationTracker.Gateway("gateway", "old", old)));
        String update = tracker.begin("shop", "rule", List.of(new RuleApplicationTracker.Gateway("gateway", "current", current)));

        tracker.acknowledge("shop", old, new WebsocketRuleAcknowledgement(previous, true));
        tracker.acknowledge("shop", old, new WebsocketRuleAcknowledgement(update, true));
        assertEquals(RuleApplicationTracker.State.PENDING, tracker.latest("shop").gateways().get(0).state());

        tracker.acknowledge("shop", current, new WebsocketRuleAcknowledgement(update, false));
        tracker.acknowledge("shop", current, new WebsocketRuleAcknowledgement(update, true));
        assertEquals(RuleApplicationTracker.State.FAILED, tracker.latest("shop").gateways().get(0).state());
    }

    @Test
    void expiresDisconnectedGatewaysAndLatestObservations() {
        RuleApplicationTracker tracker = new RuleApplicationTracker();
        tracker.disconnected("shop", new RuleApplicationTracker.Gateway("gateway", "boot", null));
        tracker.begin("shop", "rule-1", List.of());
        assertEquals(1, tracker.latest("shop").gateways().size());

        expireCache(tracker, "disconnected");
        tracker.begin("shop", "rule-2", List.of());
        assertEquals(List.of(), tracker.latest("shop").gateways());

        expireCache(tracker, "updates");
        assertNull(tracker.latest("shop"));
    }

    private void expireCache(final RuleApplicationTracker tracker, final String name) {
        Cache<?, ?> cache = (Cache<?, ?>) ReflectionTestUtils.getField(tracker, name);
        assertEquals(Duration.ofMinutes(5), cache.policy().expireAfterWrite().orElseThrow().getExpiresAfter());
        cache.policy().expireAfterWrite().orElseThrow().setExpiresAfter(Duration.ZERO);
    }

    private Session openSession() {
        Session session = mock(Session.class);
        when(session.isOpen()).thenReturn(true);
        return session;
    }
}
