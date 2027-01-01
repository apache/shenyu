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

package org.apache.shenyu.plugin.websocket.handler;

import org.apache.shenyu.common.config.ShenyuConfig.RuleMatchCache;
import org.apache.shenyu.common.config.ShenyuConfig.SelectorMatchCache;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.metrics.StreamRetirementMetrics;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.springframework.web.reactive.socket.CloseStatus;
import org.springframework.web.reactive.socket.WebSocketSession;
import reactor.core.Disposable;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.time.Duration;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class WebSocketSessionRetirementTest {

    private final SelectorData selector = SelectorData.builder().namespaceId("a").id("selector").enabled(true).continued(true).build();

    private final RuleData rule = rule("a", "{}");

    private final WebSocketSessionRetirement policy = new WebSocketSessionRetirement(Duration.ofMinutes(1), 2);

    private final WebSocketPluginDataHandler handler = new WebSocketPluginDataHandler(policy);

    private final AtomicBoolean cancelled = new AtomicBoolean();

    @AfterEach
    void tearDown() {
        policy.close();
        handler.removeRule(rule);
        handler.removeSelector(selector);
    }

    @Test
    void legacySelectorClearWithdrawsBothRoutes() {
        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(handler), new SelectorMatchCache(), new RuleMatchCache());
        selector.setPluginName(handler.pluginNamed());
        selector.setSort(1);
        rule.setPluginName(handler.pluginNamed());
        SelectorData direct = SelectorData.builder().namespaceId("a").pluginName(handler.pluginNamed()).id("direct").sort(2).enabled(true).continued(false).build();
        RuleData synthetic = RuleData.builder().selectorId("direct").id(Constants.DEFAULT_RULE).build();
        publish(handler);
        handler.handlerSelector(direct);
        BaseDataCache cache = BaseDataCache.getInstance();
        try {
            cache.cacheSelectData(selector);
            cache.cacheSelectData(direct);
            cache.cacheRuleData(rule);
            final Disposable matched = pending().subscribe();
            final Disposable defaultRule = policy.track(direct, synthetic, session -> Mono.never(), Mono.empty()).subscribe();
            assertEquals(2, policy.size());
            List<SelectorData> selectors = List.of(selector, direct);
            subscriber.prepareSelectorRefresh(selectors);
            subscriber.onSelectorRefresh(selectors);
            subscriber.prepareRuleRefresh(List.of(rule));
            subscriber.onRuleRefresh(List.of(rule));
            assertFalse(matched.isDisposed());
            assertFalse(defaultRule.isDisposed());
            assertEquals(0, policy.snapshot().retiring());

            // A clear without a replacement must still withdraw both routes.
            subscriber.refreshSelectorDataAll();
            subscriber.onSelectorRefresh(List.of());
            subscriber.refreshRuleDataAll();
            subscriber.onRuleRefresh(List.of());
            assertTrue(matched.isDisposed());
            assertTrue(defaultRule.isDisposed());
            assertEquals(0, policy.size());
            assertTrue(pending().subscribe().isDisposed());
            handler.handlerSelector(selector);
            assertTrue(pending().subscribe().isDisposed());
            handler.handlerRule(rule);
            Disposable restored = pending().subscribe();
            assertFalse(restored.isDisposed());
            restored.dispose();
        } finally {
            subscriber.destroy();
            handler.removeSelector(direct);
            cache.cleanSelectorData();
        }
    }

    @Test
    void onlyMatchingChangesRetireAndWithdrawalOverridesGrace() {
        publish(handler);
        final Disposable active = pending().subscribe();
        publish(handler);
        handler.handlerPlugin(PluginData.builder().namespaceId("b").enabled(true).config("other").build());
        handler.onPluginSnapshotAbsent("b");
        handler.removeRule(rule("b", null));
        assertEquals(0, policy.snapshot().retiring());
        assertFalse(cancelled.get());
        handler.handlerRule(rule("a", "{\"timeout\":500}"));
        assertEquals(1, policy.snapshot().retiring());
        assertTrue(policy.snapshot().remainingMillis() > 0);
        handler.handlerPlugin(PluginData.builder().namespaceId("a").enabled(false).build());
        assertTrue(active.isDisposed());
        assertTrue(cancelled.get());
        assertEquals(0, policy.size());
        assertEquals(0, policy.snapshot().retiring());
    }

    @Test
    void cancellationErrorsAndContextCloseReleaseSlotsAndTimers() {
        publish(handler);
        Disposable request = pending().subscribe();
        handler.handlerPlugin(PluginData.builder().namespaceId("a").enabled(true).config("updated").build());
        assertEquals(1, policy.snapshot().retiring());
        request.dispose();
        assertTrue(cancelled.get());
        assertEquals(0, policy.size());
        assertEquals(0, policy.snapshot().retiring());
        StepVerifier.create(policy.track(selector, rule, session -> {
            throw new IllegalStateException("failed handshake");
        }, Mono.empty())).verifyError(IllegalStateException.class);
        assertEquals(0, policy.size());
        Disposable next = pending().subscribe();
        policy.close();
        assertTrue(next.isDisposed());
        assertEquals(0, policy.size());
        assertTrue(StreamRetirementMetrics.WEB_SOCKET.snapshots().isEmpty());
        StepVerifier.create(policy.track(selector, rule, session -> Mono.never(), Mono.error(new IllegalArgumentException())))
                .verifyError(IllegalArgumentException.class);
    }

    @Test
    void replayBetweenReservationAndSelectionDoesNotStartGrace() {
        publish(handler);
        Upstream selected = Upstream.builder().protocol("ws://").url("localhost:8080").build();
        final Disposable request = policy.track(selector, rule, session -> {
            policy.upstreamsChanged(selector.getId(), List.of(selected));
            session.selected(selected);
            return Mono.never();
        }, Mono.empty()).subscribe();
        assertEquals(0, policy.snapshot().retiring());
        final Disposable removed = policy.track(selector, rule, session -> {
            policy.upstreamsChanged(selector.getId(), List.of());
            session.selected(selected);
            return Mono.never();
        }, Mono.empty()).subscribe();
        assertEquals(2, policy.snapshot().retiring());
        removed.dispose();
        request.dispose();
        assertEquals(0, policy.size());
    }

    @Test
    void zeroGraceUsesTheSelectedIdentityEvenAfterAnInPlaceProtocolChange() {
        try (WebSocketSessionRetirement immediate = new WebSocketSessionRetirement(Duration.ZERO, 1)) {
            publish(new WebSocketPluginDataHandler(immediate));
            Upstream upstream = Upstream.builder().protocol("ws://").url("localhost:8080").build();
            Disposable active = immediate.track(selector, rule, session -> {
                session.selected(upstream);
                return Mono.never();
            }, Mono.empty()).subscribe();
            immediate.upstreamsChanged(selector.getId(), List.of(upstream));
            assertFalse(active.isDisposed());
            upstream.setProtocol("wss://");
            immediate.upstreamsChanged(selector.getId(), List.of(upstream));
            assertTrue(active.isDisposed());
            assertEquals(0, immediate.size());
        }
    }

    @Test
    void defaultRuleFollowsSelectorAndStalledCloseCannotHoldCapacityForever() {
        handler.handlerPlugin(PluginData.builder().namespaceId("a").enabled(true).build());
        selector.setContinued(false);
        handler.handlerSelector(selector);
        WebSocketSession blocked = mock(WebSocketSession.class);
        when(blocked.isOpen()).thenReturn(true);
        when(blocked.close(CloseStatus.GOING_AWAY)).thenReturn(Mono.never());
        RuleData synthetic = RuleData.builder().selectorId(selector.getId()).id(Constants.DEFAULT_RULE).build();
        StepVerifier.create(policy.track(selector, synthetic, session -> {
            session.connected(blocked, null);
            return Mono.never();
        }, Mono.empty())).then(() -> {
            assertEquals(1, policy.size());
            handler.removeSelector(selector);
            handler.removeSelector(selector);
        }).expectComplete().verify(Duration.ofSeconds(5));
        verify(blocked).close(CloseStatus.GOING_AWAY);
        assertEquals(0, policy.size());
    }

    private Mono<Void> pending() {
        return policy.track(selector, rule, session -> Mono.<Void>never().doOnCancel(() -> cancelled.set(true)), Mono.empty());
    }

    private RuleData rule(final String namespace, final String handle) {
        return RuleData.builder().namespaceId(namespace).selectorId(selector.getId()).id("echo").enabled(true).handle(handle).build();
    }

    private void publish(final WebSocketPluginDataHandler target) {
        target.handlerPlugin(PluginData.builder().namespaceId("a").enabled(true).build());
        target.handlerSelector(selector);
        target.handlerRule(rule);
    }
}
