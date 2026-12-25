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

package org.apache.shenyu.plugin.rewrite;

import org.apache.commons.codec.digest.DigestUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.NamespaceConfigRevision;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RewriteRevisionData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.RewriteHandle;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.base.PreparedRewriteRevision;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.revision.NamespaceRevisionRegistry;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import reactor.core.Disposable;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.test.StepVerifier;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;

class NamespaceRevisionRewriteTest {

    private static final String NAMESPACE = "tenant";

    private final NamespaceRevisionRegistry registry = new NamespaceRevisionRegistry();

    private final RewritePlugin plugin = new RewritePlugin();

    private PluginData original;

    @BeforeEach
    void enableRewrite() {
        registry.expectNamespaceRevision(NAMESPACE);
        original = BaseDataCache.getInstance().obtainPluginData("rewrite");
        BaseDataCache.getInstance().cachePluginData(new PluginData("3", "rewrite", "", "", true, null));
    }

    @AfterEach
    void restorePlugin() {
        if (Objects.isNull(original)) {
            BaseDataCache.getInstance().removePluginDataByPluginName("rewrite");
        } else {
            BaseDataCache.getInstance().cachePluginData(original);
        }
    }

    @Test
    void retainsOneCompleteRevisionAcrossAdmissionAndRealPluginMatching() {
        String regex = "^/(?<segment>[a-z]{6})$";
        registry.applyNamespaceRevision(publication(1, 0, rows(regex, "/old/${segment}")));
        Sinks.Empty<Void> admit = Sinks.empty();
        MockServerWebExchange waiting = exchange();
        StepVerifier.create(registry.execute(waiting, () -> admit.asMono().then(execute(waiting))))
                .then(() -> {
                    registry.applyNamespaceRevision(publication(2, 1, rows(regex, "/new/${segment}")));
                    assertRoute("/new/source");
                    admit.tryEmitEmpty();
                }).verifyComplete();
        assertEquals("/old/source", waiting.getAttribute(Constants.REWRITE_URI));
        registry.applyNamespaceRevision(publication(3, 2, rows("^/(?<segment>[a-z]{4})$", "/new/${segment}")));
        assertRoute(null);
    }

    @Test
    void keepsServingTheAssignedRe2jRuleWhenANewRevisionIsUnsupported() {
        registry.applyNamespaceRevision(publication(1, 0, rows("^/source$", "/price/$$")));
        assertRoute("/price/$$");

        NamespaceConfigRevision unsupported = publication(2, 1, rows("/src(?=/)", "/new"));
        assertThrows(IllegalArgumentException.class, () -> registry.applyNamespaceRevision(unsupported));
        assertRoute("/price/$$");
    }

    @Test
    void skipsUnassignedIntermediateBasesAndPreservesLastGoodOnBadOrStaleContent() {
        NamespaceConfigRevision first = publication(1, 0, rows("/old"));
        NamespaceConfigRevision assigned = publication(5, 4, rows("/new"));
        registry.applyNamespaceRevision(assigned);
        registry.applyNamespaceRevision(assigned);
        registry.applyNamespaceRevision(first);
        assertThrows(IllegalArgumentException.class, () -> registry.applyNamespaceRevision(publication(5, 4, rows("/conflict"))));
        assertThrows(IllegalArgumentException.class, () -> registry.applyNamespaceRevision(
                new NamespaceConfigRevision(NAMESPACE, 6, 5, "wrong digest", assigned.getPayload())));
        assertThrows(IllegalArgumentException.class, () -> registry.applyNamespaceRevision(publication(6, 5, "{'selectors':[]}")));
        assertThrows(IllegalArgumentException.class, () -> registry.applyNamespaceRevision(publication(6, 5, rows("/new").replace("selectorId\":\"s", "selectorId\":\"missing"))));
        assertRoute("/new");
        registry.applyNamespaceRevision(publication(6, 5, rows("/old")));
        assertRoute("/old");
        registry.applyNamespaceRevision(publication(7, 6, "{'selectors':[],'rules':[]}"));
        assertRoute(null);
    }

    @Test
    void aCallerMutatingALegacyHandleCannotChangeThePreparedView() {
        PreparedRewriteRevision view = PreparedRewriteRevision.prepare(publication(1, 0, rows("/old")), NAMESPACE, null);
        view.handle("r").setReplace("/unexpected");
        assertEquals("/old", view.handle("r").getReplace());
        PreparedRewriteRevision next = PreparedRewriteRevision.prepare(publication(2, 1, rows("/old")), NAMESPACE, view);
        assertEquals("/old", next.handle("r").getReplace());
    }

    @Test
    void failsClosedBeforeAssignmentAndHonorsLiveDisable() {
        MockServerWebExchange pending = exchange();
        StepVerifier.create(registry.execute(pending, () -> Mono.error(new AssertionError("unassigned request forwarded")))).verifyComplete();
        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, pending.getResponse().getStatusCode());
        registry.applyNamespaceRevision(publication(1, 0, rows("/old")));
        BaseDataCache.getInstance().removePluginDataByPluginName("rewrite");
        assertRoute(null);
    }

    @Test
    void rejectsExcessPinnedGenerationsAndRecoversAfterCancellationAndFailure() {
        List<Disposable> held = new ArrayList<>();
        try {
            for (int i = 1; i <= 8; i++) {
                registry.applyNamespaceRevision(publication(i, i - 1, rows("/v" + i)));
                held.add(registry.execute(exchange(), Mono::never).subscribe());
            }
            NamespaceConfigRevision waiting = publication(9, 8, rows("/recovered"));
            assertThrows(IllegalStateException.class, () -> registry.applyNamespaceRevision(waiting));
            assertRoute("/v8");
            held.get(0).dispose();
            registry.applyNamespaceRevision(waiting);
            assertRoute("/recovered");
            StepVerifier.create(registry.execute(exchange(), () -> Mono.error(new IllegalStateException()))).verifyError(IllegalStateException.class);
            for (int i = 10; i < 50; i++) {
                registry.applyNamespaceRevision(publication(i, i - 1, rows("/unheld")));
            }
            assertRoute("/unheld");
        } finally {
            held.forEach(Disposable::dispose);
        }
    }

    private void assertRoute(final String target) {
        MockServerWebExchange req = exchange();
        StepVerifier.create(registry.execute(req, () -> execute(req))).verifyComplete();
        if (Objects.isNull(target)) {
            assertNull(req.getAttribute(Constants.REWRITE_URI));
        } else {
            assertEquals(target, req.getAttribute(Constants.REWRITE_URI));
        }
    }

    private Mono<Void> execute(final MockServerWebExchange exchange) {
        return plugin.execute(exchange, ignored -> Mono.empty());
    }

    private static MockServerWebExchange exchange() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/source"));
        exchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
        return exchange;
    }

    private static NamespaceConfigRevision publication(final long number, final long base, final String value) {
        return new NamespaceConfigRevision(NAMESPACE, number, base, DigestUtils.sha256Hex(value), value);
    }

    private static String rows(final String target) {
        return rows("/source", target);
    }

    private static String rows(final String regex, final String target) {
        SelectorData selector = SelectorData.builder().id("s").namespaceId(NAMESPACE).pluginName("rewrite").name("managed")
                .type(0).matchMode(0).conditionList(List.of()).logged(false).continued(true).enabled(true).sort(1).build();
        RewriteHandle handle = new RewriteHandle();
        handle.setRegex(regex);
        handle.setReplace(target);
        RuleData rule = new RuleData().setId("r").setNamespaceId(NAMESPACE).setSelectorId("s").setPluginName("rewrite")
                .setMatchMode(0).setLogged(false).setConditionDataList(List.of()).setSort(1).setEnabled(true).setHandle(GsonUtils.getInstance().toJson(handle));
        return GsonUtils.getInstance().toJson(new RewriteRevisionData(List.of(selector), List.of(rule)));
    }
}
