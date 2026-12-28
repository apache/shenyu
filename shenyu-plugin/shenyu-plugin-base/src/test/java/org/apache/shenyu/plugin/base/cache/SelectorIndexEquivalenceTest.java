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

import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.SelectorTypeEnum;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.Constants;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;

import static org.junit.jupiter.api.Assertions.assertEquals;

import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Asserts that the indexed path selects the same selector as the production path.
 *
 * <p>The production matcher is {@code AbstractShenyuPlugin.matchSelector}, a private
 * method. This test calls it reflectively rather than re-implementing it, because a
 * re-implementation would only prove that the copy agrees with itself. Both paths
 * therefore run the same production matcher — the indexed path only differs in the
 * candidate set it hands over.</p>
 *
 * <p>Two properties of the production method are covered here, because they are the
 * ones a narrowing candidate set could break:</p>
 *
 * <ul>
 *     <li>the production method honours the {@code matchSortFirst} configuration, which
 *     changes which of two equally specific candidates wins;</li>
 *     <li>the production method treats a selector that is not {@code CUSTOM_FLOW} as
 *     matching without evaluating its conditions.</li>
 * </ul>
 */
public final class SelectorIndexEquivalenceTest {

    private static final String TENANT_HEADER = "X-Tenant";

    private static final String PATH = "/api/orders";

    private TestPlugin plugin;

    private ServerWebExchange exchange;

    @BeforeEach
    public void setUp() {
        final ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        when(context.getBean(ShenyuConfig.class)).thenReturn(new ShenyuConfig());
        SpringBeanUtils.getInstance().setApplicationContext(context);
        plugin = new TestPlugin();
        exchange = MockServerWebExchange.from(
                MockServerHttpRequest.get(PATH).header(TENANT_HEADER, "t1").build());
        final ShenyuContext shenyuContext = mock(ShenyuContext.class);
        exchange.getAttributes().put(Constants.CONTEXT, shenyuContext);
    }

    @AfterEach
    public void tearDown() {
        BaseDataCache.getInstance().cleanSelectorData();
    }

    /**
     * The indexed path and the production path must select the same selector when the
     * production path runs with the default specificity-first ordering.
     */
    @Test
    public void indexedPathAgreesWithProductionOnDefaultOrdering() {
        assertEquivalent(
                tenantSelector("tenant-t1", 0, 2),
                tenantSelector("tenant-t2", 1, 2),
                fallbackSelector("fallback-0", 2, 1));
    }

    /**
     * The production path honours the {@code matchSortFirst} configuration. When it is
     * on, the lower sort wins even against a more specific candidate. The indexed path
     * must agree.
     */
    @Test
    public void indexedPathAgreesWithProductionWhenSortComesFirst() {
        plugin.setMatchSortFirst(true);
        assertEquivalent(
                tenantSelector("tenant-t1", 5, 2),
                fallbackSelector("fallback-0", 1, 1));
    }

    /**
     * A selector that is not {@code CUSTOM_FLOW} matches without its conditions being
     * evaluated. The indexed path must agree.
     */
    @Test
    public void indexedPathAgreesWithProductionOnNonCustomFlowSelectors() {
        final SelectorData nonCustomFlow = SelectorData.builder()
                .id("non-custom-flow")
                .pluginName("SHENYU")
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode() + 1)
                .matchMode(0)
                .sort(0)
                .conditionList(List.of(impossibleCondition()))
                .build();
        assertEquivalent(nonCustomFlow, fallbackSelector("fallback-0", 1, 1));
    }

    /**
     * A selector that carries no condition at all does not match, even when it is a
     * {@code CUSTOM_FLOW} selector.
     */
    @Test
    public void indexedPathAgreesWithProductionOnEmptyConditionLists() {
        final SelectorData empty = SelectorData.builder()
                .id("empty")
                .pluginName("SHENYU")
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(0)
                .conditionList(List.of())
                .build();
        assertEquivalent(empty, fallbackSelector("fallback-0", 1, 1));
    }

    /**
     * A disabled selector is never a candidate.
     */
    @Test
    public void indexedPathAgreesWithProductionOnDisabledSelectors() {
        final SelectorData disabled = SelectorData.builder()
                .id("disabled")
                .pluginName("SHENYU")
                .enabled(false)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(0)
                .conditionList(List.of(pathCondition()))
                .build();
        assertEquivalent(disabled, fallbackSelector("fallback-0", 1, 1));
    }

    /**
     * Runs the production matcher and the indexed matcher over the same selectors and
     * asserts that they select the same one.
     *
     * @param selectors the selectors to match
     */
    private void assertEquivalent(final SelectorData... selectors) {
        final List<SelectorData> candidates = new ArrayList<>(List.of(selectors));
        final SelectorData production = productionWinner(candidates);
        final SelectorIndex index = SelectorIndex.build(candidates);
        final SelectorData indexed = productionWinner(index.candidates("t1"));
        assertEquals(idOf(production), idOf(indexed),
                "the indexed path selected a different selector than the production path");
    }

    /**
     * The selector the production matcher selects.
     *
     * @param candidates the selectors to match
     * @return the winning selector, or {@code null}
     */
    private SelectorData productionWinner(final List<SelectorData> candidates) {
        try {
            final Method method = AbstractShenyuPlugin.class
                    .getDeclaredMethod("matchSelector", ServerWebExchange.class, java.util.Collection.class);
            method.setAccessible(true);
            final Object pair = method.invoke(plugin, exchange, candidates);
            final Field right = pair.getClass().getDeclaredField("right");
            right.setAccessible(true);
            return (SelectorData) right.get(pair);
        } catch (ReflectiveOperationException e) {
            throw new IllegalStateException(e);
        }
    }

    private String idOf(final SelectorData selector) {
        return Objects.isNull(selector) ? "none" : selector.getId();
    }

    private SelectorData tenantSelector(final String id, final int sort, final int conditionCount) {
        final List<ConditionData> conditions = new ArrayList<>();
        conditions.add(pathCondition());
        conditions.add(headerCondition("t1"));
        while (conditions.size() < conditionCount) {
            conditions.add(pathCondition());
        }
        return SelectorData.builder()
                .id(id)
                .pluginName("SHENYU")
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(sort)
                .conditionList(conditions)
                .build();
    }

    private SelectorData fallbackSelector(final String id, final int sort, final int conditionCount) {
        final List<ConditionData> conditions = new ArrayList<>();
        conditions.add(pathCondition());
        while (conditions.size() < conditionCount) {
            conditions.add(pathCondition());
        }
        return SelectorData.builder()
                .id(id)
                .pluginName("SHENYU")
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(sort)
                .conditionList(conditions)
                .build();
    }

    private ConditionData pathCondition() {
        final ConditionData condition = new ConditionData();
        condition.setOperator("match");
        condition.setParamType("uri");
        condition.setParamName("/");
        condition.setParamValue("/api/**");
        return condition;
    }

    private ConditionData headerCondition(final String value) {
        final ConditionData condition = new ConditionData();
        condition.setOperator("=");
        condition.setParamType("header");
        condition.setParamName(TENANT_HEADER);
        condition.setParamValue(value);
        return condition;
    }

    private ConditionData impossibleCondition() {
        final ConditionData condition = new ConditionData();
        condition.setOperator("=");
        condition.setParamType("header");
        condition.setParamName("X-Never-Present");
        condition.setParamValue("never");
        return condition;
    }

    /**
     * A plugin that exposes the production matcher.
     */
    static class TestPlugin extends AbstractShenyuPlugin {

        @Override
        protected Mono<Void> doExecute(final ServerWebExchange exchange, final ShenyuPluginChain chain,
                                       final SelectorData selector, final org.apache.shenyu.common.dto.RuleData rule) {
            return Mono.empty();
        }

        @Override
        public int getOrder() {
            return 0;
        }

        @Override
        public String named() {
            return "SHENYU";
        }

        /**
         * Sets the sort-first matching mode the production matcher reads.
         *
         * @param sortFirst whether the sort decides before the specificity
         */
        void setMatchSortFirst(final boolean sortFirst) {
            try {
                final Field field = AbstractShenyuPlugin.class.getDeclaredField("matchSortFirst");
                field.setAccessible(true);
                field.set(this, sortFirst);
            } catch (ReflectiveOperationException e) {
                throw new IllegalStateException(e);
            }
        }

        /**
         * Whether the sort-first matching mode is on.
         *
         * @return {@code true} when the sort decides before the specificity
         */
        boolean isMatchSortFirst() {
            try {
                final Field field = AbstractShenyuPlugin.class.getDeclaredField("matchSortFirst");
                field.setAccessible(true);
                final Object value = field.get(this);
                return Boolean.TRUE.equals(value);
            } catch (ReflectiveOperationException e) {
                throw new IllegalStateException(e);
            }
        }
    }
}
