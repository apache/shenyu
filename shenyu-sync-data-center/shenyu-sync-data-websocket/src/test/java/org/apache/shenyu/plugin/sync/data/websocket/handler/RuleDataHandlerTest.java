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

package org.apache.shenyu.plugin.sync.data.websocket.handler;

import com.google.gson.Gson;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import java.util.Arrays;
import java.util.Collections;
import java.util.LinkedList;
import java.util.List;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.core.Is.is;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.Mockito.doCallRealMethod;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.verifyNoMoreInteractions;

public final class RuleDataHandlerTest {

    private final PluginDataSubscriber subscriber;

    private final RuleDataHandler ruleDataHandler;

    public RuleDataHandlerTest() {
        subscriber = mock(PluginDataSubscriber.class);
        doCallRealMethod().when(subscriber).prepareRuleRefresh(anyList());
        ruleDataHandler = new RuleDataHandler(subscriber);
    }

    @Test
    public void testConvert() {
        List<RuleData> ruleDataList = new LinkedList<>();
        ConditionData conditionData = new ConditionData();
        conditionData.setParamName("conditionName-" + 0);
        List<ConditionData> conditionDataList = Collections.singletonList(conditionData);
        ruleDataList.add(RuleData.builder().name("name1").enabled(true).conditionDataList(conditionDataList).build());
        ruleDataList.add(RuleData.builder().name("name2").selectorId("0").build());
        Gson gson = new Gson();
        String json = gson.toJson(ruleDataList);
        List<RuleData> convertedList = ruleDataHandler.convert(json);
        assertThat(convertedList, is(ruleDataList));
    }

    @Test
    public void testDoRefresh() {
        List<RuleData> ruleDataList = createFakeRuleDateObjects(3);
        ruleDataHandler.doRefresh(ruleDataList);
        verify(subscriber).prepareRuleRefresh(ruleDataList);
        verify(subscriber).refreshRuleDataAll();
        verify(subscriber).onRuleRefresh(ruleDataList);
    }


    @ParameterizedTest
    @ValueSource(strings = {"MYSELF"})
    void testRefreshEventsClearThenUseBatchCallback(final String eventType) {
        List<RuleData> batch = createFakeRuleDateObjects(2);
        ruleDataHandler.handle(new Gson().toJson(batch), eventType);
        verify(subscriber).prepareRuleRefresh(batch);
        verify(subscriber).refreshRuleDataAll();
        verify(subscriber).onRuleRefresh(batch);
        verifyNoMoreInteractions(subscriber);
    }

    @Test
    void testRefreshEventUsesScopedCallback() {
        List<RuleData> batch = createFakeRuleDateObjects(2);
        ruleDataHandler.handle(new Gson().toJson(batch), "REFRESH");
        verify(subscriber).refreshRuleDataScoped(batch);
        verifyNoMoreInteractions(subscriber);
    }

    @ParameterizedTest
    @ValueSource(strings = {"MYSELF"})
    void testEmptyRefreshClearsSnapshot(final String eventType) {
        ruleDataHandler.handle("[]", eventType);
        verify(subscriber).prepareRuleRefresh(java.util.Collections.emptyList());
        verify(subscriber).refreshRuleDataAll();
        verify(subscriber).onRuleRefresh(java.util.Collections.emptyList());
        verifyNoMoreInteractions(subscriber);
    }

    @Test
    void testEmptyRefreshEventUsesScopedCallback() {
        ruleDataHandler.handle("[]", "REFRESH");
        verify(subscriber).refreshRuleDataScoped(Collections.emptyList());
        verifyNoMoreInteractions(subscriber);
    }

    @Test
    public void testDoUpdate() {
        List<RuleData> ruleDataList = createFakeRuleDateObjects(4);
        ruleDataHandler.doUpdate(ruleDataList);
        ruleDataList.forEach(verify(subscriber)::onRuleSubscribe);
    }

    @Test
    public void testDoDelete() {
        List<RuleData> ruleDataList = createFakeRuleDateObjects(3);
        ruleDataHandler.doDelete(ruleDataList);
        ruleDataList.forEach(verify(subscriber)::unRuleSubscribe);
    }

    @ParameterizedTest
    @ValueSource(strings = {"UPDATE", "CREATE"})
    void testHandleUpdateAndCreateEvents(final String eventType) {
        List<RuleData> batch = createFakeRuleDateObjects(2);
        ruleDataHandler.handle(new Gson().toJson(batch), eventType);
        batch.forEach(rule -> verify(subscriber).onRuleSubscribe(rule));
        verifyNoMoreInteractions(subscriber);
    }

    @Test
    void testHandleDeleteEvent() {
        List<RuleData> batch = createFakeRuleDateObjects(2);
        ruleDataHandler.handle(new Gson().toJson(batch), "DELETE");
        batch.forEach(rule -> verify(subscriber).unRuleSubscribe(rule));
        verifyNoMoreInteractions(subscriber);
    }

    @ParameterizedTest
    @ValueSource(strings = {"UPDATE", "CREATE", "DELETE"})
    void testHandleEmptyMutationEventsDoNotTouchSubscriber(final String eventType) {
        ruleDataHandler.handle("[]", eventType);
        verifyNoInteractions(subscriber);
    }

    @Test
    void testHandleRunningModeAndUnknownEvent() {
        ruleDataHandler.handle(new Gson().toJson(createFakeRuleDateObjects(1)), "RUNNING_MODE");
        verifyNoInteractions(subscriber);

        assertThrows(ShenyuException.class, () -> ruleDataHandler.handle("[]", "UNKNOWN"));
        verifyNoInteractions(subscriber);
    }

    @Test
    void testHandleSnapshotAppliesMatchingNamespace() {
        List<RuleData> snapshot = Arrays.asList(
                RuleData.builder().id("r-1").namespaceId("ns-1").name("rule-1").build(),
                RuleData.builder().id("r-2").namespaceId("ns-1").name("rule-2").build());
        ruleDataHandler.handleSnapshot(new Gson().toJson(snapshot), "ns-1");
        verify(subscriber).applyRuleDataSnapshot("ns-1", snapshot);
        verifyNoMoreInteractions(subscriber);
    }

    @Test
    void testHandleSnapshotEmptyArrayStillApplies() {
        ruleDataHandler.handleSnapshot("[]", "ns-1");
        verify(subscriber).applyRuleDataSnapshot("ns-1", Collections.emptyList());
        verifyNoMoreInteractions(subscriber);
    }

    @Test
    void testHandleSnapshotRejectsNamespaceMismatchAndNullPayload() {
        List<RuleData> mismatched = Arrays.asList(
                RuleData.builder().id("r-1").namespaceId("ns-1").build(),
                RuleData.builder().id("r-2").namespaceId("ns-2").build());
        IllegalArgumentException mismatchEx = assertThrows(IllegalArgumentException.class,
                () -> ruleDataHandler.handleSnapshot(new Gson().toJson(mismatched), "ns-1"));
        assertEquals("Snapshot row namespace does not match the connection", mismatchEx.getMessage());

        List<RuleData> nullNs = Collections.singletonList(RuleData.builder().id("r-3").build());
        assertThrows(IllegalArgumentException.class,
                () -> ruleDataHandler.handleSnapshot(new Gson().toJson(nullNs), "ns-1"));

        IllegalArgumentException nullPayloadEx = assertThrows(IllegalArgumentException.class,
                () -> ruleDataHandler.handleSnapshot("null", "ns-1"));
        assertEquals("A snapshot must contain a data array", nullPayloadEx.getMessage());
        verifyNoInteractions(subscriber);
    }

    private List<RuleData> createFakeRuleDateObjects(final int count) {
        List<RuleData> result = new LinkedList<>();
        for (int i = 1; i <= count; i++) {
            result.add(RuleData.builder().name("name-" + i).build());
        }
        return result;
    }
}
