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

package org.apache.shenyu.sync.data.http.refresh;

import okhttp3.Call;
import okhttp3.OkHttpClient;
import okhttp3.Request;
import okhttp3.Response;
import okhttp3.ResponseBody;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.utils.InitialSyncApplication;
import org.apache.shenyu.common.utils.SystemInfoUtils;
import org.apache.shenyu.common.utils.ThreadUtils;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Channel;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.apache.shenyu.sync.data.http.AccessTokenManager;
import org.apache.shenyu.sync.data.http.HttpSyncDataService;
import org.apache.shenyu.sync.data.http.config.HttpConfig;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.MockedStatic;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

final class HttpSnapshotRecoveryTest {

    private static final String SERVER = "http://127.0.0.1:1";

    private final PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);

    private final List<String> advertised = new ArrayList<>();

    private Request lastListenerRequest;

    @BeforeEach
    @AfterEach
    void clearCache() {
        AbstractDataRefresh.GROUP_CACHE.remove(ConfigGroupEnum.RULE);
        AbstractDataRefresh.GROUP_CACHE.remove(ConfigGroupEnum.SELECTOR);
    }

    @ParameterizedTest
    @EnumSource(value = ConfigGroupEnum.class, names = {"RULE", "SELECTOR"})
    void requestsRecoveringGroupAndBacksOffEvenWhenOtherGroupsKeepChanging(final ConfigGroupEnum group) throws Exception {
        stubFailure(group, new IllegalStateException("unavailable"));
        final ConfigGroupEnum other = otherGroup(group);
        try (MockedStatic<ThreadUtils> delay = mockStatic(ThreadUtils.class)) {
            final HttpSyncDataService service = service(group, List.of("bad", "bad", "bad"));
            try {
                poll(service);
                poll(service);
                assertEquals(List.of("0,0", "0,0"), advertised);
                verifyApplyCount(group, 3);
                final DataRefreshFactory factory = (DataRefreshFactory) Objects.requireNonNull(ReflectionTestUtils.getField(service, "factory"));
                assertEquals("other-3", factory.cacheConfigData(other).getMd5());
                delay.verify(() -> ThreadUtils.sleep(TimeUnit.SECONDS, 5));
                delay.verify(() -> ThreadUtils.sleep(TimeUnit.SECONDS, 10));
                delay.verify(() -> ThreadUtils.sleep(TimeUnit.SECONDS, 20));
                delay.verifyNoMoreInteractions();
            } finally {
                service.close();
            }
        }
    }

    @ParameterizedTest
    @EnumSource(value = ConfigGroupEnum.class, names = {"RULE", "SELECTOR"})
    void capsBackoffForPermanentlyRejectedRowAndResetsOnChangeOrSuccess(final ConfigGroupEnum group) throws Exception {
        stubRejectBrokenRow(group);
        final List<Integer> sleeps = new ArrayList<>();
        try (MockedStatic<ThreadUtils> delay = mockStatic(ThreadUtils.class)) {
            delay.when(() -> ThreadUtils.sleep(eq(TimeUnit.SECONDS), anyInt())).thenAnswer(invocation -> {
                sleeps.add(invocation.getArgument(1));
                return null;
            });
            final List<String> digests = List.of("bad", "bad", "bad", "bad", "bad", "bad", "changed", "changed", "good", "changed");
            final HttpSyncDataService service = service(group, digests);
            try {
                for (int i = 1; i < digests.size(); i++) {
                    poll(service);
                }
                assertEquals(List.of(5, 10, 20, 40, 60, 60, 5, 10, 5), sleeps);
                assertEquals(List.of("0,0", "0,0", "0,0", "0,0", "0,0", "0,0", "0,0", "0,0", "good,1"), advertised);
                verifyApplyCount(group, digests.size());
            } finally {
                service.close();
            }
        }
    }

    @ParameterizedTest
    @EnumSource(value = ConfigGroupEnum.class, names = {"RULE", "SELECTOR"})
    void requestsRollbackAfterPartialApplicationAndResumesNormalPolling(final ConfigGroupEnum group) throws Exception {
        stubSucceedFailSucceed(group);
        try (MockedStatic<ThreadUtils> delay = mockStatic(ThreadUtils.class)) {
            final HttpSyncDataService service = service(group, List.of("good", "bad", "good"));
            try {
                poll(service);
                poll(service);
                poll(service);
                assertEquals(List.of("good,1", "0,0", "good,1"), advertised);
                verifyApplyCount(group, 3);
                delay.verify(() -> ThreadUtils.sleep(TimeUnit.SECONDS, 5));
            } finally {
                service.close();
            }
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {
            """
            {"id":"s1","pluginName":"divide","namespaceId":"foreign"}
            """,
            """
            {"id":"s1"}
            """
    })
    void requestsAllGroupsAfterInitialSelectorValidationFails(final String invalidRow) throws Exception {
        final List<String> payloads = List.of(
                """
                {"data":{"SELECTOR":{"md5":"bad","lastModifyTime":1,"data":[%s]},
                         "RULE":{"md5":"r1","lastModifyTime":1,"data":[]}}}
                """.formatted(invalidRow),
                """
                {"data":{"SELECTOR":{"md5":"good","lastModifyTime":2,"data":[{"id":"s1","pluginName":"divide"}]}}}
                """
        );
        final HttpSyncDataService service = serviceWithPayloads(ConfigGroupEnum.SELECTOR, subscriber, payloads);
        try {
            poll(service);
            assertEquals("0,0", lastListenerRequest.url().queryParameter("SELECTOR"));
            assertEquals("r1,1", lastListenerRequest.url().queryParameter("RULE"));
            for (ConfigGroupEnum group : ConfigGroupEnum.values()) {
                assertNotNull(lastListenerRequest.url().queryParameter(group.name()), group.name());
            }
            poll(service);
            assertEquals(List.of("0,0", "good,2"), advertised);
            verifyApplyCount(ConfigGroupEnum.SELECTOR, 1);
        } finally {
            service.close();
        }
    }

    @Test
    void retriesSameDigestAfterGuardedRemovalAndInstallationFailures() throws Exception {
        final Map<String, String> activeSelectors = new LinkedHashMap<>();
        final AtomicInteger removalAttempts = new AtomicInteger();
        final AtomicInteger installAttempts = new AtomicInteger();
        final PluginDataSubscriber guardedSubscriber = new PluginDataSubscriber() {
            @Override
            public void applySelectorDataSnapshot(final String namespaceId, final List<SelectorData> dataList) {
                final List<String> incomingIds = dataList.stream().map(SelectorData::getId).toList();
                final List<String> staleIds = activeSelectors.keySet().stream()
                        .filter(id -> !incomingIds.contains(id))
                        .toList();
                for (String staleId : staleIds) {
                    if ("s1".equals(staleId) && removalAttempts.incrementAndGet() == 1) {
                        InitialSyncApplication.reportFailure(new IllegalStateException("transient cleanup failure"));
                        continue;
                    }
                    activeSelectors.remove(staleId);
                }
                for (SelectorData row : dataList) {
                    if ("s2".equals(row.getId()) && installAttempts.incrementAndGet() == 1) {
                        InitialSyncApplication.reportFailure(new IllegalStateException("transient install failure"));
                        continue;
                    }
                    activeSelectors.put(row.getId(), row.getHandle());
                }
            }
        };
        final List<String> payloads = List.of(
                """
                {"data":{"SELECTOR":{"md5":"v1","lastModifyTime":1,"data":[{"id":"s1","pluginName":"divide","handle":"h1"}]}}}
                """,
                """
                {"data":{"SELECTOR":{"md5":"v2","lastModifyTime":2,"data":[]}}}
                """,
                """
                {"data":{"SELECTOR":{"md5":"v2","lastModifyTime":2,"data":[]}}}
                """,
                """
                {"data":{"SELECTOR":{"md5":"v3","lastModifyTime":3,"data":[{"id":"s2","pluginName":"divide","handle":"h2"}]}}}
                """,
                """
                {"data":{"SELECTOR":{"md5":"v3","lastModifyTime":3,"data":[{"id":"s2","pluginName":"divide","handle":"h2"}]}}}
                """
        );
        try (MockedStatic<ThreadUtils> delay = mockStatic(ThreadUtils.class)) {
            final HttpSyncDataService service = serviceWithPayloads(ConfigGroupEnum.SELECTOR, guardedSubscriber, payloads);
            try {
                assertEquals(Map.of("s1", "h1"), activeSelectors);
                // V2 removal fails once: old selector stays active and digest does not advance.
                poll(service);
                assertEquals(Map.of("s1", "h1"), activeSelectors);
                // Next poll advertises 0,0 and retries V2, which succeeds.
                poll(service);
                assertEquals(Map.of(), activeSelectors);
                // V3 installation fails once: digest stays at V2 and next poll advertises 0,0.
                poll(service);
                assertEquals(Map.of(), activeSelectors);
                // Retry of V3 succeeds and installs s2.
                poll(service);
                assertEquals(Map.of("s2", "h2"), activeSelectors);
                // Final poll confirms V3 digest is now advertised.
                poll(service);
                assertEquals(List.of("v1,1", "0,0", "v2,2", "0,0", "v3,3"), advertised);
                assertEquals(2, removalAttempts.get());
                assertEquals(2, installAttempts.get());
                delay.verify(() -> ThreadUtils.sleep(TimeUnit.SECONDS, 5), times(2));
            } finally {
                service.close();
            }
        }
    }

    @Test
    void usesMaximumBackoffAcrossRecoveringSelectorAndRuleGroups() throws Exception {
        doAnswer(invocation -> {
            InitialSyncApplication.reportFailure(new IllegalStateException("rule failure"));
            return null;
        }).when(subscriber).applyRuleDataSnapshot(anyString(), anyList());
        doNothing().doAnswer(invocation -> {
            InitialSyncApplication.reportFailure(new IllegalStateException("selector failure"));
            return null;
        }).doNothing().when(subscriber).applySelectorDataSnapshot(anyString(), anyList());
        final List<String> advertisedRules = new ArrayList<>();
        final List<String> payloads = List.of(
                """
                {"data":{"SELECTOR":{"md5":"s1","lastModifyTime":1,"data":[]},
                         "RULE":{"md5":"r1","lastModifyTime":1,"data":[]}}}
                """,
                """
                {"data":{"SELECTOR":{"md5":"s2","lastModifyTime":2,"data":[]},
                         "RULE":{"md5":"r1","lastModifyTime":1,"data":[]}}}
                """,
                """
                {"data":{"SELECTOR":{"md5":"s2","lastModifyTime":2,"data":[]},
                         "RULE":{"md5":"r1","lastModifyTime":1,"data":[]}}}
                """
        );
        final OkHttpClient client = mock(OkHttpClient.class);
        final AccessTokenManager tokens = mock(AccessTokenManager.class);
        when(tokens.getAccessToken()).thenReturn("token");
        final List<String> remaining = new ArrayList<>(payloads);
        when(client.newCall(any(Request.class))).thenAnswer(invocation -> {
            final Request request = invocation.getArgument(0);
            if ("POST".equals(request.method())) {
                advertised.add(request.url().queryParameter("SELECTOR"));
                advertisedRules.add(request.url().queryParameter("RULE"));
                return response(remaining.isEmpty() ? "{\"data\":[]}" : "{\"data\":[\"SELECTOR\",\"RULE\"]}");
            }
            return response(remaining.remove(0));
        });
        final HttpConfig config = new HttpConfig();
        config.setUrl(SERVER);
        final List<Integer> sleeps = new ArrayList<>();
        try (MockedStatic<ThreadUtils> delay = mockStatic(ThreadUtils.class)) {
            delay.when(() -> ThreadUtils.sleep(eq(TimeUnit.SECONDS), anyInt())).thenAnswer(invocation -> {
                sleeps.add(invocation.getArgument(1));
                return null;
            });
            final HttpSyncDataService service = startService(subscriber, client, tokens, config);
            try {
                poll(service);
                poll(service);
                poll(service);
                // Poll 1: selector succeeded (s1,1), rule failed (0,0, delay 5).
                // Poll 2: selector failed (0,0, delay 5), rule failed again (0,0, delay 10) -> max(5, 10) = 10.
                // Poll 3: selector succeeded (s2,2), rule failed again (0,0, delay 20) -> max(0, 20) = 20.
                assertEquals(List.of("s1,1", "0,0", "s2,2"), advertised);
                assertEquals(List.of("0,0", "0,0", "0,0"), advertisedRules);
                assertEquals(List.of(5, 10, 20), sleeps);
            } finally {
                service.close();
            }
        }
    }

    private void stubFailure(final ConfigGroupEnum group, final Throwable failure) {
        if (group == ConfigGroupEnum.RULE) {
            doAnswer(invocation -> {
                InitialSyncApplication.reportFailure(failure);
                return null;
            }).when(subscriber).applyRuleDataSnapshot(anyString(), anyList());
        } else {
            doAnswer(invocation -> {
                InitialSyncApplication.reportFailure(failure);
                return null;
            }).when(subscriber).applySelectorDataSnapshot(anyString(), anyList());
        }
    }

    private void stubRejectBrokenRow(final ConfigGroupEnum group) {
        if (group == ConfigGroupEnum.RULE) {
            doAnswer(invocation -> {
                final List<RuleData> rows = invocation.getArgument(1);
                if (rows.stream().anyMatch(row -> "broken".equals(row.getId()))) {
                    InitialSyncApplication.reportFailure(new IllegalArgumentException("invalid rule"));
                }
                return null;
            }).when(subscriber).applyRuleDataSnapshot(anyString(), anyList());
        } else {
            doAnswer(invocation -> {
                final List<SelectorData> rows = invocation.getArgument(1);
                if (rows.stream().anyMatch(row -> "broken".equals(row.getId()))) {
                    InitialSyncApplication.reportFailure(new IllegalArgumentException("invalid selector"));
                }
                return null;
            }).when(subscriber).applySelectorDataSnapshot(anyString(), anyList());
        }
    }

    private void stubSucceedFailSucceed(final ConfigGroupEnum group) {
        if (group == ConfigGroupEnum.RULE) {
            doNothing().doAnswer(invocation -> {
                InitialSyncApplication.reportFailure(new IllegalStateException("partial apply"));
                return null;
            }).doNothing().when(subscriber).applyRuleDataSnapshot(anyString(), anyList());
        } else {
            doNothing().doAnswer(invocation -> {
                InitialSyncApplication.reportFailure(new IllegalStateException("partial apply"));
                return null;
            }).doNothing().when(subscriber).applySelectorDataSnapshot(anyString(), anyList());
        }
    }

    private void verifyApplyCount(final ConfigGroupEnum group, final int expected) {
        if (group == ConfigGroupEnum.RULE) {
            verify(subscriber, times(expected)).applyRuleDataSnapshot(anyString(), anyList());
        } else {
            verify(subscriber, times(expected)).applySelectorDataSnapshot(anyString(), anyList());
        }
    }

    private ConfigGroupEnum otherGroup(final ConfigGroupEnum group) {
        return group == ConfigGroupEnum.RULE ? ConfigGroupEnum.SELECTOR : ConfigGroupEnum.RULE;
    }

    private void poll(final HttpSyncDataService service) {
        try (MockedStatic<SystemInfoUtils> systemInfo = mockStatic(SystemInfoUtils.class)) {
            systemInfo.when(SystemInfoUtils::getSystemInfo).thenReturn("{}");
            ReflectionTestUtils.invokeMethod(service, "doLongPolling", SERVER, Channel.NONE);
        }
    }

    private HttpSyncDataService service(final ConfigGroupEnum group, final List<String> digests) {
        final ConfigGroupEnum other = otherGroup(group);
        final List<String> payloads = new ArrayList<>(digests.size());
        for (int index = 0; index < digests.size(); index++) {
            final String digest = digests.get(index);
            final int number = index + 1;
            final String rows;
            if ("good".equals(digest)) {
                rows = "[]";
            } else if (group == ConfigGroupEnum.RULE) {
                rows = "[{\"id\":\"broken\",\"selectorId\":\"s\",\"pluginName\":\"divide\"}]";
            } else {
                rows = "[{\"id\":\"broken\",\"pluginName\":\"divide\"}]";
            }
            payloads.add("""
                    {"data":{"%s":{"md5":"%s","lastModifyTime":%d,"data":%s},
                             "%s":{"md5":"other-%d","lastModifyTime":%d,"data":[]}}}
                    """.formatted(group.name(), digest, "good".equals(digest) ? 1 : 2, rows, other.name(), number, number));
        }
        return serviceWithPayloads(group, subscriber, payloads);
    }

    private HttpSyncDataService serviceWithPayloads(final ConfigGroupEnum group,
                                                    final PluginDataSubscriber targetSubscriber,
                                                    final List<String> payloads) {
        final OkHttpClient client = mock(OkHttpClient.class);
        final AccessTokenManager tokens = mock(AccessTokenManager.class);
        when(tokens.getAccessToken()).thenReturn("token");
        final List<String> remaining = new ArrayList<>(payloads);
        when(client.newCall(any(Request.class))).thenAnswer(invocation -> {
            final Request request = invocation.getArgument(0);
            if ("POST".equals(request.method())) {
                lastListenerRequest = request;
                advertised.add(request.url().queryParameter(group.name()));
                return response(remaining.isEmpty() ? "{\"data\":[]}" : "{\"data\":[\"RULE\",\"SELECTOR\"]}");
            }
            return response(remaining.remove(0));
        });
        final HttpConfig config = new HttpConfig();
        config.setUrl(SERVER);
        return startService(targetSubscriber, client, tokens, config);
    }

    private HttpSyncDataService startService(final PluginDataSubscriber targetSubscriber,
                                             final OkHttpClient client,
                                             final AccessTokenManager tokens,
                                             final HttpConfig config) {
        // Drive polls explicitly, without starting any background workers.
        final AtomicBoolean running = (AtomicBoolean) ReflectionTestUtils.getField(HttpSyncDataService.class, "RUNNING");
        final boolean previous = Objects.requireNonNull(running).getAndSet(true);
        try {
            final HttpSyncDataService service = new HttpSyncDataService(config, targetSubscriber, client, List.of(), List.of(),
                    List.of(), List.of(), List.of(), tokens, new ShenyuConfig());
            ReflectionTestUtils.invokeMethod(service, "doFetchGroupConfig", SERVER, Channel.NONE, ConfigGroupEnum.values());
            return service;
        } finally {
            running.set(previous);
        }
    }

    private Call response(final String json) throws Exception {
        final Call call = mock(Call.class);
        final Response response = mock(Response.class);
        final ResponseBody body = mock(ResponseBody.class);
        when(response.isSuccessful()).thenReturn(true);
        when(response.body()).thenReturn(body);
        when(body.string()).thenReturn(json);
        when(call.execute()).thenReturn(response);
        return call;
    }
}
