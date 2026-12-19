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
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.utils.InitialSyncApplication;
import org.apache.shenyu.common.utils.SystemInfoUtils;
import org.apache.shenyu.common.utils.ThreadUtils;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.apache.shenyu.sync.data.http.AccessTokenManager;
import org.apache.shenyu.sync.data.http.HttpSyncDataService;
import org.apache.shenyu.sync.data.http.config.HttpConfig;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

final class HttpRuleSnapshotRecoveryTest {

    private static final String SERVER = "http://127.0.0.1:1";

    private final PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);

    private final List<String> advertised = new ArrayList<>();

    @BeforeEach
    @AfterEach
    void clearCache() {
        AbstractDataRefresh.GROUP_CACHE.remove(ConfigGroupEnum.RULE);
        AbstractDataRefresh.GROUP_CACHE.remove(ConfigGroupEnum.SELECTOR);
    }

    @Test
    void requestsRulesAndBacksOffEvenWhenOtherGroupsKeepChanging() throws Exception {
        doAnswer(invocation -> {
            InitialSyncApplication.reportFailure(new IllegalStateException("unavailable"));
            return null;
        }).when(subscriber).applyRuleDataSnapshot(anyString(), anyList());
        try (MockedStatic<ThreadUtils> delay = mockStatic(ThreadUtils.class)) {
            final HttpSyncDataService service = service(List.of("bad", "bad", "bad"));
            try {
                poll(service);
                poll(service);
                assertEquals(List.of("0,0", "0,0"), advertised);
                verify(subscriber, times(3)).applyRuleDataSnapshot(anyString(), anyList());
                assertEquals("selectors-3", AbstractDataRefresh.GROUP_CACHE.get(ConfigGroupEnum.SELECTOR).getMd5());
                delay.verify(() -> ThreadUtils.sleep(TimeUnit.SECONDS, 5), times(3));
            } finally {
                service.close();
            }
        }
    }

    @Test
    void requestsRollbackAfterPartialApplicationAndResumesNormalPolling() throws Exception {
        doNothing().doAnswer(invocation -> {
            InitialSyncApplication.reportFailure(new IllegalStateException("partial apply"));
            return null;
        }).doNothing().when(subscriber).applyRuleDataSnapshot(anyString(), anyList());
        try (MockedStatic<ThreadUtils> delay = mockStatic(ThreadUtils.class)) {
            final HttpSyncDataService service = service(List.of("good", "bad", "good"));
            try {
                poll(service);
                poll(service);
                poll(service);
                assertEquals(List.of("good,1", "0,0", "good,1"), advertised);
                verify(subscriber, times(3)).applyRuleDataSnapshot(anyString(), anyList());
                delay.verify(() -> ThreadUtils.sleep(TimeUnit.SECONDS, 5));
            } finally {
                service.close();
            }
        }
    }

    private void poll(final HttpSyncDataService service) {
        try (MockedStatic<SystemInfoUtils> systemInfo = mockStatic(SystemInfoUtils.class)) {
            systemInfo.when(SystemInfoUtils::getSystemInfo).thenReturn("{}");
            ReflectionTestUtils.invokeMethod(service, "doLongPolling", SERVER);
        }
    }

    private HttpSyncDataService service(final List<String> digests) {
        final OkHttpClient client = mock(OkHttpClient.class);
        final AccessTokenManager tokens = mock(AccessTokenManager.class);
        when(tokens.getAccessToken()).thenReturn("token");
        final List<String> remaining = new ArrayList<>(digests);
        when(client.newCall(any(Request.class))).thenAnswer(invocation -> {
            final Request request = invocation.getArgument(0);
            if ("POST".equals(request.method())) {
                advertised.add(request.url().queryParameter("RULE"));
                return response(remaining.isEmpty() ? "{\"data\":[]}" : "{\"data\":[\"RULE\",\"SELECTOR\"]}");
            }
            final int number = digests.size() - remaining.size() + 1;
            final String digest = remaining.remove(0);
            return response("""
                    {"data":{"RULE":{"md5":"%s","lastModifyTime":%d,"data":[]},
                             "SELECTOR":{"md5":"selectors-%d","lastModifyTime":%d,"data":[]}}}
                    """.formatted(digest, "good".equals(digest) ? 1 : 2, number, number));
        });
        final HttpConfig config = new HttpConfig();
        config.setUrl(SERVER);
        // Drive polls explicitly, without starting any background workers.
        final AtomicBoolean running = (AtomicBoolean) ReflectionTestUtils.getField(HttpSyncDataService.class, "RUNNING");
        final boolean previous = Objects.requireNonNull(running).getAndSet(true);
        try {
            final HttpSyncDataService service = new HttpSyncDataService(config, subscriber, client, List.of(), List.of(),
                    List.of(), List.of(), List.of(), tokens, new ShenyuConfig());
            ReflectionTestUtils.invokeMethod(service, "doFetchGroupConfig", SERVER, ConfigGroupEnum.values());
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
