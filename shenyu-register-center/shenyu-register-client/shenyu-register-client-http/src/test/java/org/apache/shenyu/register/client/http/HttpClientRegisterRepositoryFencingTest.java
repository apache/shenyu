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

package org.apache.shenyu.register.client.http;

import okhttp3.Headers;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.timer.Timer;
import org.apache.shenyu.common.timer.WheelTimerFactory;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.register.client.http.utils.RuntimeUtils;
import org.apache.shenyu.register.common.config.ShenyuRegisterCenterConfig;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;
import org.apache.shenyu.register.common.enums.EventType;
import org.apache.shenyu.register.common.exception.HttpResponseException;
import org.apache.shenyu.register.common.protocol.RegistrationFencingProtocol;
import org.apache.shenyu.register.common.utils.OkHttpTools;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedStatic;

import java.io.IOException;
import java.net.HttpURLConnection;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.atLeastOnce;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Boot-session behavior tests for {@link HttpClientRegisterRepository}.
 */
public final class HttpClientRegisterRepositoryFencingTest {

    private static final String SERVER_A = "http://localhost:9095";

    private static final String SERVER_B = "http://localhost:9096";

    private static final String DOMAIN_A = "domain-a";

    private static final String DOMAIN_B = "domain-b";

    private static final String SESSION = "b7c0a1d2-3e4f-4a5b-8c9d-0e1f2a3b4c5d";

    private static final String SESSION_B = "c8d1a2e3-4f5a-4b6c-9d0e-1f2a3b4c5d6e";

    private static final String TOKEN = "test-token";

    private static final String REFRESHED_TOKEN = "refreshed-token";

    @Test
    public void defaultStartupIdIsUniqueForEachRepositoryInstance() throws IOException {
        final Timer timer = mock(Timer.class);
        final OkHttpTools http = mock(OkHttpTools.class);
        setupLogin(http);
        when(http.postWithUnauthorizedCheck(anyString(), anyString(), any(Headers.class))).thenAnswer(invocation -> {
            String url = invocation.getArgument(0);
            return url.endsWith(RegistrationFencingProtocol.ACQUIRE_PATH) ? acquireJson() : okJson();
        });

        try (MockedStatic<WheelTimerFactory> timers = mockStatic(WheelTimerFactory.class);
             MockedStatic<OkHttpTools> clients = mockStatic(OkHttpTools.class);
             MockedStatic<RuntimeUtils> runtime = mockStatic(RuntimeUtils.class)) {
            timers.when(WheelTimerFactory::getSharedTimer).thenReturn(timer);
            clients.when(OkHttpTools::getInstance).thenReturn(http);
            runtime.when(() -> RuntimeUtils.listenByOther(anyInt())).thenReturn(false);
            final String domain = DOMAIN_A + "|target-a|" + SERVER_A + "|||127.0.0.1|18080|http|ns-1|demo";
            new HttpClientRegisterRepository(config(domain)).doPersistURI(uri());
            new HttpClientRegisterRepository(config(domain)).doPersistURI(uri());

            ArgumentCaptor<String> acquisitions = ArgumentCaptor.forClass(String.class);
            verify(http, times(2)).postWithUnauthorizedCheck(eq(SERVER_A + RegistrationFencingProtocol.ACQUIRE_PATH),
                    acquisitions.capture(), any(Headers.class));
            Map<String, Object> first = GsonUtils.getInstance().convertToMap(acquisitions.getAllValues().get(0));
            Map<String, Object> second = GsonUtils.getInstance().convertToMap(acquisitions.getAllValues().get(1));
            assertNotEquals(first.get("startupId"), second.get("startupId"));
        }
    }

    @Test
    public void registrationHeartbeatReadinessAndOfflineUseOneSessionAndOrderedSequences() throws IOException {
        final Timer timer = mock(Timer.class);
        final OkHttpTools http = mock(OkHttpTools.class);
        setupLogin(http);
        when(http.postWithStatusCheck(eq(SERVER_A + Constants.URI_PATH), anyString(), any(Headers.class))).thenReturn(Constants.SUCCESS);
        when(http.postWithUnauthorizedCheck(eq(SERVER_A + RegistrationFencingProtocol.ACQUIRE_PATH), anyString(), any(Headers.class)))
                .thenReturn(acquireJson());
        when(http.postWithUnauthorizedCheck(eq(SERVER_A + mutatePath()), anyString(), any(Headers.class))).thenReturn(okJson());

        try (MockedStatic<WheelTimerFactory> timers = mockStatic(WheelTimerFactory.class);
             MockedStatic<OkHttpTools> clients = mockStatic(OkHttpTools.class);
             MockedStatic<RuntimeUtils> runtime = mockStatic(RuntimeUtils.class)) {
            timers.when(WheelTimerFactory::getSharedTimer).thenReturn(timer);
            clients.when(OkHttpTools::getInstance).thenReturn(http);
            runtime.when(() -> RuntimeUtils.listenByOther(anyInt())).thenReturn(false);
            final HttpClientRegisterRepository repository = new HttpClientRegisterRepository(config(
                    DOMAIN_A + "|target-a|" + SERVER_A + "|||127.0.0.1|18080|http|ns-1|demo"));

            repository.doPersistURI(uri());
            repository.sendHeartbeat(uri());
            repository.notReady(uri());
            repository.ready(uri());
            repository.offline(uri());

            ArgumentCaptor<String> bodies = ArgumentCaptor.forClass(String.class);
            verify(http, times(5)).postWithUnauthorizedCheck(eq(SERVER_A + mutatePath()), bodies.capture(), any(Headers.class));
            List<String> values = bodies.getAllValues();
            assertMutation(values.get(0), RegistrationFencingProtocol.REGISTER, "1");
            assertMutation(values.get(1), RegistrationFencingProtocol.HEARTBEAT, "2");
            assertReadinessMutation(values.get(2), EventType.NOT_READY, "3");
            assertReadinessMutation(values.get(3), EventType.READY, "4");
            assertMutation(values.get(4), RegistrationFencingProtocol.OFFLINE, "5");
            verify(http, times(1)).postWithUnauthorizedCheck(eq(SERVER_A + RegistrationFencingProtocol.ACQUIRE_PATH),
                    anyString(), any(Headers.class));
            verify(http, never()).postWithStatusCheck(eq(SERVER_A + Constants.URI_PATH), anyString(), any(Headers.class));
        }
    }

    @Test
    public void readinessRetryKeepsThePendingPayloadAndSequenceBeforeTheNextState() throws IOException {
        final Timer timer = mock(Timer.class);
        final OkHttpTools http = mock(OkHttpTools.class);
        setupLogin(http);
        when(http.postWithStatusCheck(eq(SERVER_A + Constants.URI_PATH), anyString(), any(Headers.class))).thenReturn(Constants.SUCCESS);
        when(http.postWithUnauthorizedCheck(eq(SERVER_A + RegistrationFencingProtocol.ACQUIRE_PATH), anyString(), any(Headers.class)))
                .thenReturn(acquireJson());
        when(http.postWithUnauthorizedCheck(eq(SERVER_A + mutatePath()), anyString(), any(Headers.class)))
                .thenReturn(okJson())
                .thenThrow(new IOException("down"))
                .thenReturn(okJson());

        try (MockedStatic<WheelTimerFactory> timers = mockStatic(WheelTimerFactory.class);
             MockedStatic<OkHttpTools> clients = mockStatic(OkHttpTools.class);
             MockedStatic<RuntimeUtils> runtime = mockStatic(RuntimeUtils.class)) {
            timers.when(WheelTimerFactory::getSharedTimer).thenReturn(timer);
            clients.when(OkHttpTools::getInstance).thenReturn(http);
            runtime.when(() -> RuntimeUtils.listenByOther(anyInt())).thenReturn(false);
            final HttpClientRegisterRepository repository = new HttpClientRegisterRepository(config(
                    DOMAIN_A + "|target-a|" + SERVER_A + "|||127.0.0.1|18080|http|ns-1|demo"));
            URIRegisterDTO dto = uri();

            repository.doPersistURI(dto);
            assertThrows(RuntimeException.class, () -> repository.notReady(dto));
            repository.ready(dto);

            ArgumentCaptor<String> bodies = ArgumentCaptor.forClass(String.class);
            verify(http, times(4)).postWithUnauthorizedCheck(eq(SERVER_A + mutatePath()), bodies.capture(), any(Headers.class));
            List<String> values = bodies.getAllValues();
            assertMutation(values.get(0), RegistrationFencingProtocol.REGISTER, "1");
            assertReadinessMutation(values.get(1), EventType.NOT_READY, "2");
            assertEquals(values.get(1), values.get(2));
            assertReadinessMutation(values.get(3), EventType.READY, "3");
            verify(http, times(1)).postWithUnauthorizedCheck(eq(SERVER_A + RegistrationFencingProtocol.ACQUIRE_PATH),
                    anyString(), any(Headers.class));
            verify(http, never()).postWithStatusCheck(eq(SERVER_A + Constants.URI_PATH), anyString(), any(Headers.class));
        }
    }

    @Test
    public void staleReadinessSessionNeverFallsBackToLegacyRegistration() throws IOException {
        final Timer timer = mock(Timer.class);
        final OkHttpTools http = mock(OkHttpTools.class);
        setupLogin(http);
        when(http.postWithStatusCheck(eq(SERVER_A + Constants.URI_PATH), anyString(), any(Headers.class))).thenReturn(Constants.SUCCESS);
        String stale = GsonUtils.getInstance().toJson(Map.of("code", RegistrationFencingProtocol.STALE_SESSION,
                "message", RegistrationFencingProtocol.STALE_SESSION));
        when(http.postWithUnauthorizedCheck(eq(SERVER_A + RegistrationFencingProtocol.ACQUIRE_PATH), anyString(), any(Headers.class)))
                .thenReturn(acquireJson()).thenReturn(stale);
        when(http.postWithUnauthorizedCheck(eq(SERVER_A + mutatePath()), anyString(), any(Headers.class)))
                .thenReturn(okJson()).thenReturn(stale);

        try (MockedStatic<WheelTimerFactory> timers = mockStatic(WheelTimerFactory.class);
             MockedStatic<OkHttpTools> clients = mockStatic(OkHttpTools.class);
             MockedStatic<RuntimeUtils> runtime = mockStatic(RuntimeUtils.class)) {
            timers.when(WheelTimerFactory::getSharedTimer).thenReturn(timer);
            clients.when(OkHttpTools::getInstance).thenReturn(http);
            runtime.when(() -> RuntimeUtils.listenByOther(anyInt())).thenReturn(false);
            final HttpClientRegisterRepository repository = new HttpClientRegisterRepository(config(
                    DOMAIN_A + "|target-a|" + SERVER_A + "|||127.0.0.1|18080|http|ns-1|demo"));

            repository.doPersistURI(uri());
            RuntimeException notReadyFailure = assertThrows(RuntimeException.class, () -> repository.notReady(uri()));
            assertTrue(notReadyFailure.getMessage().contains(RegistrationFencingProtocol.STALE_SESSION));
            RuntimeException readyFailure = assertThrows(RuntimeException.class, () -> repository.ready(uri()));
            assertTrue(readyFailure.getMessage().contains(RegistrationFencingProtocol.STALE_SESSION));

            ArgumentCaptor<String> mutations = ArgumentCaptor.forClass(String.class);
            verify(http, times(2)).postWithUnauthorizedCheck(eq(SERVER_A + mutatePath()), mutations.capture(), any(Headers.class));
            assertReadinessMutation(mutations.getAllValues().get(1), EventType.NOT_READY, "2");
            ArgumentCaptor<String> acquisitions = ArgumentCaptor.forClass(String.class);
            verify(http, times(2)).postWithUnauthorizedCheck(eq(SERVER_A + RegistrationFencingProtocol.ACQUIRE_PATH),
                    acquisitions.capture(), any(Headers.class));
            Map<String, Object> initial = GsonUtils.getInstance().convertToMap(acquisitions.getAllValues().get(0));
            Map<String, Object> retry = GsonUtils.getInstance().convertToMap(acquisitions.getAllValues().get(1));
            assertEquals(initial.get("startupId"), retry.get("startupId"));
            assertEquals("1", retry.get("expectedGeneration"));
            verify(http, never()).postWithStatusCheck(eq(SERVER_A + Constants.URI_PATH), anyString(), any(Headers.class));
        }
    }

    @Test
    public void transportFailureRetriesTheSameSequenceWithoutReacquiring() throws IOException {
        final Timer timer = mock(Timer.class);
        final OkHttpTools http = mock(OkHttpTools.class);
        setupLogin(http);
        when(http.postWithUnauthorizedCheck(eq(SERVER_A + RegistrationFencingProtocol.ACQUIRE_PATH), anyString(), any(Headers.class)))
                .thenReturn(acquireJson());
        when(http.postWithUnauthorizedCheck(eq(SERVER_A + mutatePath()), anyString(), any(Headers.class)))
                .thenThrow(new IOException("down"))
                .thenReturn(okJson());

        try (MockedStatic<WheelTimerFactory> timers = mockStatic(WheelTimerFactory.class);
             MockedStatic<OkHttpTools> clients = mockStatic(OkHttpTools.class);
             MockedStatic<RuntimeUtils> runtime = mockStatic(RuntimeUtils.class)) {
            timers.when(WheelTimerFactory::getSharedTimer).thenReturn(timer);
            clients.when(OkHttpTools::getInstance).thenReturn(http);
            runtime.when(() -> RuntimeUtils.listenByOther(anyInt())).thenReturn(false);
            final HttpClientRegisterRepository repository = new HttpClientRegisterRepository(config(
                    DOMAIN_A + "|target-a|" + SERVER_A + "|||127.0.0.1|18080|http|ns-1|demo"));

            assertThrows(RuntimeException.class, () -> repository.doPersistURI(uri()));
            repository.doPersistURI(uri());

            ArgumentCaptor<String> bodies = ArgumentCaptor.forClass(String.class);
            verify(http, times(2)).postWithUnauthorizedCheck(eq(SERVER_A + mutatePath()), bodies.capture(), any(Headers.class));
            assertMutation(bodies.getAllValues().get(0), RegistrationFencingProtocol.REGISTER, "1");
            assertMutation(bodies.getAllValues().get(1), RegistrationFencingProtocol.REGISTER, "1");
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"acquire", "mutate"})
    public void unauthorizedFencedRequestDropsTheRejectedTokenAndLogsInAgain(final String rejectedStep) throws IOException {
        final Timer timer = mock(Timer.class);
        final OkHttpTools http = mock(OkHttpTools.class);
        final String rejectedUrl = SERVER_A + ("acquire".equals(rejectedStep) ? RegistrationFencingProtocol.ACQUIRE_PATH : mutatePath());
        final List<String> tokensSentToRejectedUrl = new ArrayList<>();
        when(http.post(eq(SERVER_A + Constants.LOGIN_PATH), anyString())).thenReturn(loginJson(TOKEN), loginJson(REFRESHED_TOKEN));
        when(http.postWithUnauthorizedCheck(anyString(), anyString(), any(Headers.class))).thenAnswer(invocation -> {
            String url = invocation.getArgument(0);
            String token = invocation.<Headers>getArgument(2).get(Constants.X_ACCESS_TOKEN);
            if (rejectedUrl.equals(url)) {
                tokensSentToRejectedUrl.add(token);
                if (TOKEN.equals(token)) {
                    throw new HttpResponseException(HttpURLConnection.HTTP_UNAUTHORIZED);
                }
            }
            return url.endsWith(RegistrationFencingProtocol.ACQUIRE_PATH) ? acquireJson() : okJson();
        });

        try (MockedStatic<WheelTimerFactory> timers = mockStatic(WheelTimerFactory.class);
             MockedStatic<OkHttpTools> clients = mockStatic(OkHttpTools.class);
             MockedStatic<RuntimeUtils> runtime = mockStatic(RuntimeUtils.class)) {
            timers.when(WheelTimerFactory::getSharedTimer).thenReturn(timer);
            clients.when(OkHttpTools::getInstance).thenReturn(http);
            runtime.when(() -> RuntimeUtils.listenByOther(anyInt())).thenReturn(false);
            final HttpClientRegisterRepository repository = new HttpClientRegisterRepository(config(
                    DOMAIN_A + "|target-a|" + SERVER_A + "|||127.0.0.1|18080|http|ns-1|demo"));

            assertThrows(RuntimeException.class, () -> repository.doPersistURI(uri()));
            repository.doPersistURI(uri());

            verify(http, times(2)).post(eq(SERVER_A + Constants.LOGIN_PATH), anyString());
            assertEquals(List.of(TOKEN, REFRESHED_TOKEN), tokensSentToRejectedUrl);
            ArgumentCaptor<String> mutations = ArgumentCaptor.forClass(String.class);
            verify(http, atLeastOnce()).postWithUnauthorizedCheck(eq(SERVER_A + mutatePath()), mutations.capture(), any(Headers.class));
            mutations.getAllValues().forEach(body -> assertMutation(body, RegistrationFencingProtocol.REGISTER, "1"));
        }
    }

    @Test
    public void partialDomainFailureKeepsTheCommittedDomainAndRetriesOnlyTheOther() throws IOException {
        final Timer timer = mock(Timer.class);
        final OkHttpTools http = mock(OkHttpTools.class);
        setupLogin(http);
        when(http.postWithUnauthorizedCheck(eq(SERVER_A + RegistrationFencingProtocol.ACQUIRE_PATH), anyString(), any(Headers.class)))
                .thenReturn(acquireJson());
        when(http.postWithUnauthorizedCheck(eq(SERVER_B + RegistrationFencingProtocol.ACQUIRE_PATH), anyString(), any(Headers.class)))
                .thenReturn(acquireJson());
        when(http.postWithUnauthorizedCheck(eq(SERVER_A + mutatePath()), anyString(), any(Headers.class))).thenReturn(okJson());
        when(http.postWithUnauthorizedCheck(eq(SERVER_B + mutatePath()), anyString(), any(Headers.class)))
                .thenThrow(new IOException("down"))
                .thenReturn(okJson());

        try (MockedStatic<WheelTimerFactory> timers = mockStatic(WheelTimerFactory.class);
             MockedStatic<OkHttpTools> clients = mockStatic(OkHttpTools.class);
             MockedStatic<RuntimeUtils> runtime = mockStatic(RuntimeUtils.class)) {
            timers.when(WheelTimerFactory::getSharedTimer).thenReturn(timer);
            clients.when(OkHttpTools::getInstance).thenReturn(http);
            runtime.when(() -> RuntimeUtils.listenByOther(anyInt())).thenReturn(false);
            final HttpClientRegisterRepository repository = new HttpClientRegisterRepository(config(
                    DOMAIN_A + "|target-a|" + SERVER_A + "|||127.0.0.1|18080|http|ns-1|demo;"
                            + DOMAIN_B + "|target-b|" + SERVER_B + "|||127.0.0.1|18080|http|ns-1|demo"));

            assertThrows(RuntimeException.class, () -> repository.doPersistURI(uri()));
            repository.doPersistURI(uri());

            verify(http, times(1)).postWithUnauthorizedCheck(eq(SERVER_A + mutatePath()), anyString(), any(Headers.class));
            ArgumentCaptor<String> bodies = ArgumentCaptor.forClass(String.class);
            verify(http, times(2)).postWithUnauthorizedCheck(eq(SERVER_B + mutatePath()), bodies.capture(), any(Headers.class));
            assertMutation(bodies.getAllValues().get(0), RegistrationFencingProtocol.REGISTER, "1");
            assertMutation(bodies.getAllValues().get(1), RegistrationFencingProtocol.REGISTER, "1");
        }
    }

    @Test
    public void operationUsesOnlyTheTargetWhoseAddressMatchesTheUri() throws IOException {
        final Timer timer = mock(Timer.class);
        final OkHttpTools http = mock(OkHttpTools.class);
        setupLogin(http);
        when(http.postWithUnauthorizedCheck(anyString(), anyString(), any(Headers.class))).thenAnswer(invocation -> {
            String url = invocation.getArgument(0);
            String body = invocation.getArgument(1);
            if (url.endsWith(RegistrationFencingProtocol.ACQUIRE_PATH)) {
                Map<String, Object> request = GsonUtils.getInstance().convertToMap(body);
                return "target-a".equals(request.get("targetId"))
                        ? acquireJson(SESSION, "127.0.0.1", 18080, "http")
                        : acquireJson(SESSION_B, "127.0.0.2", 18081, "http");
            }
            return okJson();
        });

        try (MockedStatic<WheelTimerFactory> timers = mockStatic(WheelTimerFactory.class);
             MockedStatic<OkHttpTools> clients = mockStatic(OkHttpTools.class);
             MockedStatic<RuntimeUtils> runtime = mockStatic(RuntimeUtils.class)) {
            timers.when(WheelTimerFactory::getSharedTimer).thenReturn(timer);
            clients.when(OkHttpTools::getInstance).thenReturn(http);
            runtime.when(() -> RuntimeUtils.listenByOther(anyInt())).thenReturn(false);
            final HttpClientRegisterRepository repository = new HttpClientRegisterRepository(config(
                    "authority|target-a|" + SERVER_A + "|||127.0.0.1|18080|http|ns-1|demo;"
                            + "authority|target-b|" + SERVER_A + "|||127.0.0.2|18081|http|ns-1|demo"));

            repository.doPersistURI(uri());

            verify(http, times(1)).postWithUnauthorizedCheck(eq(SERVER_A + RegistrationFencingProtocol.ACQUIRE_PATH), anyString(), any(Headers.class));
            verify(http, times(1)).postWithUnauthorizedCheck(eq(SERVER_A + mutatePath()), anyString(), any(Headers.class));
            ArgumentCaptor<String> mutationBody = ArgumentCaptor.forClass(String.class);
            verify(http).postWithUnauthorizedCheck(eq(SERVER_A + mutatePath()), mutationBody.capture(), any(Headers.class));
            assertMutation(mutationBody.getValue(), RegistrationFencingProtocol.REGISTER, "1");
        }
    }

    @Test
    public void operationDoesNotMatchAnotherServiceOnTheSameAddress() throws IOException {
        final Timer timer = mock(Timer.class);
        final OkHttpTools http = mock(OkHttpTools.class);
        setupLogin(http);
        when(http.postWithUnauthorizedCheck(eq(SERVER_A + RegistrationFencingProtocol.ACQUIRE_PATH), anyString(), any(Headers.class)))
                .thenReturn(acquireJson());
        when(http.postWithUnauthorizedCheck(eq(SERVER_A + mutatePath()), anyString(), any(Headers.class))).thenReturn(okJson());

        try (MockedStatic<WheelTimerFactory> timers = mockStatic(WheelTimerFactory.class);
             MockedStatic<OkHttpTools> clients = mockStatic(OkHttpTools.class);
             MockedStatic<RuntimeUtils> runtime = mockStatic(RuntimeUtils.class)) {
            timers.when(WheelTimerFactory::getSharedTimer).thenReturn(timer);
            clients.when(OkHttpTools::getInstance).thenReturn(http);
            runtime.when(() -> RuntimeUtils.listenByOther(anyInt())).thenReturn(false);
            final HttpClientRegisterRepository repository = new HttpClientRegisterRepository(config(
                    "authority|target-a|" + SERVER_A + "|||127.0.0.1|18080|http|ns-1|demo;"
                            + "authority|target-b|" + SERVER_A + "|||127.0.0.1|18080|http|ns-1|another-service"));

            repository.doPersistURI(uri());

            verify(http, times(1)).postWithUnauthorizedCheck(eq(SERVER_A + RegistrationFencingProtocol.ACQUIRE_PATH), anyString(), any(Headers.class));
            verify(http, times(1)).postWithUnauthorizedCheck(eq(SERVER_A + mutatePath()), anyString(), any(Headers.class));
            verify(http, never()).postWithUnauthorizedCheck(eq(SERVER_A + RegistrationFencingProtocol.MUTATE_PATH.replace("{sessionId}", SESSION_B)),
                    anyString(), any(Headers.class));
        }
    }

    @Test
    public void slowAdminRequestForOneDomainDoesNotBlockAnotherDomain() throws Exception {
        final OkHttpTools http = mock(OkHttpTools.class);
        setupLogin(http);
        CountDownLatch firstDomainStarted = new CountDownLatch(1);
        CountDownLatch releaseFirstDomain = new CountDownLatch(1);
        CountDownLatch secondDomainCompleted = new CountDownLatch(1);
        when(http.postWithUnauthorizedCheck(anyString(), anyString(), any(Headers.class))).thenAnswer(invocation -> {
            String url = invocation.getArgument(0);
            String body = invocation.getArgument(1);
            if (url.endsWith(RegistrationFencingProtocol.ACQUIRE_PATH)) {
                Map<String, Object> request = GsonUtils.getInstance().convertToMap(body);
                return "target-a".equals(request.get("targetId"))
                        ? acquireJson(SESSION, "127.0.0.1", 18080, "http")
                        : acquireJson(SESSION_B, "127.0.0.2", 18081, "http");
            }
            Map<String, Object> request = GsonUtils.getInstance().convertToMap(body);
            if (DOMAIN_A.equals(request.get("domainId"))) {
                firstDomainStarted.countDown();
                assertTrue(releaseFirstDomain.await(5, TimeUnit.SECONDS));
            } else {
                secondDomainCompleted.countDown();
            }
            return okJson();
        });
        final HttpClientRegisterRepository repository = new HttpClientRegisterRepository(config(
                DOMAIN_A + "|target-a|" + SERVER_A + "|||127.0.0.1|18080|http|ns-1|demo;"
                        + DOMAIN_B + "|target-b|" + SERVER_B + "|||127.0.0.2|18081|http|ns-1|demo"));
        ExecutorService workers = Executors.newFixedThreadPool(2);
        Future<?> first = null;
        Future<?> second = null;
        try {
            first = workers.submit(() -> persistWithThreadLocalMocks(repository, http, uri()));
            assertTrue(firstDomainStarted.await(5, TimeUnit.SECONDS));
            second = workers.submit(() -> persistWithThreadLocalMocks(repository, http, uri("127.0.0.2", 18081)));
            assertTrue(secondDomainCompleted.await(2, TimeUnit.SECONDS), "another domain should progress independently");
            second.get(2, TimeUnit.SECONDS);
        } finally {
            releaseFirstDomain.countDown();
            workers.shutdown();
            assertTrue(workers.awaitTermination(5, TimeUnit.SECONDS));
        }
        first.get(5, TimeUnit.SECONDS);
    }

    private void persistWithThreadLocalMocks(final HttpClientRegisterRepository repository, final OkHttpTools http,
                                             final URIRegisterDTO dto) {
        try (MockedStatic<OkHttpTools> clients = mockStatic(OkHttpTools.class);
             MockedStatic<RuntimeUtils> runtime = mockStatic(RuntimeUtils.class)) {
            clients.when(OkHttpTools::getInstance).thenReturn(http);
            runtime.when(() -> RuntimeUtils.listenByOther(anyInt())).thenReturn(false);
            repository.doPersistURI(dto);
        }
    }

    @Test
    public void fencedHeartbeatLeavesTheCallerDtoUnchanged() throws IOException {
        final Timer timer = mock(Timer.class);
        final OkHttpTools http = mock(OkHttpTools.class);
        setupLogin(http);
        when(http.postWithUnauthorizedCheck(eq(SERVER_A + RegistrationFencingProtocol.ACQUIRE_PATH), anyString(), any(Headers.class)))
                .thenReturn(acquireJson());
        when(http.postWithUnauthorizedCheck(eq(SERVER_A + mutatePath()), anyString(), any(Headers.class))).thenReturn(okJson());

        try (MockedStatic<WheelTimerFactory> timers = mockStatic(WheelTimerFactory.class);
             MockedStatic<OkHttpTools> clients = mockStatic(OkHttpTools.class);
             MockedStatic<RuntimeUtils> runtime = mockStatic(RuntimeUtils.class)) {
            timers.when(WheelTimerFactory::getSharedTimer).thenReturn(timer);
            clients.when(OkHttpTools::getInstance).thenReturn(http);
            runtime.when(() -> RuntimeUtils.listenByOther(anyInt())).thenReturn(false);
            final HttpClientRegisterRepository repository = new HttpClientRegisterRepository(config(
                    DOMAIN_A + "|target-a|" + SERVER_A + "|||127.0.0.1|18080|http|ns-1|demo"));
            final URIRegisterDTO dto = uri();
            dto.setEventType(EventType.REGISTER);

            repository.sendHeartbeat(dto);

            ArgumentCaptor<String> bodies = ArgumentCaptor.forClass(String.class);
            verify(http).postWithUnauthorizedCheck(eq(SERVER_A + mutatePath()), bodies.capture(), any(Headers.class));
            assertMutation(bodies.getValue(), RegistrationFencingProtocol.HEARTBEAT, "1");
            Map<?, ?> payload = (Map<?, ?>) GsonUtils.getInstance().convertToMap(bodies.getValue()).get("payload");
            assertTrue(payload.containsKey("instanceInfo"), "the heartbeat must still report the instance info");
            // a registration retry of this DTO must still go out as a registration
            assertEquals(EventType.REGISTER, dto.getEventType());
            org.junit.jupiter.api.Assertions.assertNull(dto.getInstanceInfo());
        }
    }

    @Test
    public void pendingOperationKeepsAnImmutablePayloadAcrossRetry() throws IOException {
        final Timer timer = mock(Timer.class);
        final OkHttpTools http = mock(OkHttpTools.class);
        setupLogin(http);
        when(http.postWithUnauthorizedCheck(eq(SERVER_A + RegistrationFencingProtocol.ACQUIRE_PATH), anyString(), any(Headers.class)))
                .thenReturn(acquireJson());
        when(http.postWithUnauthorizedCheck(eq(SERVER_A + mutatePath()), anyString(), any(Headers.class)))
                .thenThrow(new IOException("down"))
                .thenReturn(okJson())
                .thenReturn(okJson());

        try (MockedStatic<WheelTimerFactory> timers = mockStatic(WheelTimerFactory.class);
             MockedStatic<OkHttpTools> clients = mockStatic(OkHttpTools.class);
             MockedStatic<RuntimeUtils> runtime = mockStatic(RuntimeUtils.class)) {
            timers.when(WheelTimerFactory::getSharedTimer).thenReturn(timer);
            clients.when(OkHttpTools::getInstance).thenReturn(http);
            runtime.when(() -> RuntimeUtils.listenByOther(anyInt())).thenReturn(false);
            final HttpClientRegisterRepository repository = new HttpClientRegisterRepository(config(
                    DOMAIN_A + "|target-a|" + SERVER_A + "|||127.0.0.1|18080|http|ns-1|demo"));
            URIRegisterDTO dto = uri();

            assertThrows(RuntimeException.class, () -> repository.doPersistURI(dto));
            dto.setEventType(org.apache.shenyu.register.common.enums.EventType.HEARTBEAT);
            repository.sendHeartbeat(dto);

            ArgumentCaptor<String> bodies = ArgumentCaptor.forClass(String.class);
            verify(http, times(3)).postWithUnauthorizedCheck(eq(SERVER_A + mutatePath()), bodies.capture(), any(Headers.class));
            assertMutation(bodies.getAllValues().get(0), RegistrationFencingProtocol.REGISTER, "1");
            assertMutation(bodies.getAllValues().get(1), RegistrationFencingProtocol.REGISTER, "1");
            assertMutation(bodies.getAllValues().get(2), RegistrationFencingProtocol.HEARTBEAT, "2");
            Map<String, Object> retry = GsonUtils.getInstance().convertToMap(bodies.getAllValues().get(1));
            Map<?, ?> retryPayload = (Map<?, ?>) retry.get("payload");
            org.junit.jupiter.api.Assertions.assertFalse(retryPayload.containsKey("eventType"));
        }
    }

    @Test
    public void fencedClientDoesNotSendSharedMetadata() throws IOException {
        final Timer timer = mock(Timer.class);
        final OkHttpTools http = mock(OkHttpTools.class);
        setupLogin(http);
        when(http.postWithUnauthorizedCheck(eq(SERVER_A + RegistrationFencingProtocol.ACQUIRE_PATH), anyString(), any(Headers.class)))
                .thenReturn(acquireJson());
        when(http.postWithUnauthorizedCheck(eq(SERVER_A + mutatePath()), anyString(), any(Headers.class))).thenReturn(okJson());

        try (MockedStatic<WheelTimerFactory> timers = mockStatic(WheelTimerFactory.class);
             MockedStatic<OkHttpTools> clients = mockStatic(OkHttpTools.class);
             MockedStatic<RuntimeUtils> runtime = mockStatic(RuntimeUtils.class)) {
            timers.when(WheelTimerFactory::getSharedTimer).thenReturn(timer);
            clients.when(OkHttpTools::getInstance).thenReturn(http);
            runtime.when(() -> RuntimeUtils.listenByOther(anyInt())).thenReturn(false);
            final HttpClientRegisterRepository repository = new HttpClientRegisterRepository(config(
                    DOMAIN_A + "|target-a|" + SERVER_A + "|||127.0.0.1|18080|http|ns-1|demo"));

            repository.persistInterface(MetaDataRegisterDTO.builder().path("/demo").build());

            verify(http, never()).postWithStatusCheck(eq(SERVER_A + Constants.META_PATH), anyString(), any(Headers.class));
        }
    }

    private void setupLogin(final OkHttpTools http) throws IOException {
        when(http.post(anyString(), anyString())).thenReturn(loginJson(TOKEN));
    }

    private String loginJson(final String token) {
        Map<String, Object> login = new HashMap<>();
        login.put(Constants.ADMIN_RESULT_CODE, 200);
        Map<String, Object> data = new HashMap<>();
        data.put(Constants.ADMIN_RESULT_TOKEN, token);
        login.put(Constants.ADMIN_RESULT_DATA, data);
        return GsonUtils.getInstance().toJson(login);
    }

    private String acquireJson() {
        return acquireJson(SESSION, "127.0.0.1", 18080, "http");
    }

    private String acquireJson(final String sessionId, final String host, final int port, final String protocol) {
        Map<String, Object> data = new HashMap<>();
        data.put("sessionId", sessionId);
        data.put("namespaceId", "ns-1");
        data.put("selectorId", "selector-1");
        data.put("generation", "1");
        data.put("lastSequence", "0");
        data.put("host", host);
        data.put("port", port);
        data.put("protocol", protocol);
        Map<String, Object> response = new HashMap<>();
        response.put("code", RegistrationFencingProtocol.OK);
        response.put("message", RegistrationFencingProtocol.OK);
        response.put("data", data);
        return GsonUtils.getInstance().toJson(response);
    }

    private String okJson() {
        Map<String, Object> response = new HashMap<>();
        response.put("code", RegistrationFencingProtocol.OK);
        response.put("message", RegistrationFencingProtocol.OK);
        response.put("data", RegistrationFencingProtocol.OK);
        return GsonUtils.getInstance().toJson(response);
    }

    private String mutatePath() {
        return RegistrationFencingProtocol.MUTATE_PATH.replace("{sessionId}", SESSION);
    }

    private void assertMutation(final String body, final String operation, final String sequence) {
        Map<String, Object> request = GsonUtils.getInstance().convertToMap(body);
        assertEquals(operation, request.get("operation"));
        assertEquals(sequence, request.get("clientSequence"));
        assertEquals(SESSION, request.get("sessionId"));
    }

    private void assertReadinessMutation(final String body, final EventType eventType, final String sequence) {
        assertMutation(body, RegistrationFencingProtocol.UPDATE, sequence);
        Map<String, Object> request = GsonUtils.getInstance().convertToMap(body);
        Map<?, ?> payload = (Map<?, ?>) request.get("payload");
        assertEquals(eventType.name(), payload.get("eventType"));
    }

    private ShenyuRegisterCenterConfig config(final String domains) {
        Properties props = new Properties();
        props.setProperty(Constants.USER_NAME, "admin");
        props.setProperty(Constants.PASS_WORD, "123456");
        props.setProperty("registrationFencingDomains", domains);
        return new ShenyuRegisterCenterConfig("http", SERVER_A, props);
    }

    private URIRegisterDTO uri() {
        return uri("127.0.0.1", 18080);
    }

    private URIRegisterDTO uri(final String host, final int port) {
        return URIRegisterDTO.builder()
                .appName("demo")
                .rpcType("http")
                .protocol("http")
                .host(host)
                .port(port)
                .namespaceId("ns-1")
                .build();
    }
}
