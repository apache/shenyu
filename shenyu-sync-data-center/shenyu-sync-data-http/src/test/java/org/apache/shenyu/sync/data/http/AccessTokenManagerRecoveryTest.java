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

package org.apache.shenyu.sync.data.http;

import com.github.tomakehurst.wiremock.WireMockServer;
import okhttp3.OkHttpClient;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.exception.CommonErrorCode;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.sync.data.http.config.HttpConfig;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedConstruction;
import org.springframework.test.util.ReflectionTestUtils;

import java.time.Duration;
import java.util.Map;
import java.util.concurrent.ScheduledThreadPoolExecutor;
import java.util.concurrent.TimeUnit;

import static com.github.tomakehurst.wiremock.client.WireMock.aResponse;
import static com.github.tomakehurst.wiremock.client.WireMock.post;
import static com.github.tomakehurst.wiremock.client.WireMock.postRequestedFor;
import static com.github.tomakehurst.wiremock.client.WireMock.urlPathEqualTo;
import static com.github.tomakehurst.wiremock.core.WireMockConfiguration.options;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mockConstruction;
import static org.mockito.Mockito.verify;

class AccessTokenManagerRecoveryTest {

    private static final String PRIMARY = "/first";

    private static final String SECONDARY = "/second";

    private WireMockServer server;

    private OkHttpClient client;

    @BeforeEach
    void setUp() {
        server = new WireMockServer(options().dynamicPort());
        server.start();
        // The production client waits up to HttpConstants.CLIENT_POLLING_READ_TIMEOUT (90 seconds)
        // for an admin answer, so a loaded CI machine answering a little late must not fail here.
        client = new OkHttpClient.Builder().connectTimeout(Duration.ofSeconds(3)).readTimeout(Duration.ofSeconds(30)).build();
    }

    @AfterEach
    void tearDown() {
        client.connectionPool().evictAll();
        client.dispatcher().executorService().shutdownNow();
        server.stop();
    }

    @ParameterizedTest
    @ValueSource(strings = {"<html>temporarily unavailable</html>", "{broken-json", "[]", "{\"code\":200,\"data\":[]}"})
    void malformedFirstAdminDoesNotPreventInitialFailover(final String malformed) {
        stub(PRIMARY, malformed);
        stub(SECONDARY, success("secondary-token"));
        try (MockedConstruction<ScheduledThreadPoolExecutor> schedules = mockConstruction(ScheduledThreadPoolExecutor.class)) {
            AccessTokenManager manager = manager(client, config());

            assertEquals("secondary-token", manager.getAccessToken());
            refreshTask(schedules);
            server.verify(1, postRequestedFor(urlPathEqualTo(PRIMARY + Constants.LOGIN_PATH)));
            server.verify(1, postRequestedFor(urlPathEqualTo(SECONDARY + Constants.LOGIN_PATH)));
        }
    }

    @Test
    void aDiscardedTokenIsReplacedByTheNextRefresh() {
        stub(PRIMARY, success("revoked-token"));
        try (MockedConstruction<ScheduledThreadPoolExecutor> schedules = mockConstruction(ScheduledThreadPoolExecutor.class)) {
            AccessTokenManager manager = manager(client, config());
            Runnable refresh = refreshTask(schedules);
            stub(PRIMARY, success("new-token"));

            // a late answer to a request with an older token must not discard the current one
            manager.discard("older-token");
            refresh.run();
            assertEquals("revoked-token", manager.getAccessToken());

            manager.discard("revoked-token");
            refresh.run();
            assertEquals("new-token", manager.getAccessToken());
        }
    }

    @Test
    void anAdminThatKeepsRejectingTheTokenCausesOneLoginPerInterval() {
        stub(PRIMARY, success("token-1"));
        try (MockedConstruction<ScheduledThreadPoolExecutor> schedules = mockConstruction(ScheduledThreadPoolExecutor.class)) {
            AccessTokenManager manager = manager(client, config());
            Runnable refresh = refreshTask(schedules);
            stub(PRIMARY, success("token-2"));
            for (int poll = 0; poll < 10; poll++) {
                manager.discard(manager.getAccessToken());
                refresh.run();
            }
            assertEquals("token-2", manager.getAccessToken());
            server.verify(2, postRequestedFor(urlPathEqualTo(PRIMARY + Constants.LOGIN_PATH)));

            stub(PRIMARY, success("token-3"));
            long discarded = (long) ReflectionTestUtils.getField(manager, "lastDiscardTime");
            ReflectionTestUtils.setField(manager, "lastDiscardTime", discarded - AccessTokenManager.REJECTED_TOKEN_LOGIN_INTERVAL_MILLIS);
            manager.discard("token-2");
            refresh.run();
            assertEquals("token-3", manager.getAccessToken());
        }
    }

    @Test
    void closeStopsTheRefresh() {
        try (MockedConstruction<ScheduledThreadPoolExecutor> schedules = mockConstruction(ScheduledThreadPoolExecutor.class)) {
            new AccessTokenManager(client, config()).close();
            verify(schedules.constructed().get(0)).shutdownNow();
        }
    }

    @Test
    void allMalformedInitialResponsesStillScheduleLaterRecovery() {
        stub(PRIMARY, "{broken-json");
        stub(SECONDARY, "[]");
        try (MockedConstruction<ScheduledThreadPoolExecutor> schedules = mockConstruction(ScheduledThreadPoolExecutor.class)) {
            AccessTokenManager manager = manager(client, config());
            assertNull(manager.getAccessToken());
            Runnable refresh = refreshTask(schedules);

            stub(PRIMARY, success("recovered-token"));
            refresh.run();

            assertEquals("recovered-token", manager.getAccessToken());
            server.verify(2, postRequestedFor(urlPathEqualTo(PRIMARY + Constants.LOGIN_PATH)));
            server.verify(1, postRequestedFor(urlPathEqualTo(SECONDARY + Constants.LOGIN_PATH)));
        }
    }

    @Test
    void periodicRefreshContinuesToTheHealthyAdminAfterMalformedResponse() {
        stub(PRIMARY, success("initial-token"));
        stub(SECONDARY, success("replacement-token"));
        try (MockedConstruction<ScheduledThreadPoolExecutor> schedules = mockConstruction(ScheduledThreadPoolExecutor.class)) {
            AccessTokenManager manager = manager(client, config());
            assertEquals("initial-token", manager.getAccessToken());
            Runnable refresh = refreshTask(schedules);
            ReflectionTestUtils.setField(manager, "lastRefreshTime", 0L);

            stub(PRIMARY, "{broken-json");
            refresh.run();

            assertEquals("replacement-token", manager.getAccessToken());
            server.verify(2, postRequestedFor(urlPathEqualTo(PRIMARY + Constants.LOGIN_PATH)));
            server.verify(1, postRequestedFor(urlPathEqualTo(SECONDARY + Constants.LOGIN_PATH)));
        }
    }

    @Test
    void unreachableAdminIsRetriedBeforeFailingOver() {
        stub(PRIMARY, success("primary-token"), 2000L);
        stub(SECONDARY, success("secondary-token"));
        OkHttpClient shortTimeoutClient = new OkHttpClient.Builder()
                .connectTimeout(Duration.ofSeconds(1)).readTimeout(Duration.ofSeconds(1)).build();
        try (MockedConstruction<ScheduledThreadPoolExecutor> schedules = mockConstruction(ScheduledThreadPoolExecutor.class)) {
            AccessTokenManager manager = manager(shortTimeoutClient, config());

            assertEquals("secondary-token", manager.getAccessToken());
            server.verify(2, postRequestedFor(urlPathEqualTo(PRIMARY + Constants.LOGIN_PATH)));
            server.verify(1, postRequestedFor(urlPathEqualTo(SECONDARY + Constants.LOGIN_PATH)));
        } finally {
            shortTimeoutClient.connectionPool().evictAll();
            shortTimeoutClient.dispatcher().executorService().shutdownNow();
        }
    }

    @Test
    void rejectedAdminIsTriedOnlyOnceAndFailsOverImmediately() {
        stub(PRIMARY, "<html>refused</html>");
        stub(SECONDARY, success("secondary-token"));
        try (MockedConstruction<ScheduledThreadPoolExecutor> schedules = mockConstruction(ScheduledThreadPoolExecutor.class)) {
            AccessTokenManager manager = manager(client, config());

            assertEquals("secondary-token", manager.getAccessToken());
            // A rejection is a final answer, so the admin must not be asked a second time.
            server.verify(1, postRequestedFor(urlPathEqualTo(PRIMARY + Constants.LOGIN_PATH)));
            server.verify(1, postRequestedFor(urlPathEqualTo(SECONDARY + Constants.LOGIN_PATH)));
        }
    }

    @Test
    void theAdminThatAnsweredLastIsTriedFirst() {
        stub(PRIMARY, success("primary-token"));
        stub(SECONDARY, success("secondary-token"));
        try (MockedConstruction<ScheduledThreadPoolExecutor> schedules = mockConstruction(ScheduledThreadPoolExecutor.class)) {
            AccessTokenManager manager = manager(client, config());
            assertEquals("primary-token", manager.getAccessToken());
            Runnable refresh = refreshTask(schedules);
            ReflectionTestUtils.setField(manager, "lastRefreshTime", 0L);

            // The secondary admin answers, so it becomes the preferred one for the next refresh.
            stub(PRIMARY, "<html>refused</html>");
            refresh.run();
            assertEquals("secondary-token", manager.getAccessToken());

            server.resetAll();
            stub(PRIMARY, success("primary-token"));
            stub(SECONDARY, success("secondary-token"));
            ReflectionTestUtils.setField(manager, "lastRefreshTime", 0L);
            refresh.run();

            // The preferred admin is asked first, so it wins over the one that comes first in
            // the configured list.
            server.verify(1, postRequestedFor(urlPathEqualTo(SECONDARY + Constants.LOGIN_PATH)));
            server.verify(0, postRequestedFor(urlPathEqualTo(PRIMARY + Constants.LOGIN_PATH)));
        }
    }

    @Test
    void theAdminAddressesAreNormalisedBeforeTheyAreCompared() {
        stub(PRIMARY, success("primary-token"));
        stub(SECONDARY, success("secondary-token"));
        try (MockedConstruction<ScheduledThreadPoolExecutor> schedules = mockConstruction(ScheduledThreadPoolExecutor.class)) {
            HttpConfig config = config();
            // The same admin written with a trailing slash must not become a second admin.
            config.setUrl(server.baseUrl() + PRIMARY + "," + server.baseUrl() + SECONDARY + "/");
            AccessTokenManager manager = new AccessTokenManager(client, config);
            manager.login();
            assertEquals("primary-token", manager.getAccessToken());
            Runnable refresh = refreshTask(schedules);
            ReflectionTestUtils.setField(manager, "lastRefreshTime", 0L);

            stub(PRIMARY, "<html>refused</html>");
            refresh.run();

            assertEquals("secondary-token", manager.getAccessToken());
            // The trailing slash of the secondary address still matches the preferred admin.
            server.verify(1, postRequestedFor(urlPathEqualTo(SECONDARY + Constants.LOGIN_PATH)));
        }
    }

    @Test
    void theLoginPhaseIsBoundedByItsOwnBudget() {
        // Neither admin answers in time, so the phase has to stop on its own budget.
        stub(PRIMARY, success("primary-token"), 2000L);
        stub(SECONDARY, success("secondary-token"), 2000L);
        OkHttpClient noAnswerClient = new OkHttpClient.Builder()
                .connectTimeout(Duration.ofSeconds(1)).readTimeout(Duration.ofSeconds(1)).build();
        try (MockedConstruction<ScheduledThreadPoolExecutor> schedules = mockConstruction(ScheduledThreadPoolExecutor.class)) {
            // The timeout of a single call is far longer than the budget of the phase, so only the
            // phase budget can stop the attempt.
            AccessTokenManager manager = new AccessTokenManager(noAnswerClient, config(), 60000L, 1000L);
            manager.login();

            assertNull(manager.getAccessToken());
            // The phase budget stopped the attempt, so the second admin was never asked.
            server.verify(1, postRequestedFor(urlPathEqualTo(PRIMARY + Constants.LOGIN_PATH)));
            server.verify(0, postRequestedFor(urlPathEqualTo(SECONDARY + Constants.LOGIN_PATH)));
        } finally {
            noAnswerClient.connectionPool().evictAll();
            noAnswerClient.dispatcher().executorService().shutdownNow();
        }
    }

    @Test
    void theConstructionDoesNotLogInAndDoesNotBlock() {
        stub(PRIMARY, success("primary-token"));
        stub(SECONDARY, success("secondary-token"));
        try (MockedConstruction<ScheduledThreadPoolExecutor> schedules = mockConstruction(ScheduledThreadPoolExecutor.class)) {
            AccessTokenManager manager = new AccessTokenManager(client, config());

            // The construction never talks to an admin, so it cannot block on an unreachable one.
            assertNull(manager.getAccessToken());
            server.verify(0, postRequestedFor(urlPathEqualTo(PRIMARY + Constants.LOGIN_PATH)));
            server.verify(0, postRequestedFor(urlPathEqualTo(SECONDARY + Constants.LOGIN_PATH)));

            // The caller that needs a token asks for it.
            manager.login();
            assertEquals("primary-token", manager.getAccessToken());
            server.verify(1, postRequestedFor(urlPathEqualTo(PRIMARY + Constants.LOGIN_PATH)));
        }
    }

    @Test
    void theConstructionReturnsEvenWhenNoAdminAnswers() {
        // Neither admin answers, so a construction that waited for a token would block.
        stub(PRIMARY, success("primary-token"), 2000L);
        stub(SECONDARY, success("secondary-token"), 2000L);
        OkHttpClient noAnswerClient = new OkHttpClient.Builder()
                .connectTimeout(Duration.ofSeconds(1)).readTimeout(Duration.ofSeconds(1)).build();
        try (MockedConstruction<ScheduledThreadPoolExecutor> schedules = mockConstruction(ScheduledThreadPoolExecutor.class)) {
            long before = System.currentTimeMillis();
            AccessTokenManager manager = new AccessTokenManager(noAnswerClient, config());
            long elapsed = System.currentTimeMillis() - before;

            assertNull(manager.getAccessToken());
            assertTrue(elapsed < 1000L, "the construction must not wait for an admin, took " + elapsed + "ms");
        } finally {
            noAnswerClient.connectionPool().evictAll();
            noAnswerClient.dispatcher().executorService().shutdownNow();
        }
    }

    @Test
    void failedRefreshPreservesTheLastTokenAndTheNextIntervalCanRecover() {
        stub(PRIMARY, success("last-good-token"));
        stub(SECONDARY, "[]");
        try (MockedConstruction<ScheduledThreadPoolExecutor> schedules = mockConstruction(ScheduledThreadPoolExecutor.class)) {
            AccessTokenManager manager = manager(client, config());
            Runnable refresh = refreshTask(schedules);
            ReflectionTestUtils.setField(manager, "lastRefreshTime", 0L);

            stub(PRIMARY, "{broken-json");
            refresh.run();
            assertEquals("last-good-token", manager.getAccessToken());

            stub(PRIMARY, success("recovered-token"));
            refresh.run();
            assertEquals("recovered-token", manager.getAccessToken());
        }
    }

    private HttpConfig config() {
        HttpConfig config = new HttpConfig();
        config.setUrl(server.baseUrl() + PRIMARY + "," + server.baseUrl() + SECONDARY);
        config.setUsername("test-admin");
        config.setPassword("test-password");
        return config;
    }

    /**
     * Build a manager and ask it for a token.
     *
     * <p>The construction of the manager never logs in, the caller that needs a token asks for it.
     *
     * @param client the client to log in with.
     * @param config the admin configuration.
     * @return the manager with a token.
     */
    private AccessTokenManager manager(final OkHttpClient client, final HttpConfig config) {
        final AccessTokenManager manager = new AccessTokenManager(client, config);
        manager.login();
        return manager;
    }

    private void stub(final String path, final String response) {
        stub(path, response, 0L);
    }

    private void stub(final String path, final String response, final long delayMillis) {
        server.stubFor(post(urlPathEqualTo(path + Constants.LOGIN_PATH))
                .willReturn(aResponse().withStatus(200).withHeader("Content-Type", "application/json")
                        .withBody(response).withFixedDelay((int) delayMillis)));
    }

    private String success(final String token) {
        return GsonUtils.getInstance().toJson(Map.of(Constants.ADMIN_RESULT_CODE, CommonErrorCode.SUCCESSFUL,
                Constants.ADMIN_RESULT_DATA, Map.of(Constants.ADMIN_RESULT_TOKEN, token, Constants.ADMIN_RESULT_EXPIRED_TIME, 3600000L)));
    }

    private Runnable refreshTask(final MockedConstruction<ScheduledThreadPoolExecutor> schedules) {
        assertEquals(1, schedules.constructed().size());
        ArgumentCaptor<Runnable> task = ArgumentCaptor.forClass(Runnable.class);
        verify(schedules.constructed().get(0)).scheduleWithFixedDelay(task.capture(), eq(5000L), eq(5000L), eq(TimeUnit.MILLISECONDS));
        return task.getValue();
    }
}
