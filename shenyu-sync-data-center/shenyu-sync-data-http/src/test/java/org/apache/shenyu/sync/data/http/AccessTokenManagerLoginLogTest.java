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

import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import com.github.tomakehurst.wiremock.WireMockServer;
import okhttp3.OkHttpClient;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.exception.CommonErrorCode;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.sync.data.http.config.HttpConfig;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.MockedConstruction;
import org.slf4j.LoggerFactory;

import java.time.Duration;
import java.util.Map;
import java.util.concurrent.ScheduledThreadPoolExecutor;
import java.util.stream.Collectors;

import static com.github.tomakehurst.wiremock.client.WireMock.aResponse;
import static com.github.tomakehurst.wiremock.client.WireMock.post;
import static com.github.tomakehurst.wiremock.client.WireMock.urlPathEqualTo;
import static com.github.tomakehurst.wiremock.core.WireMockConfiguration.options;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mockConstruction;

/**
 * Verifies that a successful Admin login never writes the access token to the logs.
 */
class AccessTokenManagerLoginLogTest {

    private static final String TOKEN = "super-secret-access-token-123";

    private WireMockServer server;

    private OkHttpClient client;

    @BeforeEach
    void setUp() {
        server = new WireMockServer(options().dynamicPort());
        server.start();
        client = new OkHttpClient.Builder().connectTimeout(Duration.ofSeconds(3)).readTimeout(Duration.ofSeconds(30)).build();
    }

    @AfterEach
    void tearDown() {
        client.connectionPool().evictAll();
        client.dispatcher().executorService().shutdownNow();
        server.stop();
    }

    @Test
    void successfulLoginLogsMetadataButNotTheToken() {
        server.stubFor(post(urlPathEqualTo("/admin" + Constants.LOGIN_PATH))
                .willReturn(aResponse().withStatus(200).withHeader("Content-Type", "application/json")
                        .withBody(success(TOKEN))));
        Logger logger = (Logger) LoggerFactory.getLogger(AccessTokenManager.class);
        ListAppender<ILoggingEvent> appender = new ListAppender<>();
        appender.start();
        logger.addAppender(appender);
        try (MockedConstruction<ScheduledThreadPoolExecutor> ignored = mockConstruction(ScheduledThreadPoolExecutor.class)) {
            HttpConfig config = new HttpConfig();
            config.setUrl(server.baseUrl() + "/admin");
            config.setUsername("test-admin");
            config.setPassword("test-password");
            AccessTokenManager manager = new AccessTokenManager(client, config);
            manager.login();
            assertEquals(TOKEN, manager.getAccessToken());
        } finally {
            logger.detachAppender(appender);
        }
        String logs = appender.list.stream().map(ILoggingEvent::getFormattedMessage).collect(Collectors.joining("\n"));
        long successEvents = appender.list.stream()
                .map(ILoggingEvent::getFormattedMessage)
                .filter(message -> message.contains("login success"))
                .count();
        assertEquals(1L, successEvents, "one login must emit exactly one success event: " + logs);
        assertFalse(logs.contains(TOKEN), "the access token must not appear in the logs: " + logs);
        assertTrue(logs.contains("login success"), "the login result must still be logged: " + logs);
        assertTrue(logs.contains("tokenLifetimeMs: 3600000"), "token lifetime in milliseconds must be logged: " + logs);
        assertFalse(logs.contains("expiredTime"), "a lifetime must not be logged as an expiry timestamp: " + logs);
        assertFalse(logs.contains("expires at"), "a lifetime must not be logged as an expiry instant: " + logs);
    }

    private String success(final String token) {
        return GsonUtils.getInstance().toJson(Map.of(Constants.ADMIN_RESULT_CODE, CommonErrorCode.SUCCESSFUL,
                Constants.ADMIN_RESULT_DATA, Map.of(Constants.ADMIN_RESULT_TOKEN, token, Constants.ADMIN_RESULT_EXPIRED_TIME, 3600000L)));
    }
}
