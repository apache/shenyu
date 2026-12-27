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

import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import com.github.tomakehurst.wiremock.WireMockServer;
import com.github.tomakehurst.wiremock.extension.responsetemplating.ResponseTemplateTransformer;
import com.google.common.collect.Lists;
import okhttp3.Call;
import okhttp3.OkHttpClient;
import okhttp3.Request;
import okhttp3.Response;
import okhttp3.ResponseBody;
import okio.Timeout;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.constant.HttpConstants;
import org.apache.shenyu.common.exception.CommonErrorCode;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.sync.data.http.config.HttpConfig;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.test.util.ReflectionTestUtils;
import wiremock.org.apache.hc.core5.http.ContentType;
import wiremock.org.apache.hc.core5.http.HttpHeaders;

import java.io.IOException;
import java.io.InterruptedIOException;
import java.net.SocketTimeoutException;
import java.net.UnknownHostException;
import java.time.Duration;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.stream.Collectors;
import javax.net.ssl.SSLHandshakeException;

import static com.github.tomakehurst.wiremock.client.WireMock.aResponse;
import static com.github.tomakehurst.wiremock.client.WireMock.post;
import static com.github.tomakehurst.wiremock.client.WireMock.urlPathEqualTo;
import static com.github.tomakehurst.wiremock.core.WireMockConfiguration.options;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * AccessTokenManagerTest.
 */
@ExtendWith(MockitoExtension.class)
public class AccessTokenManagerTest {

    /**
     * logger.
     */
    private static final Logger LOG = LoggerFactory.getLogger(AccessTokenManagerTest.class);

    /**
     * The admin address used by the login driven tests.
     */
    private static final String TEST_SERVER = "http://localhost:8080";

    private WireMockServer wireMockServer;

    private AccessTokenManager accessTokenManager;

    private HttpConfig httpConfig;

    private String accessToken;

    @Mock
    private OkHttpClient mockOkHttpClient;

    @Mock
    private Call mockCall;

    @Mock
    private Response mockResponse;

    @Mock
    private ResponseBody mockResponseBody;

    @BeforeEach
    public void before() {
        this.wireMockServer = new WireMockServer(
                options()
                        .extensions(mock(ResponseTemplateTransformer.class))
                        .dynamicPort());
        this.wireMockServer.start();
        wireMockServer.stubFor(post(urlPathEqualTo("/platform/login"))
                .willReturn(aResponse()
                        .withHeader(HttpHeaders.CONTENT_TYPE, ContentType.APPLICATION_JSON.toString())
                        .withBody(this.mockLoginResponseJson())
                        .withStatus(200))
        );

        this.httpConfig = new HttpConfig();
        httpConfig.setUrl(this.getMockServerUrl());
        // set http connection timeout
        httpConfig.setConnectionTimeout(3000);
        // set delay time
        httpConfig.setDelayTime(3);
        httpConfig.setPassword("123456");
        httpConfig.setUsername("admin");

        OkHttpClient okHttpClient = new OkHttpClient.Builder()
                .readTimeout(Duration.ofMillis(Objects.isNull(httpConfig.getReadTimeout()) ? (int) HttpConstants.CLIENT_POLLING_READ_TIMEOUT : httpConfig.getReadTimeout()))
                .connectTimeout(Duration.ofMillis(Objects.isNull(httpConfig.getConnectionTimeout()) ? HttpConstants.CLIENT_POLLING_CONNECT_TIMEOUT : httpConfig.getConnectionTimeout()))
                .writeTimeout(Duration.ofMillis(Objects.isNull(httpConfig.getWriteTimeout()) ? (int) HttpConstants.CLIENT_POLLING_WRITE_TIMEOUT : httpConfig.getWriteTimeout()))
                .build();

        this.accessTokenManager = new AccessTokenManager(okHttpClient, httpConfig);
    }

    @Test
    public void testLogin() {
        accessTokenManager.login(Lists.newArrayList(httpConfig.getUrl().split(",")));
        assertEquals(this.accessToken, accessTokenManager.getAccessToken());
    }

    @Test
    public void testLoginDoesNotLogAccessToken() {
        ch.qos.logback.classic.Logger logger = (ch.qos.logback.classic.Logger) LoggerFactory.getLogger(AccessTokenManager.class);
        ListAppender<ILoggingEvent> appender = new ListAppender<>();
        appender.setContext(logger.getLoggerContext());
        appender.start();
        logger.addAppender(appender);
        try {
            // the constructor only schedules the refresh, so the login is explicit here
            AccessTokenManager manager = new AccessTokenManager(new OkHttpClient(), httpConfig);
            manager.login();
            String logs = appender.list.stream().map(ILoggingEvent::getFormattedMessage).collect(Collectors.joining("\n"));
            assertFalse(logs.contains("fake-admin-token"), "the access token must not be logged");
            assertTrue(logs.contains("login success"));
        } finally {
            logger.detachAppender(appender);
            appender.stop();
        }
    }

    @Test
    public void testLoginWithSpecialCharactersInRequestBody() throws Exception {

        HttpConfig testConfig = new HttpConfig();
        testConfig.setUrl(TEST_SERVER);
        testConfig.setUsername("test user@domain.com");
        testConfig.setPassword("pass+word=123&456 789%test");

        Map<String, Object> tokenData = new HashMap<>();
        tokenData.put("token", "special-token");
        tokenData.put("expiredTime", 3600L);

        Map<String, Object> responseMap = new HashMap<>();
        responseMap.put("data", tokenData);
        responseMap.put("code", CommonErrorCode.SUCCESSFUL);
        String responseJson = GsonUtils.getInstance().toJson(responseMap);

        stubLoginCall(responseJson);

        AccessTokenManager testManager = createTestAccessTokenManager(mockOkHttpClient, testConfig);

        testManager.login(Lists.newArrayList(TEST_SERVER));

        assertEquals("special-token", testManager.getAccessToken());

        verify(mockOkHttpClient, times(1)).newCall(argThat(request -> {
            try {
                okio.Buffer buffer = new okio.Buffer();
                request.body().writeTo(buffer);
                Map<String, Object> bodyMap = GsonUtils.getInstance().convertToMap(buffer.readUtf8());
                return "test user@domain.com".equals(bodyMap.get(Constants.LOGIN_NAME))
                        && "pass+word=123&456 789%test".equals(bodyMap.get(Constants.PASS_WORD));
            } catch (Exception e) {
                LOG.error("request body inspection failed", e);
                return false;
            }
        }));
    }

    @Test
    public void testLoginWithEncryptionPreservesOriginalPassword() throws Exception {

        HttpConfig testConfig = new HttpConfig();

        testConfig.setUrl(TEST_SERVER);
        testConfig.setUsername("admin");
        testConfig.setPassword("original+password");
        testConfig.setAesSecretKey("1234567890123456");
        testConfig.setAesSecretIv("1234567890123456");

        final String originalPassword = testConfig.getPassword();

        Map<String, Object> tokenData = new HashMap<>();
        tokenData.put("token", "encrypted-token");
        tokenData.put("expiredTime", 3600L);

        Map<String, Object> responseMap = new HashMap<>();
        responseMap.put("data", tokenData);
        responseMap.put("code", CommonErrorCode.SUCCESSFUL);
        String responseJson = GsonUtils.getInstance().toJson(responseMap);

        stubLoginCall(responseJson);

        AccessTokenManager testManager = createTestAccessTokenManager(mockOkHttpClient, testConfig);

        testManager.login(Lists.newArrayList(TEST_SERVER));

        assertEquals("encrypted-token", testManager.getAccessToken());

        // check password overwrite
        assertEquals(originalPassword, testConfig.getPassword());

        // A login inside the refresh window is skipped, so the window is reset to make the
        // second login happen and to prove that it does not overwrite the password either.
        ReflectionTestUtils.setField(testManager, "lastRefreshTime", 0L);
        testManager.login(Lists.newArrayList(TEST_SERVER));

        assertEquals(originalPassword, testConfig.getPassword());
        verify(mockOkHttpClient, times(2)).newCall(any(Request.class));
    }

    @Test
    public void testLoginFailureWhenResponseNotSuccessful() throws Exception {

        HttpConfig testConfig = new HttpConfig();
        testConfig.setUrl(TEST_SERVER);
        testConfig.setUsername("admin");
        testConfig.setPassword("password");

        when(mockOkHttpClient.newCall(any(Request.class))).thenReturn(mockCall);
        when(mockCall.timeout()).thenReturn(new Timeout());
        when(mockCall.execute()).thenReturn(mockResponse);
        when(mockResponse.isSuccessful()).thenReturn(false);

        AccessTokenManager testManager = createTestAccessTokenManager(mockOkHttpClient, testConfig);

        testManager.login(Lists.newArrayList(TEST_SERVER));

        assertNull(testManager.getAccessToken());
    }

    @Test
    public void testLoginFailureWhenExpiredTimeMissing() throws Exception {
        HttpConfig testConfig = new HttpConfig();
        testConfig.setUrl(TEST_SERVER);
        testConfig.setUsername("admin");
        testConfig.setPassword("password");

        Map<String, Object> tokenData = new HashMap<>();
        tokenData.put("token", "token");
        Map<String, Object> responseMap = new HashMap<>();
        responseMap.put("data", tokenData);
        responseMap.put("code", CommonErrorCode.SUCCESSFUL);

        stubLoginCall(GsonUtils.getInstance().toJson(responseMap));

        AccessTokenManager testManager = createTestAccessTokenManager(mockOkHttpClient, testConfig);

        testManager.login(Lists.newArrayList(TEST_SERVER));

        assertNull(testManager.getAccessToken());
    }

    @Test
    public void testLoginFailureWhenDataNull() throws Exception {
        HttpConfig testConfig = new HttpConfig();
        testConfig.setUrl(TEST_SERVER);
        testConfig.setUsername("admin");
        testConfig.setPassword("password");

        Map<String, Object> responseMap = new HashMap<>();
        responseMap.put("data", null);
        responseMap.put("code", CommonErrorCode.SUCCESSFUL);

        stubLoginCall(GsonUtils.getInstance().toJson(responseMap));

        AccessTokenManager testManager = createTestAccessTokenManager(mockOkHttpClient, testConfig);

        testManager.login(Lists.newArrayList(TEST_SERVER));

        assertNull(testManager.getAccessToken());
    }

    @Test
    public void testLoginFailureWhenExpiredTimeIsString() throws Exception {
        HttpConfig testConfig = new HttpConfig();
        testConfig.setUrl(TEST_SERVER);
        testConfig.setUsername("admin");
        testConfig.setPassword("password");

        Map<String, Object> tokenData = new HashMap<>();
        tokenData.put("token", "token");
        tokenData.put("expiredTime", "1800");
        Map<String, Object> responseMap = new HashMap<>();
        responseMap.put("data", tokenData);
        responseMap.put("code", CommonErrorCode.SUCCESSFUL);

        stubLoginCall(GsonUtils.getInstance().toJson(responseMap));

        AccessTokenManager testManager = createTestAccessTokenManager(mockOkHttpClient, testConfig);

        testManager.login(Lists.newArrayList(TEST_SERVER));

        assertNull(testManager.getAccessToken());
    }

    @Test
    public void testLoginIOException() throws Exception {

        HttpConfig testConfig = new HttpConfig();

        testConfig.setUrl(TEST_SERVER);
        testConfig.setUsername("admin");
        testConfig.setPassword("password");

        when(mockOkHttpClient.newCall(any(Request.class))).thenReturn(mockCall);
        when(mockCall.timeout()).thenReturn(new Timeout());
        when(mockCall.execute()).thenThrow(new IOException("Network error"));

        AccessTokenManager testManager = createTestAccessTokenManager(mockOkHttpClient, testConfig);

        testManager.login(Lists.newArrayList(TEST_SERVER));

        assertNull(testManager.getAccessToken());
    }

    @Test
    public void testLoginWithOkHttpTimeoutIsRetried() throws Exception {

        HttpConfig testConfig = new HttpConfig();
        testConfig.setUrl(TEST_SERVER);
        testConfig.setUsername("admin");
        testConfig.setPassword("password");

        // The dedicated timeout of the login call is reported as a plain interruption that says
        // "timeout", so the admin did not answer and the attempt deserves a retry.
        when(mockOkHttpClient.newCall(any(Request.class))).thenReturn(mockCall);
        when(mockCall.timeout()).thenReturn(new Timeout());
        when(mockCall.execute()).thenThrow(new InterruptedIOException("timeout"));

        AccessTokenManager testManager = createTestAccessTokenManager(mockOkHttpClient, testConfig);

        testManager.login(Lists.newArrayList(TEST_SERVER));

        assertNull(testManager.getAccessToken());
        verify(mockOkHttpClient, times(2)).newCall(any(Request.class));
    }

    @Test
    public void testLoginWithInterruptedCallIsNotRetried() throws Exception {

        HttpConfig testConfig = new HttpConfig();
        testConfig.setUrl(TEST_SERVER);
        testConfig.setUsername("admin");
        testConfig.setPassword("password");

        // An interrupted call means the caller gave up, not that the admin did not answer.
        when(mockOkHttpClient.newCall(any(Request.class))).thenReturn(mockCall);
        when(mockCall.timeout()).thenReturn(new Timeout());
        when(mockCall.execute()).thenThrow(new InterruptedIOException("interrupted"));

        AccessTokenManager testManager = createTestAccessTokenManager(mockOkHttpClient, testConfig);

        testManager.login(Lists.newArrayList(TEST_SERVER));

        assertNull(testManager.getAccessToken());
        // The admin is asked exactly once, an interrupted call is not worth a retry.
        verify(mockOkHttpClient, times(1)).newCall(any(Request.class));
    }

    @Test
    public void testLoginWithCancelledCallIsNotRetried() throws Exception {

        HttpConfig testConfig = new HttpConfig();
        testConfig.setUrl(TEST_SERVER);
        testConfig.setUsername("admin");
        testConfig.setPassword("password");

        // A cancelled call means the caller gave up, not that the admin did not answer.
        when(mockOkHttpClient.newCall(any(Request.class))).thenReturn(mockCall);
        when(mockCall.timeout()).thenReturn(new Timeout());
        when(mockCall.execute()).thenThrow(new IOException("Canceled"));

        AccessTokenManager testManager = createTestAccessTokenManager(mockOkHttpClient, testConfig);

        testManager.login(Lists.newArrayList(TEST_SERVER));

        assertNull(testManager.getAccessToken());
        // The admin is asked exactly once, a cancelled call is not worth a retry.
        verify(mockOkHttpClient, times(1)).newCall(any(Request.class));
    }

    @Test
    public void testLoginWithPermanentFailureIsNotRetried() throws Exception {

        HttpConfig testConfig = new HttpConfig();
        testConfig.setUrl(TEST_SERVER);
        testConfig.setUsername("admin");
        testConfig.setPassword("password");

        // An unknown host never answers and never will, so a second attempt is pointless.
        when(mockOkHttpClient.newCall(any(Request.class))).thenReturn(mockCall);
        when(mockCall.timeout()).thenReturn(new Timeout());
        when(mockCall.execute()).thenThrow(new UnknownHostException("no-such-admin.invalid"));

        AccessTokenManager testManager = createTestAccessTokenManager(mockOkHttpClient, testConfig);

        testManager.login(Lists.newArrayList(TEST_SERVER));

        assertNull(testManager.getAccessToken());
        // The admin is asked exactly once, a permanent failure is not worth a retry.
        verify(mockOkHttpClient, times(1)).newCall(any(Request.class));
    }

    @Test
    public void testLoginWithTlsFailureIsNotRetried() throws Exception {

        HttpConfig testConfig = new HttpConfig();
        testConfig.setUrl(TEST_SERVER);
        testConfig.setUsername("admin");
        testConfig.setPassword("password");

        // A TLS handshake failure is permanent for this attempt, so a second attempt is pointless.
        when(mockOkHttpClient.newCall(any(Request.class))).thenReturn(mockCall);
        when(mockCall.timeout()).thenReturn(new Timeout());
        when(mockCall.execute()).thenThrow(new SSLHandshakeException("handshake failed"));

        AccessTokenManager testManager = createTestAccessTokenManager(mockOkHttpClient, testConfig);

        testManager.login(Lists.newArrayList(TEST_SERVER));

        assertNull(testManager.getAccessToken());
        verify(mockOkHttpClient, times(1)).newCall(any(Request.class));
    }

    @Test
    public void testLoginWithTimeoutIsRetried() throws Exception {

        HttpConfig testConfig = new HttpConfig();
        testConfig.setUrl(TEST_SERVER);
        testConfig.setUsername("admin");
        testConfig.setPassword("password");

        // A read timeout means the admin did not answer, so the attempt is worth a retry.
        when(mockOkHttpClient.newCall(any(Request.class))).thenReturn(mockCall);
        when(mockCall.timeout()).thenReturn(new Timeout());
        when(mockCall.execute()).thenThrow(new SocketTimeoutException("timeout"));

        AccessTokenManager testManager = createTestAccessTokenManager(mockOkHttpClient, testConfig);

        testManager.login(Lists.newArrayList(TEST_SERVER));

        assertNull(testManager.getAccessToken());
        verify(mockOkHttpClient, times(2)).newCall(any(Request.class));
    }

    @Test
    public void testLoginWithResponseBodyTimeoutIsNotRetried() throws Exception {

        HttpConfig testConfig = new HttpConfig();
        testConfig.setUrl(TEST_SERVER);
        testConfig.setUsername("admin");
        testConfig.setPassword("password");

        // Once response headers arrive, a body read timeout is a truncated response, not no answer.
        when(mockOkHttpClient.newCall(any(Request.class))).thenReturn(mockCall);
        when(mockCall.timeout()).thenReturn(new Timeout());
        when(mockCall.execute()).thenReturn(mockResponse);
        when(mockResponse.isSuccessful()).thenReturn(true);
        when(mockResponse.body()).thenReturn(mockResponseBody);
        when(mockResponseBody.string()).thenThrow(new SocketTimeoutException("timeout"));

        AccessTokenManager testManager = createTestAccessTokenManager(mockOkHttpClient, testConfig);

        testManager.login(Lists.newArrayList(TEST_SERVER));

        assertNull(testManager.getAccessToken());
        verify(mockOkHttpClient, times(1)).newCall(any(Request.class));
    }

    /**
     * Stub the login call with a successful answer.
     *
     * @param responseJson the body of the answer.
     * @throws IOException when the mocked call cannot be set up.
     */
    private void stubLoginCall(final String responseJson) throws IOException {
        when(mockOkHttpClient.newCall(any(Request.class))).thenReturn(mockCall);
        when(mockCall.timeout()).thenReturn(new Timeout());
        when(mockCall.execute()).thenReturn(mockResponse);
        when(mockResponse.isSuccessful()).thenReturn(true);
        when(mockResponse.body()).thenReturn(mockResponseBody);
        when(mockResponseBody.string()).thenReturn(responseJson);
    }

    /**
     * For testing only, create AccessTokenManager without starting the scheduled task.
     */
    private AccessTokenManager createTestAccessTokenManager(final OkHttpClient okHttpClient, final HttpConfig config) {
        return new AccessTokenManager(okHttpClient, config) {

            @Override
            void start(final List<String> servers) {
            }
        };
    }

    // mock configs fetch api response
    private String mockLoginResponseJson() {
        Map<String, Object> data = new HashMap<>();
        data.put("token", "fake-admin-token");
        this.accessToken = "fake-admin-token";
        data.put("expiredTime", 24 * 60 * 60 * 1000);
        Map<String, Object> result = new HashMap<>();
        result.put("data", data);
        result.put("code", CommonErrorCode.SUCCESSFUL);
        return GsonUtils.getInstance().toJson(result);
    }

    private String getMockServerUrl() {
        return "http://127.0.0.1:" + wireMockServer.port();
    }
}
