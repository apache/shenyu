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
import com.github.tomakehurst.wiremock.extension.responsetemplating.ResponseTemplateTransformer;
import com.github.tomakehurst.wiremock.stubbing.StubMapping;
import com.google.gson.JsonParser;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.constant.HttpConstants;
import org.apache.shenyu.common.dto.ConfigData;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.exception.CommonErrorCode;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.sync.data.api.AuthDataSubscriber;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Signal;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder;
import org.apache.shenyu.sync.data.api.MetaDataSubscriber;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.apache.shenyu.sync.data.api.ProxySelectorDataSubscriber;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamDataSubscriber;
import org.apache.shenyu.sync.data.api.AiProxyApiKeyDataSubscriber;
import org.apache.shenyu.sync.data.http.config.HttpConfig;
import org.apache.shenyu.sync.data.http.refresh.AbstractDataRefresh;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.ArgumentCaptor;
import org.mockito.junit.jupiter.MockitoExtension;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.test.util.ReflectionTestUtils;

import okhttp3.OkHttpClient;
import wiremock.org.apache.hc.core5.http.ContentType;
import wiremock.org.apache.hc.core5.http.HttpHeaders;

import java.io.IOException;
import java.sql.Timestamp;
import java.time.Duration;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;

import static com.github.tomakehurst.wiremock.client.WireMock.aResponse;
import static com.github.tomakehurst.wiremock.client.WireMock.absent;
import static com.github.tomakehurst.wiremock.client.WireMock.any;
import static com.github.tomakehurst.wiremock.client.WireMock.anyRequestedFor;
import static com.github.tomakehurst.wiremock.client.WireMock.equalTo;
import static com.github.tomakehurst.wiremock.client.WireMock.get;
import static com.github.tomakehurst.wiremock.client.WireMock.getRequestedFor;
import static com.github.tomakehurst.wiremock.client.WireMock.moreThanOrExactly;
import static com.github.tomakehurst.wiremock.client.WireMock.post;
import static com.github.tomakehurst.wiremock.client.WireMock.urlPathEqualTo;
import static com.github.tomakehurst.wiremock.core.WireMockConfiguration.options;
import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.atLeastOnce;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

@ExtendWith(MockitoExtension.class)
public final class HttpSyncDataServiceTest {

    /**
     * logger.
     */
    private static final Logger LOG = LoggerFactory.getLogger(HttpSyncDataServiceTest.class);

    private WireMockServer wireMockServer;

    private PluginDataSubscriber pluginDataSubscriber;

    private MetaDataSubscriber metaDataSubscriber;

    private AuthDataSubscriber authDataSubscriber;

    private ProxySelectorDataSubscriber proxySelectorDataSubscriber;

    private DiscoveryUpstreamDataSubscriber discoveryUpstreamDataSubscriber;

    private HttpSyncDataService httpSyncDataService;

    private AccessTokenManager accessTokenManager;

    private ShenyuConfig shenyuConfig;

    @BeforeEach
    public void before() {
        Map<?, ?> groupCache = (Map<?, ?>) ReflectionTestUtils.getField(AbstractDataRefresh.class, "GROUP_CACHE");
        Objects.requireNonNull(groupCache).clear();
        this.wireMockServer = new WireMockServer(
                options()
                        .extensions(mock(ResponseTemplateTransformer.class))
                        .dynamicPort());
        this.wireMockServer.start();
        wireMockServer.stubFor(post(urlPathEqualTo("/platform/login"))
                .willReturn(aResponse()
                        .withHeader(HttpHeaders.CONTENT_TYPE, ContentType.APPLICATION_JSON.toString())
                        .withBody(this.mockLoginResponseJson("token"))
                        .withStatus(200))
        );
        wireMockServer.stubFor(get(urlPathEqualTo("/configs/fetch"))
                .willReturn(aResponse()
                        .withHeader(HttpHeaders.CONTENT_TYPE, ContentType.APPLICATION_JSON.toString())
                        .withBody(this.mockConfigsFetchResponseJson())
                        .withStatus(200))
        );
        wireMockServer.stubFor(post(urlPathEqualTo("/configs/listener"))
                .willReturn(aResponse()
                        .withHeader(HttpHeaders.CONTENT_TYPE, ContentType.APPLICATION_JSON.toString())
                        .withBody(this.mockConfigsListenResponseJson())
                        .withStatus(200))
        );
    }

    private void startService(final boolean compact) {
        startService(compact, mock(PluginDataSubscriber.class));
    }

    private void startService(final boolean compact, final PluginDataSubscriber subscriber) {
        HttpConfig httpConfig = new HttpConfig();
        httpConfig.setCompactDiscoveryPayload(compact);
        httpConfig.setUrl(this.getMockServerUrl());
        // set http connection timeout
        httpConfig.setConnectionTimeout(3000);
        // set delay time
        httpConfig.setDelayTime(3);
        httpConfig.setPassword("123456");
        httpConfig.setUsername("admin");
        this.pluginDataSubscriber = subscriber;
        this.metaDataSubscriber = mock(MetaDataSubscriber.class);
        this.authDataSubscriber = mock(AuthDataSubscriber.class);
        this.proxySelectorDataSubscriber = mock(ProxySelectorDataSubscriber.class);
        this.discoveryUpstreamDataSubscriber = mock(DiscoveryUpstreamDataSubscriber.class);
        this.shenyuConfig = new ShenyuConfig();

        OkHttpClient okHttpClient = new OkHttpClient.Builder()
                .readTimeout(Duration.ofMillis(Objects.isNull(httpConfig.getReadTimeout()) ? (int) HttpConstants.CLIENT_POLLING_READ_TIMEOUT : httpConfig.getReadTimeout()))
                .connectTimeout(Duration.ofMillis(Objects.isNull(httpConfig.getConnectionTimeout()) ? HttpConstants.CLIENT_POLLING_CONNECT_TIMEOUT : httpConfig.getConnectionTimeout()))
                .writeTimeout(Duration.ofMillis(Objects.isNull(httpConfig.getWriteTimeout()) ? (int) HttpConstants.CLIENT_POLLING_WRITE_TIMEOUT : httpConfig.getWriteTimeout()))
                .build();

        this.accessTokenManager = new AccessTokenManager(okHttpClient, httpConfig);
        this.httpSyncDataService = new HttpSyncDataService(httpConfig, pluginDataSubscriber, new OkHttpClient(),
                Collections.singletonList(metaDataSubscriber), Collections.singletonList(authDataSubscriber), Collections.singletonList(proxySelectorDataSubscriber),
                Collections.singletonList(discoveryUpstreamDataSubscriber),
                Collections.<AiProxyApiKeyDataSubscriber>emptyList(),
                accessTokenManager, shenyuConfig);
    }

    @AfterEach
    public void after() {
        try {
            httpSyncDataService.close();
        } catch (Exception e) {
            LOG.error(e.getMessage(), e);
        }
        accessTokenManager.close();
        AtomicBoolean running = (AtomicBoolean) ReflectionTestUtils.getField(httpSyncDataService, "RUNNING");
        assertFalse(Objects.requireNonNull(running).get());
        wireMockServer.stop();
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    public void testFetchFromLegacyAdmin(final boolean compact) {
        startService(compact);
        wireMockServer.verify(moreThanOrExactly(1), getRequestedFor(urlPathEqualTo("/configs/fetch"))
                .withHeader(Constants.X_SHENYU_DISCOVERY_PAYLOAD, compact ? equalTo(Constants.COMPACT_DISCOVERY_PAYLOAD_V1) : absent()));
        AtomicBoolean running = (AtomicBoolean) ReflectionTestUtils.getField(httpSyncDataService, "RUNNING");
        assertTrue(Objects.requireNonNull(running).get());

        verify(pluginDataSubscriber, atLeastOnce()).preparePluginRefresh(eq(shenyuConfig.getNamespace()), anyList());
        verify(pluginDataSubscriber, atLeastOnce()).trySubscribePlugin(PluginData.builder()
                .id("9").name("hystrix").role("0").enabled(false).namespaceId(shenyuConfig.getNamespace()).build());
        verify(metaDataSubscriber, atLeastOnce()).refresh();
        verify(authDataSubscriber, atLeastOnce()).refresh();
        verify(proxySelectorDataSubscriber, atLeastOnce()).refresh();
    }

    @Test
    void closingWhileAListenerRequestIsInFlightDoesNotSendAnyRetries() throws Exception {
        this.pluginDataSubscriber = mock(PluginDataSubscriber.class);
        CountDownLatch entered = new CountDownLatch(1);
        CountDownLatch release = new CountDownLatch(1);
        AtomicInteger attempts = new AtomicInteger();
        final OkHttpClient client = new OkHttpClient.Builder().addInterceptor(call -> {
            if (!"/configs/listener".equals(call.request().url().encodedPath())) {
                return call.proceed(call.request());
            }
            attempts.incrementAndGet();
            entered.countDown();
            try {
                release.await(5, TimeUnit.SECONDS);
            } catch (InterruptedException ex) {
                Thread.currentThread().interrupt();
            }
            throw new IOException("listener disconnected");
        }).build();
        HttpConfig http = new HttpConfig();
        http.setUrl(getMockServerUrl());
        accessTokenManager = mock(AccessTokenManager.class);
        when(accessTokenManager.getAccessToken()).thenReturn("test");
        httpSyncDataService = new HttpSyncDataService(http, pluginDataSubscriber, client, List.of(), List.of(), List.of(), List.of(), List.of(),
                accessTokenManager, new ShenyuConfig());
        ExecutorService worker = (ExecutorService) ReflectionTestUtils.getField(httpSyncDataService, "executor");
        try {
            assertTrue(entered.await(5, TimeUnit.SECONDS));
            httpSyncDataService.close();
            release.countDown();
            assertTrue(Objects.requireNonNull(worker).awaitTermination(5, TimeUnit.SECONDS));
            assertEquals(1, attempts.get());
        } finally {
            release.countDown();
            httpSyncDataService.close();
        }
    }

    @Test
    void initialFetchUsesRecorderBeforeStartingLongPolling() {
        ObservedSubscriber subscriber = mock(ObservedSubscriber.class);
        ConfigLifecycleRecorder recorder = mock(ConfigLifecycleRecorder.class);
        ConfigLifecycleRecorder.Channel channel = mock(ConfigLifecycleRecorder.Channel.class);
        ConfigLifecycleRecorder.Delivery auth = mock(ConfigLifecycleRecorder.Delivery.class);
        when(subscriber.recorder()).thenReturn(recorder);
        when(recorder.channel(false)).thenReturn(channel);
        when(channel.begin(ConfigGroupEnum.APP_AUTH, null, true)).thenReturn(auth);
        startService(false, subscriber);
        var order = org.mockito.Mockito.inOrder(auth, authDataSubscriber);
        order.verify(auth).signal(Signal.ADVANCED, 0);
        order.verify(authDataSubscriber).refresh();
        order.verify(auth).signal(Signal.UPDATED, 0);
        order.verify(auth).close();
    }

    @Test
    public void testNegotiatedDiscoverySnapshotReachesSubscriber() {
        String response = """
                {"code":200,"data":{"DISCOVER_UPSTREAM":{"md5":"snapshot","lastModifyTime":41,"data":[
                  {"namespaceId":"test","pluginName":"divide","selectorId":"selector","selectorName":"orders","upstreamDataList":[
                    {"protocol":"http://","url":"orders.test:8080","status":1,"weight":7,
                     "props":"{\\"zone\\":\\"east\\"}","dateCreated":"2026-01-02 10:20:30"}]}]}}}
                """;
        wireMockServer.stubFor(get(urlPathEqualTo("/configs/fetch")).atPriority(1)
                .withQueryParam("groupKeys", equalTo(ConfigGroupEnum.DISCOVER_UPSTREAM.name()))
                .withHeader(Constants.X_SHENYU_DISCOVERY_PAYLOAD, equalTo(Constants.COMPACT_DISCOVERY_PAYLOAD_V1))
                .willReturn(aResponse().withHeader(HttpHeaders.CONTENT_TYPE, ContentType.APPLICATION_JSON.toString()).withBody(response)));

        startService(true);

        ArgumentCaptor<DiscoverySyncData> event = ArgumentCaptor.forClass(DiscoverySyncData.class);
        verify(discoveryUpstreamDataSubscriber).onSubscribe(event.capture());
        DiscoverySyncData discovery = event.getValue();
        assertEquals("test", discovery.getNamespaceId());
        assertEquals("divide", discovery.getPluginName());
        assertEquals("selector", discovery.getSelectorId());
        assertEquals("orders", discovery.getSelectorName());
        assertEquals(1, discovery.getUpstreamDataList().size());
        DiscoveryUpstreamData upstream = discovery.getUpstreamDataList().get(0);
        assertEquals("orders.test:8080", upstream.getUrl());
        assertEquals(7, upstream.getWeight());
        assertEquals("http://", upstream.getProtocol());
        assertEquals("{\"zone\":\"east\"}", upstream.getProps());
        assertEquals(Timestamp.valueOf("2026-01-02 10:20:30"), upstream.getDateCreated());
    }

    @Test
    void malformedFetchAndListenerGroupsReportParseFailuresBeforeRetry() {
        startService(false);
        httpSyncDataService.close();
        ConfigLifecycleRecorder.Channel channel = mock(ConfigLifecycleRecorder.Channel.class);
        assertThrows(NullPointerException.class, () -> ReflectionTestUtils.invokeMethod(httpSyncDataService, "updateCacheWithJson", "{}", channel));
        for (String input : List.of("[\"FUTURE_GROUP\"]", "[null]")) {
            assertThrows(NullPointerException.class, () -> ReflectionTestUtils.invokeMethod(httpSyncDataService, "fetchChanges",
                    getMockServerUrl(), channel, JsonParser.parseString(input).getAsJsonArray()));
        }
        verify(channel, org.mockito.Mockito.times(3)).signal(Signal.PARSE_ERROR, 0);
        org.mockito.Mockito.verifyNoMoreInteractions(channel);
    }

    @Test
    public void testDoLongPollingIgnoresResponseWithoutData() {
        startService(false);
        httpSyncDataService.close();
        assertAll(
                () -> assertLongPollingResponseIgnored("{\"code\":500,\"message\":\"error\"}"),
                () -> assertLongPollingResponseIgnored("{\"data\":null}"),
                () -> assertLongPollingResponseIgnored("null"),
                () -> assertLongPollingResponseIgnored("")
        );
    }

    @ParameterizedTest
    @CsvSource({"/configs/listener, 401, new-token", "/configs/fetch, 401, new-token", "/configs/listener, 500, token", "/configs/fetch, 500, token"})
    void aTokenRejectedByTheAdminIsReplaced(final String path, final int status, final String nextToken) {
        startService(false);
        httpSyncDataService.close();
        wireMockServer.stubFor(post(urlPathEqualTo("/platform/login")).atPriority(1).willReturn(aResponse()
                .withHeader(HttpHeaders.CONTENT_TYPE, ContentType.APPLICATION_JSON.toString()).withBody(this.mockLoginResponseJson("new-token"))));
        StubMapping failure = wireMockServer.stubFor(any(urlPathEqualTo(path)).atPriority(1).willReturn(aResponse().withStatus(status)));
        assertThrows(ShenyuException.class, () -> requestConfigs(path));
        // the scheduled refresh of the token calls the same method
        accessTokenManager.login();
        wireMockServer.removeStub(failure);
        wireMockServer.resetRequests();

        requestConfigs(path);

        assertEquals(nextToken, accessTokenManager.getAccessToken());
        wireMockServer.verify(moreThanOrExactly(1), anyRequestedFor(urlPathEqualTo(path)).withHeader(Constants.X_ACCESS_TOKEN, equalTo(nextToken)));
    }

    private void requestConfigs(final String path) {
        if (path.endsWith("listener")) {
            ReflectionTestUtils.invokeMethod(httpSyncDataService, "doLongPolling", getMockServerUrl(), ConfigLifecycleRecorder.Channel.NONE);
        } else {
            ReflectionTestUtils.invokeMethod(httpSyncDataService, "doFetchGroupConfig", getMockServerUrl(),
                    ConfigLifecycleRecorder.Channel.NONE, new ConfigGroupEnum[] {ConfigGroupEnum.PLUGIN});
        }
    }

    private void assertLongPollingResponseIgnored(final String responseBody) {
        StubMapping stubMapping = wireMockServer.stubFor(post(urlPathEqualTo("/configs/listener"))
                .atPriority(1)
                .willReturn(aResponse()
                        .withHeader(HttpHeaders.CONTENT_TYPE, ContentType.APPLICATION_JSON.toString())
                        .withBody(responseBody)
                        .withStatus(200))
        );

        try {
            assertDoesNotThrow(() -> {
                ReflectionTestUtils.invokeMethod(httpSyncDataService, "doLongPolling", getMockServerUrl(), ConfigLifecycleRecorder.Channel.NONE);
            });
        } finally {
            wireMockServer.removeStub(stubMapping);
        }
    }

    private String getMockServerUrl() {
        return "http://127.0.0.1:" + wireMockServer.port();
    }

    // mock configs listen api response
    private String mockConfigsListenResponseJson() {
        return "{\"code\":200,\"message\":\"success\",\"data\":[\"PLUGIN\"]}";
    }

    // mock configs fetch api response
    private String mockConfigsFetchResponseJson() {
        ConfigData<?> emptyData = new ConfigData<>()
                .setLastModifyTime(System.currentTimeMillis()).setData(Collections.emptyList())
                .setMd5("d751713988987e9331980363e24189cf");
        ConfigData<?> pluginData = new ConfigData<>()
                .setLastModifyTime(System.currentTimeMillis())
                .setData(Collections.singletonList(PluginData.builder()
                        .id("9")
                        .name("hystrix")
                        .role("0")
                        .enabled(false)
                        .build()))
                .setMd5("1298d5a533d0f896c60cbeca1ec7b017");
        Map<String, Object> data = new HashMap<>();
        data.put(ConfigGroupEnum.PLUGIN.name(), pluginData);
        data.put(ConfigGroupEnum.META_DATA.name(), emptyData);
        data.put(ConfigGroupEnum.APP_AUTH.name(), emptyData);
        data.put(ConfigGroupEnum.SELECTOR.name(), emptyData);
        data.put(ConfigGroupEnum.RULE.name(), emptyData);
        data.put(ConfigGroupEnum.PROXY_SELECTOR.name(), emptyData);
        Map<String, Object> response = new HashMap<>();
        response.put("data", data);
        response.put("code", 200);
        return GsonUtils.getInstance().toJson(response);
    }

    // mock configs fetch api response
    private String mockLoginResponseJson(final String token) {
        Map<String, Object> result = new HashMap<>();
        Map<String, Object> data = new HashMap<>();
        data.put("token", token);
        data.put("expiredTime", 24 * 60 * 60 * 1000);
        result.put("data", data);
        result.put("code", CommonErrorCode.SUCCESSFUL);
        return GsonUtils.getInstance().toJson(result);
    }

    private interface ObservedSubscriber extends PluginDataSubscriber, ConfigLifecycleRecorder.Provider {
    }
}
