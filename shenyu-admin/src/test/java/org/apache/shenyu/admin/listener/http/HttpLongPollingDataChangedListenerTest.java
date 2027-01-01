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

package org.apache.shenyu.admin.listener.http;

import jakarta.servlet.AsyncContext;
import jakarta.servlet.AsyncEvent;
import jakarta.servlet.http.HttpServletRequest;
import org.apache.shenyu.admin.config.properties.HttpSyncProperties;
import org.apache.shenyu.admin.config.properties.InstanceRetentionProperties;
import org.apache.shenyu.admin.listener.AbstractDataChangedListener;
import org.apache.shenyu.admin.listener.ConfigDataCache;
import org.apache.shenyu.admin.model.event.instance.InstanceInfoReportEvent;
import org.apache.shenyu.admin.model.result.ShenyuAdminResult;
import org.apache.shenyu.admin.model.vo.InstanceInfoVO;
import org.apache.shenyu.admin.model.vo.NamespaceVO;
import org.apache.shenyu.admin.service.AppAuthService;
import org.apache.shenyu.admin.service.InstanceInfoService;
import org.apache.shenyu.admin.service.NamespaceService;
import org.apache.shenyu.admin.service.SelectorService;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingGuard;
import org.apache.shenyu.admin.service.impl.InstanceCheckService;
import org.apache.shenyu.admin.service.publish.InstanceInfoReportEventPublisher;
import org.apache.shenyu.admin.spring.SpringBeanUtils;
import org.apache.shenyu.admin.utils.ShenyuResultMessage;
import org.apache.shenyu.common.constant.InstanceTypeConstants;
import org.apache.shenyu.common.dto.AppAuthData;
import org.apache.shenyu.common.dto.ConfigData;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.ProxySelectorData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.enums.InstanceStatusEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.GsonUtils;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.Mockito;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;
import org.springframework.context.ApplicationContext;
import org.springframework.http.MediaType;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;
import org.springframework.test.util.ReflectionTestUtils;

import java.io.UnsupportedEncodingException;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.ArrayBlockingQueue;
import java.util.concurrent.BlockingQueue;
import java.util.concurrent.ConcurrentMap;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.ScheduledFuture;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;

/**
 * The TestCase for {@link HttpLongPollingDataChangedListener}.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class HttpLongPollingDataChangedListenerTest {

    private static final String X_REAL_IP = "X-Real-IP";

    private static final String X_FORWARDED_FOR = "X-Forwarded-For";

    private static final String DEFAULT_NAMESPACE = "649330b6-c2d7-4edc-be8e-8a54df9eb385";

    @Mock
    private HttpSyncProperties httpSyncProperties;

    private HttpLongPollingDataChangedListener listener;

    private MockHttpServletRequest httpServletRequest;

    private MockHttpServletResponse httpServletResponse;

    @Mock
    private InstanceInfoReportEventPublisher instanceInfoReportEventPublisher;

    @Mock
    private ApplicationContext applicationContext;

    @BeforeEach
    public void setUp() {
        Mockito.when(httpSyncProperties.getRefreshInterval()).thenReturn(Duration.ofSeconds(30));
        Mockito.when(httpSyncProperties.getNotifyBatchSize()).thenReturn(100);
        Mockito.when(httpSyncProperties.getHeartbeatInterval()).thenReturn(10000L);
        Mockito.when(applicationContext.getBean(InstanceInfoReportEventPublisher.class))
                .thenReturn(instanceInfoReportEventPublisher);
        SpringBeanUtils.getInstance().setApplicationContext(applicationContext);
        listener = new HttpLongPollingDataChangedListener(httpSyncProperties);
        this.httpServletRequest = new MockHttpServletRequest();
        this.httpServletResponse = new MockHttpServletResponse();
    }

    /**
     * test DoLongPolling Process.
     *
     * @throws Exception throw exception
     */
    @Test
    public void testDoLongPolling() throws Exception {
        testCompareChangedGroup();
        testGetRemoteIp();
        testGenerateResponse();
    }

    /**
     *  test GenerateResponse Manual.
     *
     * @throws UnsupportedEncodingException throw not support encoding
     */
    @Test
    public void testGenerateResponseManual() throws UnsupportedEncodingException {
        List<ConfigGroupEnum> changedGroups = new ArrayList<>();
        changedGroups.add(ConfigGroupEnum.PLUGIN);
        this.httpServletResponse.setHeader("Pragma", "no-cache");
        this.httpServletResponse.setDateHeader("Expires", 0);
        this.httpServletResponse.setHeader("Cache-Control", "no-cache,no-store");
        this.httpServletResponse.setContentType(MediaType.APPLICATION_JSON_VALUE);
        this.httpServletResponse.setStatus(MockHttpServletResponse.SC_OK);
        this.httpServletResponse.getWriter().println(GsonUtils.getInstance().toJson(ShenyuAdminResult.success(ShenyuResultMessage.SUCCESS, changedGroups)));
    }

    /**
     * test generateResponse.
     */
    @Test
    public void testGenerateResponse() throws Exception {
        List<ConfigGroupEnum> changedGroups = List.of(ConfigGroupEnum.PLUGIN);
        invokeGenerateResponse(this.httpServletResponse, changedGroups);
        assertEquals("application/json", this.httpServletResponse.getContentType());
        assertEquals(200, this.httpServletResponse.getStatus());
    }

    /**
     * test getRemoteIp.
     */
    @Test
    public void testGetRemoteIp() throws Exception {
        this.httpServletRequest.addHeader(X_FORWARDED_FOR, "x-forwarded-for,test");
        this.httpServletRequest.addHeader(X_REAL_IP, "127.0.0.1");
        String remoteIp = invokeGetRemoteIp(this.httpServletRequest);
        assertEquals("x-forwarded-for", remoteIp);

        this.httpServletRequest = new MockHttpServletRequest();
        this.httpServletRequest.addHeader(X_REAL_IP, "127.0.0.1");
        remoteIp = invokeGetRemoteIp(this.httpServletRequest);
        assertEquals("127.0.0.1", remoteIp);

        this.httpServletRequest = new MockHttpServletRequest();
        this.httpServletRequest.setRemoteAddr("192.168.1.1");
        remoteIp = invokeGetRemoteIp(this.httpServletRequest);
        assertEquals("192.168.1.1", remoteIp);
    }

    /**
     * test CompareChangedGroup.
     */
    @Test
    public void testCompareChangedGroup() {
        this.httpServletRequest.setParameter(ConfigGroupEnum.RULE.name(), "E10ADC3949BA59ABBE56E057F20F883E,1607068125");
        this.httpServletRequest.setParameter(ConfigGroupEnum.PLUGIN.name(), "F1887D3F9E6EE7A32FE5E76F4AB80D63,1607068126");
        this.httpServletRequest.setParameter(ConfigGroupEnum.APP_AUTH.name(), "F1887D3F9E6EE7A32FE5E76F4AB80D62,1607068124");
        this.httpServletRequest.setParameter(ConfigGroupEnum.SELECTOR.name(), "F1887D3F9E6EE7A32FE5E76F4AB80D61,1607068123");
        this.httpServletRequest.setParameter(ConfigGroupEnum.META_DATA.name(), "F1887D3F9E6EE7A32FE5E76F4AB80D60,1607068122");
        this.httpServletRequest.setParameter(ConfigGroupEnum.PROXY_SELECTOR.name(), "F1887D3F9E6EE7A32FE5E76F4AB80D59,1607068121");
        this.httpServletRequest.setParameter(ConfigGroupEnum.DISCOVER_UPSTREAM.name(), "F1887D3F9E6EE7A32FE5E76F4AB80D58,1607068120");
        this.httpServletRequest.setParameter(ConfigGroupEnum.AI_PROXY_API_KEY.name(), "F1887D3F9E6EE7A32FE5E76F4AB80D57,1607068119");
        assertEquals("E10ADC3949BA59ABBE56E057F20F883E,1607068125", this.httpServletRequest.getParameter(ConfigGroupEnum.RULE.name()));
        assertEquals("F1887D3F9E6EE7A32FE5E76F4AB80D63,1607068126", this.httpServletRequest.getParameter(ConfigGroupEnum.PLUGIN.name()));
        assertEquals("F1887D3F9E6EE7A32FE5E76F4AB80D62,1607068124", this.httpServletRequest.getParameter(ConfigGroupEnum.APP_AUTH.name()));
        assertEquals("F1887D3F9E6EE7A32FE5E76F4AB80D61,1607068123", this.httpServletRequest.getParameter(ConfigGroupEnum.SELECTOR.name()));
        assertEquals("F1887D3F9E6EE7A32FE5E76F4AB80D60,1607068122", this.httpServletRequest.getParameter(ConfigGroupEnum.META_DATA.name()));
        assertEquals("F1887D3F9E6EE7A32FE5E76F4AB80D59,1607068121", this.httpServletRequest.getParameter(ConfigGroupEnum.PROXY_SELECTOR.name()));
        assertEquals("F1887D3F9E6EE7A32FE5E76F4AB80D58,1607068120", this.httpServletRequest.getParameter(ConfigGroupEnum.DISCOVER_UPSTREAM.name()));
        assertEquals("F1887D3F9E6EE7A32FE5E76F4AB80D57,1607068119", this.httpServletRequest.getParameter(ConfigGroupEnum.AI_PROXY_API_KEY.name()));
        for (ConfigGroupEnum group : ConfigGroupEnum.values()) {
            String[] params = Objects.requireNonNull(this.httpServletRequest.getParameter(group.name())).split(",");
            assertNotNull(params);
            assertEquals(2, params.length);
        }
    }

    /**
     * test getNamespaceId.
     */
    @Test
    public void testGetNamespaceId() throws Exception {
        String namespaceId = invokeGetNamespaceId(this.httpServletRequest);
        assertEquals("649330b6-c2d7-4edc-be8e-8a54df9eb385", namespaceId);

        this.httpServletRequest.setParameter("namespaceId", "testNamespace");
        namespaceId = invokeGetNamespaceId(this.httpServletRequest);
        assertEquals("testNamespace", namespaceId);
    }

    /**
     * test buildCacheKey.
     */
    @Test
    public void testBuildCacheKey() {
        String key = HttpLongPollingDataChangedListener.buildCacheKey("namespace", "group");
        assertEquals("namespace_group", key);
    }

    /**
     * test Constructor.
     */
    @Test
    public void testConstructor() throws Exception {
        assertNotNull(listener);
        Field schedulerField = HttpLongPollingDataChangedListener.class.getDeclaredField("scheduler");
        schedulerField.setAccessible(true);
        Object scheduler = schedulerField.get(listener);
        assertNotNull(scheduler);
    }

    /**
     * test compareChangedGroup with invalid params (null param triggers exception).
     */
    @Test
    public void testCompareChangedGroupInvalidParams() throws Exception {
        // Only set PLUGIN with invalid value; all other group params are null → first null triggers exception
        this.httpServletRequest.setParameter(ConfigGroupEnum.PLUGIN.name(), "invalid");
        InvocationTargetException ex = assertThrows(InvocationTargetException.class, () -> invokeCompareChangedGroup(this.httpServletRequest));
        // The first group without a valid param (APP_AUTH) will trigger the exception
        assertEquals("group param invalid:null", ex.getCause().getMessage());
    }

    /**
     * test compareChangedGroup with one group having invalid format.
     */
    @Test
    public void testCompareChangedGroupSpecificInvalidParam() throws Exception {
        // Populate all groups in CACHE first so they don't NPE
        populateAllGroupsInCache(DEFAULT_NAMESPACE, "md5");
        setAllGroupParamsDefault(this.httpServletRequest);
        // Override PLUGIN with invalid value (only one comma-part)
        this.httpServletRequest.setParameter(ConfigGroupEnum.PLUGIN.name(), "invalid");
        InvocationTargetException ex = assertThrows(InvocationTargetException.class, () -> invokeCompareChangedGroup(this.httpServletRequest));
        assertEquals("group param invalid:invalid", ex.getCause().getMessage());
        clearAllGroupsInCache(DEFAULT_NAMESPACE);
    }

    /**
     * test checkCacheDelayAndUpdate - same md5 returns false.
     */
    @Test
    public void testCheckCacheDelayAndUpdateSameMd5() throws Exception {
        String namespaceId = DEFAULT_NAMESPACE;
        String group = ConfigGroupEnum.PLUGIN.name();
        String cacheKey = HttpLongPollingDataChangedListener.buildCacheKey(namespaceId, group);
        ConfigDataCache cache = new ConfigDataCache(cacheKey, "{}", "md5", 1000L, namespaceId);
        getCache().put(cacheKey, cache);

        boolean result = invokeCheckCacheDelayAndUpdate(cache, "md5", 500L);
        assertEquals(false, result);

        getCache().remove(cacheKey);
    }

    /**
     * test checkCacheDelayAndUpdate - different md5 but client is newer and cache is concurrently updated.
     * When latest == serverCache and clientModifyTime > lastModifyTime, enters sync block;
     * to avoid calling refreshLocalCache (which needs Spring), put a different object in CACHE so latest != serverCache.
     */
    @Test
    public void testCheckCacheDelayAndUpdateClientNewer() throws Exception {
        String namespaceId = DEFAULT_NAMESPACE;
        String group = ConfigGroupEnum.PLUGIN.name();
        String cacheKey = HttpLongPollingDataChangedListener.buildCacheKey(namespaceId, group);

        // serverCache is NOT the object in CACHE; CACHE has a different instance with same md5 as client
        ConfigDataCache serverCache = new ConfigDataCache(cacheKey, "{}", "md5", 1000L, namespaceId);
        ConfigDataCache latestCache = new ConfigDataCache(cacheKey, "{}", "clientMd5", 2000L, namespaceId);
        getCache().put(cacheKey, latestCache);

        // clientMd5 matches latestCache.md5 → returns false (no update needed)
        boolean result = invokeCheckCacheDelayAndUpdate(serverCache, "clientMd5", 2000L);
        assertEquals(false, result);

        getCache().remove(cacheKey);
    }

    /**
     * test checkCacheDelayAndUpdate - different md5, server is newer.
     */
    @Test
    public void testCheckCacheDelayAndUpdateServerNewer() throws Exception {
        String namespaceId = DEFAULT_NAMESPACE;
        String group = ConfigGroupEnum.PLUGIN.name();
        String cacheKey = HttpLongPollingDataChangedListener.buildCacheKey(namespaceId, group);
        ConfigDataCache cache = new ConfigDataCache(cacheKey, "{}", "md5", 1000L, namespaceId);
        getCache().put(cacheKey, cache);

        boolean result = invokeCheckCacheDelayAndUpdate(cache, "newMd5", 500L);
        assertEquals(true, result);

        getCache().remove(cacheKey);
    }

    /**
     * test checkCacheDelayAndUpdate when CACHE has been concurrently updated (latest != serverCache).
     */
    @Test
    public void testCheckCacheDelayAndUpdateLatestChanged() throws Exception {
        String namespaceId = DEFAULT_NAMESPACE;
        String group = ConfigGroupEnum.PLUGIN.name();
        String cacheKey = HttpLongPollingDataChangedListener.buildCacheKey(namespaceId, group);

        ConfigDataCache oldCache = new ConfigDataCache(cacheKey, "{}", "oldMd5", 500L, namespaceId);
        ConfigDataCache newCache = new ConfigDataCache(cacheKey, "{}", "newMd5", 2000L, namespaceId);
        getCache().put(cacheKey, newCache);

        // oldCache != CACHE.get(cacheKey), clientMd5 != newMd5 → true
        boolean result = invokeCheckCacheDelayAndUpdate(oldCache, "clientMd5", 2000L);
        assertEquals(true, result);

        // clientMd5 == newMd5 → false
        result = invokeCheckCacheDelayAndUpdate(oldCache, "newMd5", 2000L);
        assertEquals(false, result);

        getCache().remove(cacheKey);
    }

    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    public void testClientNewerRefreshesOnlyItsNamespace(final boolean matchesClient) throws Exception {
        RecordingHttpLongPollingDataChangedListener recordingListener =
                new RecordingHttpLongPollingDataChangedListener(httpSyncProperties, matchesClient ? "client" : "refreshed");
        String namespaceId = "namespace-one";
        try {
            ConfigDataCache clientCache = recordingListener.seedCache(namespaceId, "client");
            ConfigDataCache serverCache = recordingListener.seedCache(namespaceId, "old");

            boolean result = invokeCheckCacheDelayAndUpdate(recordingListener, serverCache,
                    clientCache.getMd5(), serverCache.getLastModifyTime() + 1);

            assertEquals(!matchesClient, result);
            assertEquals(namespaceId, recordingListener.refreshedNamespace);
        } finally {
            clearAllGroupsInCache(namespaceId);
        }
    }

    @Test
    public void testRecoveryDoesNotReadAnotherNamespace() throws Exception {
        String namespaceId = "ns1";
        String otherNamespaceId = "ns1_ns1";
        RecordingHttpLongPollingDataChangedListener recordingListener =
                new RecordingHttpLongPollingDataChangedListener(httpSyncProperties, "refreshed");
        try {
            ConfigDataCache otherCache = recordingListener.seedCache(otherNamespaceId, "client");
            ConfigDataCache serverCache = recordingListener.seedCache(namespaceId, "old");

            boolean result = invokeCheckCacheDelayAndUpdate(recordingListener, serverCache,
                    otherCache.getMd5(), serverCache.getLastModifyTime() + 1);

            assertEquals(true, result);
            assertEquals(namespaceId, recordingListener.refreshedNamespace);
            assertSame(otherCache, getCache().get(otherCache.getGroup()));
        } finally {
            clearAllGroupsInCache(namespaceId);
            clearAllGroupsInCache(otherNamespaceId);
        }
    }

    @Test
    public void testFetchConfigMissingGroupLoadsOnceUnderConcurrency() throws Exception {
        String namespaceId = "ns-concurrent-miss";
        AtomicInteger loadCount = new AtomicInteger();
        HttpLongPollingDataChangedListener concurrentListener = new HttpLongPollingDataChangedListener(httpSyncProperties) {
            @Override
            protected ConfigDataCache loadMissingGroupCache(final ConfigGroupEnum groupKey, final String ns) {
                loadCount.incrementAndGet();
                return putCacheIfAbsent(groupKey, List.of(), ns);
            }
        };
        ExecutorService pool = Executors.newFixedThreadPool(4);
        CountDownLatch startGate = new CountDownLatch(1);
        try {
            List<Future<ConfigData<?>>> futures = new ArrayList<>();
            for (int i = 0; i < 4; i++) {
                futures.add(pool.submit(() -> {
                    startGate.await(5, TimeUnit.SECONDS);
                    return concurrentListener.fetchConfig(ConfigGroupEnum.APP_AUTH, namespaceId);
                }));
            }
            startGate.countDown();
            for (Future<ConfigData<?>> future : futures) {
                ConfigData<?> data = future.get(5, TimeUnit.SECONDS);
                assertNotNull(data);
                assertTrue(data.getData().isEmpty());
            }
            assertEquals(1, loadCount.get());
        } finally {
            pool.shutdownNow();
            clearAllGroupsInCache(namespaceId);
        }
    }

    @Test
    public void testColdFetchRaceWithConcurrentSelectorUpdatePreservesNewerSnapshot() throws Exception {
        String namespaceId = "ns-cold-fetch-selector-race";
        HttpSyncProperties syncProperties = new HttpSyncProperties();
        HttpLongPollingDataChangedListener target = new HttpLongPollingDataChangedListener(syncProperties);
        AppAuthService appAuthService = Mockito.mock(AppAuthService.class);
        SelectorService selectorService = Mockito.mock(SelectorService.class);
        injectListenerField(target, "appAuthService", appAuthService);
        injectListenerField(target, "selectorService", selectorService);

        SelectorData oldSelector = SelectorData.builder().id("old-selector").namespaceId(namespaceId).build();
        final SelectorData newSelector = SelectorData.builder().id("new-selector").namespaceId(namespaceId).build();
        Mockito.when(selectorService.listAllByNamespaceId(namespaceId)).thenReturn(List.of(oldSelector));
        target.onSelectorChanged(List.of(oldSelector), DataEventTypeEnum.CREATE);

        CountDownLatch coldFetchEntered = new CountDownLatch(1);
        CountDownLatch releaseColdFetch = new CountDownLatch(1);
        Mockito.when(appAuthService.listAllByNamespaceId(namespaceId)).thenAnswer(invocation -> {
            coldFetchEntered.countDown();
            assertTrue(releaseColdFetch.await(5, TimeUnit.SECONDS));
            return List.of();
        });
        Mockito.when(selectorService.listAllByNamespaceId(namespaceId)).thenReturn(List.of(newSelector));

        ExecutorService pool = Executors.newFixedThreadPool(2);
        try {
            Future<ConfigData<?>> coldFetchFuture = pool.submit(() -> target.fetchConfig(ConfigGroupEnum.APP_AUTH, namespaceId));
            assertTrue(coldFetchEntered.await(5, TimeUnit.SECONDS));

            Future<?> selectorUpdateFuture = pool.submit(() ->
                    target.onSelectorChanged(List.of(newSelector), DataEventTypeEnum.UPDATE));
            releaseColdFetch.countDown();

            ConfigData<?> authConfig = coldFetchFuture.get(5, TimeUnit.SECONDS);
            selectorUpdateFuture.get(5, TimeUnit.SECONDS);

            ConfigData<?> finalSelector = target.fetchConfig(ConfigGroupEnum.SELECTOR, namespaceId);
            assertNotNull(authConfig);
            assertTrue(authConfig.getData().isEmpty());
            assertEquals(1, finalSelector.getData().size());
            assertEquals("new-selector", ((SelectorData) finalSelector.getData().get(0)).getId());
            Mockito.verify(selectorService, Mockito.times(2)).listAllByNamespaceId(namespaceId);
        } finally {
            pool.shutdownNow();
            target.destroy();
            clearAllGroupsInCache(namespaceId);
        }
    }

    @Test
    public void testCompareChangedGroupLoadsMissingCacheForExistingNamespace() throws Exception {
        String namespaceId = "ns-longpoll-miss";
        NamespaceService namespaceService = Mockito.mock(NamespaceService.class);
        Mockito.when(namespaceService.findByNamespaceId(namespaceId)).thenReturn(new NamespaceVO());
        AtomicInteger loadCount = new AtomicInteger();
        HttpLongPollingDataChangedListener target = new HttpLongPollingDataChangedListener(httpSyncProperties) {
            @Override
            protected ConfigDataCache loadMissingGroupCache(final ConfigGroupEnum groupKey, final String ns) {
                loadCount.incrementAndGet();
                return putCacheIfAbsent(groupKey, List.of(), ns);
            }
        };
        injectListenerField(target, "namespaceService", namespaceService);
        MockHttpServletRequest request = new MockHttpServletRequest();
        request.setParameter("namespaceId", namespaceId);
        setAllGroupParamsForNamespace(request, namespaceId);
        try {
            List<ConfigGroupEnum> changed = invokeCompareChangedGroup(target, request);
            assertEquals(ConfigGroupEnum.values().length, changed.size());
            assertEquals(ConfigGroupEnum.values().length, loadCount.get());
            invokeCompareChangedGroup(target, request);
            assertEquals(ConfigGroupEnum.values().length, loadCount.get());
        } finally {
            clearAllGroupsInCache(namespaceId);
        }
    }

    @Test
    public void testCompareChangedGroupRejectsUnknownNamespaceWithoutPollutingCache() throws Exception {
        String unknownNamespace = "ns-does-not-exist";
        NamespaceService namespaceService = Mockito.mock(NamespaceService.class);
        Mockito.when(namespaceService.findByNamespaceId(unknownNamespace)).thenReturn(null);
        AtomicInteger loadCount = new AtomicInteger();
        HttpLongPollingDataChangedListener target = new HttpLongPollingDataChangedListener(httpSyncProperties) {
            @Override
            protected ConfigDataCache loadMissingGroupCache(final ConfigGroupEnum groupKey, final String ns) {
                loadCount.incrementAndGet();
                return putCacheIfAbsent(groupKey, List.of(), ns);
            }
        };
        injectListenerField(target, "namespaceService", namespaceService);
        MockHttpServletRequest request = new MockHttpServletRequest();
        request.setParameter("namespaceId", unknownNamespace);
        setAllGroupParamsForNamespace(request, unknownNamespace);
        try {
            InvocationTargetException ex = assertThrows(InvocationTargetException.class,
                    () -> invokeCompareChangedGroup(target, request));
            assertTrue(ex.getTargetException() instanceof ShenyuException);
            assertEquals("namespace is not exist", ex.getTargetException().getMessage());
            assertEquals(0, loadCount.get());
            assertNull(getCache().get(HttpLongPollingDataChangedListener.buildCacheKey(unknownNamespace, ConfigGroupEnum.APP_AUTH.name())));
        } finally {
            clearAllGroupsInCache(unknownNamespace);
        }
    }

    /**
     * test doLongPolling with changed groups.
     */
    @Test
    public void testDoLongPollingWithChangedGroups() throws Exception {
        String group = ConfigGroupEnum.PLUGIN.name();
        populateAllGroupsInCache(DEFAULT_NAMESPACE, "serverMd5");

        setAllGroupParamsDefault(this.httpServletRequest);
        // Override PLUGIN with different md5 and older time → changed group
        this.httpServletRequest.setParameter(group, "clientMd5,500");

        listener.doLongPolling(this.httpServletRequest, this.httpServletResponse);

        assertEquals(200, this.httpServletResponse.getStatus());

        clearAllGroupsInCache(DEFAULT_NAMESPACE);
    }

    /**
     * test doLongPolling with client port triggering instance report.
     */
    @Test
    public void testDoLongPollingWithClientPort() throws Exception {
        String group = ConfigGroupEnum.PLUGIN.name();
        populateAllGroupsInCache(DEFAULT_NAMESPACE, "serverMd5");

        setAllGroupParamsDefault(this.httpServletRequest);
        this.httpServletRequest.setParameter(group, "clientMd5,500");
        this.httpServletRequest.addHeader("X-Real-PORT", "8080");
        this.httpServletRequest.addHeader(X_REAL_IP, "10.0.0.1");
        String information = "{\"cpu\":4,\"os\":\"Windows\"}";
        this.httpServletRequest.addHeader(InstanceTypeConstants.BOOTSTRAP_INSTANCE_INFO, information);

        listener.doLongPolling(this.httpServletRequest, this.httpServletResponse);

        ArgumentCaptor<InstanceInfoReportEvent> event = ArgumentCaptor.forClass(InstanceInfoReportEvent.class);
        Mockito.verify(instanceInfoReportEventPublisher).publish(event.capture());
        assertEquals(information, event.getValue().getInstanceInfo());
        assertEquals(200, this.httpServletResponse.getStatus());

        clearAllGroupsInCache(DEFAULT_NAMESPACE);
    }

    @Test
    public void testDoLongPollingIgnoresPlaceholderClientPort() throws Exception {
        populateAllGroupsInCache(DEFAULT_NAMESPACE, "serverMd5");
        try {
            setAllGroupParamsDefault(this.httpServletRequest);
            this.httpServletRequest.setParameter(ConfigGroupEnum.PLUGIN.name(), "clientMd5,500");
            this.httpServletRequest.addHeader("X-Real-PORT", "0");
            listener.doLongPolling(this.httpServletRequest, this.httpServletResponse);
            Mockito.verify(instanceInfoReportEventPublisher, Mockito.never()).publish(Mockito.any());

            this.httpServletRequest = new MockHttpServletRequest();
            this.httpServletResponse = new MockHttpServletResponse();
            setAllGroupParamsDefault(this.httpServletRequest);
            this.httpServletRequest.setParameter(ConfigGroupEnum.PLUGIN.name(), "clientMd5,500");
            listener.doLongPolling(this.httpServletRequest, this.httpServletResponse);
            Mockito.verify(instanceInfoReportEventPublisher, Mockito.never()).publish(Mockito.any());
        } finally {
            clearAllGroupsInCache(DEFAULT_NAMESPACE);
        }
    }

    /**
     * test doLongPolling without optional instance information.
     */
    @Test
    public void testDoLongPollingWithoutInstanceInformation() throws Exception {
        populateAllGroupsInCache(DEFAULT_NAMESPACE, "serverMd5");
        try {
            setAllGroupParamsDefault(this.httpServletRequest);
            this.httpServletRequest.setParameter(ConfigGroupEnum.PLUGIN.name(), "clientMd5,500");
            this.httpServletRequest.addHeader("X-Real-PORT", "8080");
            this.httpServletRequest.addHeader(X_REAL_IP, "10.0.0.1");

            listener.doLongPolling(this.httpServletRequest, this.httpServletResponse);

            ArgumentCaptor<InstanceInfoReportEvent> event = ArgumentCaptor.forClass(InstanceInfoReportEvent.class);
            Mockito.verify(instanceInfoReportEventPublisher).publish(event.capture());
            assertEquals("", event.getValue().getInstanceInfo());
            assertEquals("10.0.0.1", event.getValue().getInstanceIp());
            assertEquals("8080", event.getValue().getInstancePort());
            assertEquals(1, event.getValue().getInstanceState());
            assertEquals(200, this.httpServletResponse.getStatus());
        } finally {
            clearAllGroupsInCache(DEFAULT_NAMESPACE);
        }
    }

    /**
     * test doLongPolling with no changed groups (async path).
     */
    @Test
    public void testDoLongPollingNoChangedGroups() throws Exception {
        populateAllGroupsInCache(DEFAULT_NAMESPACE, "sameMd5");

        // Use Mockito mock so we can stub startAsync
        HttpServletRequest mockRequest = Mockito.mock(HttpServletRequest.class);
        final AsyncContext asyncContext = Mockito.mock(AsyncContext.class);

        // Return matching md5 for all group params so no groups are changed
        for (ConfigGroupEnum group : ConfigGroupEnum.values()) {
            Mockito.when(mockRequest.getParameter(group.name())).thenReturn("sameMd5,500");
        }
        Mockito.when(mockRequest.getParameter("namespaceId")).thenReturn(null);
        Mockito.when(mockRequest.getHeader("X-Forwarded-For")).thenReturn(null);
        Mockito.when(mockRequest.getHeader("X-Real-IP")).thenReturn(null);
        Mockito.when(mockRequest.getRemoteAddr()).thenReturn("127.0.0.1");
        Mockito.when(mockRequest.getHeader("X-Real-PORT")).thenReturn(null);
        Mockito.when(mockRequest.getHeader("bootstrapInstanceInfo")).thenReturn(null);
        Mockito.when(mockRequest.startAsync()).thenReturn(asyncContext);
        Mockito.when(asyncContext.getRequest()).thenReturn(mockRequest);
        Mockito.when(asyncContext.getResponse()).thenReturn(this.httpServletResponse);

        listener.doLongPolling(mockRequest, this.httpServletResponse);

        Mockito.verify(mockRequest).startAsync();

        cleanUpHeldDefaultNamespaceClient();
        clearAllGroupsInCache(DEFAULT_NAMESPACE);
    }

    /**
     * test doLongPolling with X-Forwarded-For header.
     */
    @Test
    public void testDoLongPollingWithXForwardedFor() throws Exception {
        String group = ConfigGroupEnum.PLUGIN.name();
        populateAllGroupsInCache(DEFAULT_NAMESPACE, "serverMd5");

        setAllGroupParamsDefault(this.httpServletRequest);
        this.httpServletRequest.setParameter(group, "clientMd5,500");
        this.httpServletRequest.addHeader(X_FORWARDED_FOR, "192.168.1.100,10.0.0.1");

        listener.doLongPolling(this.httpServletRequest, this.httpServletResponse);

        assertEquals(200, this.httpServletResponse.getStatus());
        clearAllGroupsInCache(DEFAULT_NAMESPACE);
    }

    @Test
    public void testUnappliedRuleVersionRequestsOnlyRulesUntilAcknowledged() throws Exception {
        final String namespace = "rule-recovery";
        populateAllGroupsInCache(namespace, "sameMd5");
        try {
            setAllGroupParamsForNamespace(httpServletRequest, namespace);
            httpServletRequest.setParameter(ConfigGroupEnum.RULE.name(), "0,0");
            assertEquals(List.of(ConfigGroupEnum.RULE), invokeCompareChangedGroup(httpServletRequest));

            httpServletRequest.setParameter(ConfigGroupEnum.RULE.name(), "sameMd5,1000");
            assertTrue(invokeCompareChangedGroup(httpServletRequest).isEmpty());
        } finally {
            clearAllGroupsInCache(namespace);
        }
    }

    @Test
    public void testUnappliedSelectorVersionRequestsOnlySelectorsUntilAcknowledged() throws Exception {
        final String namespace = "selector-recovery";
        populateAllGroupsInCache(namespace, "sameMd5");
        try {
            setAllGroupParamsForNamespace(httpServletRequest, namespace);
            httpServletRequest.setParameter(ConfigGroupEnum.SELECTOR.name(), "0,0");
            assertEquals(List.of(ConfigGroupEnum.SELECTOR), invokeCompareChangedGroup(httpServletRequest));

            httpServletRequest.setParameter(ConfigGroupEnum.SELECTOR.name(), "sameMd5,1000");
            assertTrue(invokeCompareChangedGroup(httpServletRequest).isEmpty());
        } finally {
            clearAllGroupsInCache(namespace);
        }
    }

    /**
     * test doLongPolling with custom namespaceId parameter.
     */
    @Test
    public void testDoLongPollingWithNamespaceId() throws Exception {
        String namespaceId = "customNamespace";
        final String group = ConfigGroupEnum.PLUGIN.name();
        populateAllGroupsInCache(namespaceId, "serverMd5");

        setAllGroupParamsForNamespace(this.httpServletRequest, namespaceId);
        this.httpServletRequest.setParameter(group, "clientMd5,500");

        listener.doLongPolling(this.httpServletRequest, this.httpServletResponse);

        assertEquals(200, this.httpServletResponse.getStatus());
        clearAllGroupsInCache(namespaceId);
    }

    /**
     * test afterAppAuthChanged via reflection.
     */
    @Test
    public void testAfterAppAuthChanged() throws Exception {
        Method method = HttpLongPollingDataChangedListener.class.getDeclaredMethod(
                "afterAppAuthChanged", List.class, DataEventTypeEnum.class, String.class);
        method.setAccessible(true);
        method.invoke(listener, new ArrayList<AppAuthData>(), DataEventTypeEnum.CREATE, DEFAULT_NAMESPACE);
    }

    /**
     * test afterMetaDataChanged via reflection.
     */
    @Test
    public void testAfterMetaDataChanged() throws Exception {
        Method method = HttpLongPollingDataChangedListener.class.getDeclaredMethod(
                "afterMetaDataChanged", List.class, DataEventTypeEnum.class, String.class);
        method.setAccessible(true);
        method.invoke(listener, new ArrayList<MetaData>(), DataEventTypeEnum.CREATE, DEFAULT_NAMESPACE);
    }

    /**
     * test afterPluginChanged via reflection.
     */
    @Test
    public void testAfterPluginChanged() throws Exception {
        Method method = HttpLongPollingDataChangedListener.class.getDeclaredMethod(
                "afterPluginChanged", List.class, DataEventTypeEnum.class, String.class);
        method.setAccessible(true);
        method.invoke(listener, new ArrayList<PluginData>(), DataEventTypeEnum.CREATE, DEFAULT_NAMESPACE);
    }

    /**
     * test afterRuleChanged via reflection.
     */
    @Test
    public void testAfterRuleChanged() throws Exception {
        Method method = HttpLongPollingDataChangedListener.class.getDeclaredMethod(
                "afterRuleChanged", List.class, DataEventTypeEnum.class, String.class);
        method.setAccessible(true);
        method.invoke(listener, new ArrayList<RuleData>(), DataEventTypeEnum.CREATE, DEFAULT_NAMESPACE);
    }

    /**
     * test afterSelectorChanged via reflection.
     */
    @Test
    public void testAfterSelectorChanged() throws Exception {
        Method method = HttpLongPollingDataChangedListener.class.getDeclaredMethod(
                "afterSelectorChanged", List.class, DataEventTypeEnum.class, String.class);
        method.setAccessible(true);
        method.invoke(listener, new ArrayList<SelectorData>(), DataEventTypeEnum.CREATE, DEFAULT_NAMESPACE);
    }

    /**
     * test afterProxySelectorChanged via reflection.
     */
    @Test
    public void testAfterProxySelectorChanged() throws Exception {
        Method method = HttpLongPollingDataChangedListener.class.getDeclaredMethod(
                "afterProxySelectorChanged", List.class, DataEventTypeEnum.class, String.class);
        method.setAccessible(true);
        method.invoke(listener, new ArrayList<ProxySelectorData>(), DataEventTypeEnum.CREATE, DEFAULT_NAMESPACE);
    }

    /**
     * test afterDiscoveryUpstreamDataChanged via reflection.
     */
    @Test
    public void testAfterDiscoveryUpstreamDataChanged() throws Exception {
        Method method = HttpLongPollingDataChangedListener.class.getDeclaredMethod(
                "afterDiscoveryUpstreamDataChanged", List.class, DataEventTypeEnum.class, String.class);
        method.setAccessible(true);
        method.invoke(listener, new ArrayList<DiscoverySyncData>(), DataEventTypeEnum.CREATE, DEFAULT_NAMESPACE);
    }

    /**
     * test DataChangeTask with empty clients (no-op).
     */
    @Test
    public void testDataChangeTaskEmptyClients() throws Exception {
        HttpLongPollingDataChangedListener.DataChangeTask dataChangeTask =
                listener.new DataChangeTask(ConfigGroupEnum.PLUGIN, "testNamespace");
        dataChangeTask.run();
        // no exception = pass, clients map is empty for this namespace
    }

    /**
     * test DataChangeTask with clients in queue (below batch size).
     */
    @Test
    @SuppressWarnings("unchecked")
    public void testDataChangeTaskWithClients() throws Exception {
        final String namespaceId = "testNamespaceWithClients";

        populateAllGroupsInCache(DEFAULT_NAMESPACE, "sameMd5");

        AsyncContext asyncContext = Mockito.mock(AsyncContext.class);
        MockHttpServletRequest req = new MockHttpServletRequest();
        MockHttpServletResponse resp = new MockHttpServletResponse();
        setAllGroupParamsDefault(req);
        Mockito.when(asyncContext.getRequest()).thenReturn(req);
        Mockito.when(asyncContext.getResponse()).thenReturn(resp);

        HttpLongPollingDataChangedListener.LongPollingClient client =
                listener.new LongPollingClient(asyncContext, "127.0.0.1", 1L, namespaceId);

        BlockingQueue<HttpLongPollingDataChangedListener.LongPollingClient> queue = new ArrayBlockingQueue<>(1024);
        queue.add(client);
        listener.getClientsMap().put(namespaceId, queue);

        HttpLongPollingDataChangedListener.DataChangeTask dataChangeTask =
                listener.new DataChangeTask(ConfigGroupEnum.PLUGIN, namespaceId);
        dataChangeTask.run();

        Mockito.verify(asyncContext).complete();
        clearAllGroupsInCache(DEFAULT_NAMESPACE);
    }

    /**
     * test DataChangeTask batch notify path (clients > notifyBatchSize).
     */
    @Test
    @SuppressWarnings("unchecked")
    public void testDataChangeTaskBatchNotify() throws Exception {
        // notifyBatchSize = 1, add 3 clients → batch path
        Mockito.when(httpSyncProperties.getNotifyBatchSize()).thenReturn(1);
        final String namespaceId = "testNamespaceBatch";

        populateAllGroupsInCache(DEFAULT_NAMESPACE, "sameMd5");

        BlockingQueue<HttpLongPollingDataChangedListener.LongPollingClient> queue = new ArrayBlockingQueue<>(1024);

        for (int i = 0; i < 3; i++) {
            AsyncContext asyncContext = Mockito.mock(AsyncContext.class);
            MockHttpServletRequest req = new MockHttpServletRequest();
            MockHttpServletResponse resp = new MockHttpServletResponse();
            setAllGroupParamsDefault(req);
            Mockito.when(asyncContext.getRequest()).thenReturn(req);
            Mockito.when(asyncContext.getResponse()).thenReturn(resp);
            HttpLongPollingDataChangedListener.LongPollingClient client =
                    listener.new LongPollingClient(asyncContext, "127.0.0." + i, 1L, namespaceId);
            queue.add(client);
        }

        listener.getClientsMap().put(namespaceId, queue);

        HttpLongPollingDataChangedListener.DataChangeTask dataChangeTask =
                listener.new DataChangeTask(ConfigGroupEnum.PLUGIN, namespaceId);
        dataChangeTask.run();
        clearAllGroupsInCache(DEFAULT_NAMESPACE);
    }

    /**
     * test LongPollingClient run and sendResponse.
     */
    @Test
    public void testLongPollingClient() throws Exception {
        populateAllGroupsInCache(DEFAULT_NAMESPACE, "sameMd5");

        AsyncContext asyncContext = Mockito.mock(AsyncContext.class);
        MockHttpServletRequest req = new MockHttpServletRequest();
        setAllGroupParamsDefault(req);
        Mockito.when(asyncContext.getRequest()).thenReturn(req);
        Mockito.when(asyncContext.getResponse()).thenReturn(this.httpServletResponse);

        HttpLongPollingDataChangedListener.LongPollingClient longPollingClient =
                listener.new LongPollingClient(asyncContext, "127.0.0.1", 30000L, "testNamespace");

        longPollingClient.run();
        longPollingClient.sendResponse(List.of(ConfigGroupEnum.PLUGIN));

        Mockito.verify(asyncContext).complete();
        clearAllGroupsInCache(DEFAULT_NAMESPACE);
    }

    /**
     * test LongPollingClient sendResponse with null asyncTimeoutFuture (run not called).
     */
    @Test
    public void testLongPollingClientSendResponseNullFuture() throws Exception {
        AsyncContext asyncContext = Mockito.mock(AsyncContext.class);
        Mockito.when(asyncContext.getResponse()).thenReturn(this.httpServletResponse);

        HttpLongPollingDataChangedListener.LongPollingClient longPollingClient =
                listener.new LongPollingClient(asyncContext, "127.0.0.1", 30000L, "testNamespace");

        // asyncTimeoutFuture is null (run() not called), sendResponse should still work
        longPollingClient.sendResponse(List.of(ConfigGroupEnum.PLUGIN));

        Mockito.verify(asyncContext).complete();
    }

    /**
     * test afterInitialize - verifies scheduler is set up without error.
     */
    @Test
    public void testAfterInitialize() throws Exception {
        Method method = HttpLongPollingDataChangedListener.class.getDeclaredMethod("afterInitialize");
        method.setAccessible(true);
        method.invoke(listener);
    }

    /**
     * Demonstrates issue #7693: a healthy long-polling client held past 20 seconds
     * without heartbeat refreshes triggers a false offline status in InstanceCheckService.
     */
    @Test
    public void documentationReproduceFalseOfflineTimeoutBeforeFix() throws Exception {
        InstanceInfoService instanceInfoService = Mockito.mock(InstanceInfoService.class);
        InstanceCheckService instanceCheckService = new InstanceCheckService(instanceInfoService, Mockito.mock(RegistrationFencingGuard.class),
                new InstanceRetentionProperties());

        Mockito.doAnswer(invocation -> {
            InstanceInfoReportEvent event = invocation.getArgument(0);
            instanceCheckService.onInstanceInfoReport(event);
            return null;
        }).when(instanceInfoReportEventPublisher).publish(any(InstanceInfoReportEvent.class));

        populateAllGroupsInCache(DEFAULT_NAMESPACE, "sameMd5");

        HttpServletRequest mockRequest = Mockito.mock(HttpServletRequest.class);
        final AsyncContext asyncContext = Mockito.mock(AsyncContext.class);
        for (ConfigGroupEnum group : ConfigGroupEnum.values()) {
            Mockito.when(mockRequest.getParameter(group.name())).thenReturn("sameMd5,500");
        }
        Mockito.when(mockRequest.getParameter("namespaceId")).thenReturn(DEFAULT_NAMESPACE);
        Mockito.when(mockRequest.getHeader("X-Forwarded-For")).thenReturn(null);
        Mockito.when(mockRequest.getHeader(X_REAL_IP)).thenReturn("127.0.0.1");
        Mockito.when(mockRequest.getHeader("X-Real-PORT")).thenReturn("8080");
        Mockito.when(mockRequest.getHeader("bootstrapInstanceInfo")).thenReturn("info");
        Mockito.when(mockRequest.startAsync()).thenReturn(asyncContext);
        Mockito.when(asyncContext.getRequest()).thenReturn(mockRequest);
        Mockito.when(asyncContext.getResponse()).thenReturn(this.httpServletResponse);

        // Request arrives at t=0
        listener.doLongPolling(mockRequest, this.httpServletResponse);

        String instanceKey = "127.0.0.1:8080@" + InstanceTypeConstants.BOOTSTRAP_INSTANCE_TYPE + "#" + DEFAULT_NAMESPACE;
        InstanceInfoVO vo = instanceCheckService.getInstanceHealthBeatInfo(instanceKey);
        assertNotNull(vo);
        assertEquals(InstanceStatusEnum.ONLINE.getCode(), vo.getInstanceState());

        // Simulate 25 seconds elapsed during long-polling hold without heartbeat refresh
        vo.setLastHeartBeatTime(System.currentTimeMillis() - 25000L);

        Method doCheckMethod = InstanceCheckService.class.getDeclaredMethod("doCheck");
        doCheckMethod.setAccessible(true);
        doCheckMethod.invoke(instanceCheckService);

        // Without held refresh, the instance is falsely marked OFFLINE
        assertEquals(InstanceStatusEnum.OFFLINE.getCode(), vo.getInstanceState());

        cleanUpHeldDefaultNamespaceClient();
        clearAllGroupsInCache(DEFAULT_NAMESPACE);
    }

    /**
     * Verifies that active held long-polling requests refresh liveness,
     * ensuring the healthy instance stays ONLINE during holds.
     */
    @Test
    public void testHeldLongPollingRefreshesLiveness() throws Exception {
        InstanceInfoService instanceInfoService = Mockito.mock(InstanceInfoService.class);
        InstanceCheckService instanceCheckService = new InstanceCheckService(instanceInfoService, Mockito.mock(RegistrationFencingGuard.class),
                new InstanceRetentionProperties());

        Mockito.doAnswer(invocation -> {
            InstanceInfoReportEvent event = invocation.getArgument(0);
            instanceCheckService.onInstanceInfoReport(event);
            return null;
        }).when(instanceInfoReportEventPublisher).publish(any(InstanceInfoReportEvent.class));

        final String namespaceId = "testNamespaceHeld";
        populateAllGroupsInCache(namespaceId, "sameMd5");

        AsyncContext asyncContext = Mockito.mock(AsyncContext.class);
        MockHttpServletRequest req = new MockHttpServletRequest();
        setAllGroupParamsForNamespace(req, namespaceId);
        Mockito.when(asyncContext.getRequest()).thenReturn(req);
        Mockito.when(asyncContext.getResponse()).thenReturn(this.httpServletResponse);

        HttpLongPollingDataChangedListener.LongPollingClient client =
                listener.new LongPollingClient(asyncContext, "127.0.0.1", "8080", "info", 60000L, namespaceId);

        // Run client to register in clientsMap and start hold
        client.run();
        assertNotNull(client.getHeartbeatFuture());

        // Liveness refresh runs during hold
        client.refreshLiveness();

        String instanceKey = "127.0.0.1:8080@" + InstanceTypeConstants.BOOTSTRAP_INSTANCE_TYPE + "#" + namespaceId;
        InstanceInfoVO vo = instanceCheckService.getInstanceHealthBeatInfo(instanceKey);
        assertNotNull(vo);
        assertEquals(InstanceStatusEnum.ONLINE.getCode(), vo.getInstanceState());

        // Simulate time advancing towards timeout
        vo.setLastHeartBeatTime(System.currentTimeMillis() - 19000L);

        // Subsequent liveness refresh during hold updates lastHeartBeatTime
        client.refreshLiveness();

        // Verify lastHeartBeatTime was updated to current time
        assertTrue(System.currentTimeMillis() - vo.getLastHeartBeatTime() < 5000L);

        // Check instance status with doCheck
        Method doCheckMethod = InstanceCheckService.class.getDeclaredMethod("doCheck");
        doCheckMethod.setAccessible(true);
        doCheckMethod.invoke(instanceCheckService);

        // Instance remains ONLINE!
        assertEquals(InstanceStatusEnum.ONLINE.getCode(), vo.getInstanceState());

        // Clean up client
        client.cleanUp();

        clearAllGroupsInCache(namespaceId);
    }

    /**
     * Verifies that the scheduler periodically publishes heartbeat events during the hold.
     */
    @Test
    public void testScheduledHeartbeatRefreshesLivenessAutomatically() throws Exception {
        Mockito.when(httpSyncProperties.getHeartbeatInterval()).thenReturn(10000L);

        final String namespaceId = "testNamespaceAutoHeartbeat";
        populateAllGroupsInCache(namespaceId, "sameMd5");

        AsyncContext asyncContext = Mockito.mock(AsyncContext.class);
        MockHttpServletRequest req = new MockHttpServletRequest();
        setAllGroupParamsForNamespace(req, namespaceId);
        Mockito.when(asyncContext.getRequest()).thenReturn(req);
        Mockito.when(asyncContext.getResponse()).thenReturn(this.httpServletResponse);

        HttpLongPollingDataChangedListener.LongPollingClient client =
                listener.new LongPollingClient(asyncContext, "127.0.0.1", "8080", "info", 60000L, namespaceId);

        client.run();

        ScheduledFuture<?> heartbeatFuture = client.getHeartbeatFuture();
        assertNotNull(heartbeatFuture);
        assertFalse(heartbeatFuture.isCancelled());
        assertFalse(heartbeatFuture.isDone());

        // Assert on the scheduled future's initial delay deterministically without wall-clock sleep
        long remainingDelay = heartbeatFuture.getDelay(TimeUnit.MILLISECONDS);
        assertTrue(remainingDelay > 0 && remainingDelay <= 10000L);

        // Verify scheduled refresh task publishes heartbeat event deterministically
        client.refreshLiveness();
        Mockito.verify(instanceInfoReportEventPublisher).publish(any(InstanceInfoReportEvent.class));

        client.cleanUp();
        assertTrue(heartbeatFuture.isCancelled());

        clearAllGroupsInCache(namespaceId);
    }

    /**
     * Verifies that when a long-poll request completes, all resources and futures are cleanly cleaned up.
     */
    @Test
    @SuppressWarnings("unchecked")
    public void testCleanUpWhenRequestCompletes() throws Exception {
        final String namespaceId = "testNamespaceCleanupComplete";
        populateAllGroupsInCache(namespaceId, "sameMd5");

        AsyncContext asyncContext = Mockito.mock(AsyncContext.class);
        MockHttpServletRequest req = new MockHttpServletRequest();
        setAllGroupParamsForNamespace(req, namespaceId);
        Mockito.when(asyncContext.getRequest()).thenReturn(req);
        Mockito.when(asyncContext.getResponse()).thenReturn(this.httpServletResponse);

        HttpLongPollingDataChangedListener.LongPollingClient client =
                listener.new LongPollingClient(asyncContext, "127.0.0.1", "8080", "info", 60000L, namespaceId);

        client.run();

        assertTrue(listener.getClientsMap().get(namespaceId).contains(client));

        // Complete request with sendResponse
        client.sendResponse(List.of(ConfigGroupEnum.PLUGIN));

        // Client should be marked completed and removed from clientsMap
        assertTrue(client.isCompleted());
        assertFalse(listener.getClientsMap().get(namespaceId).contains(client));

        ScheduledFuture<?> heartbeatFuture = client.getHeartbeatFuture();
        assertNotNull(heartbeatFuture);
        assertTrue(heartbeatFuture.isCancelled());

        clearAllGroupsInCache(namespaceId);
    }

    /**
     * Verifies that when a client unexpectedly disconnects or times out,
     * AsyncListener callbacks trigger immediate cleanup and prevent further reports.
     */
    @Test
    @SuppressWarnings("unchecked")
    public void testCleanUpOnUnexpectedDisconnect() throws Exception {
        final String namespaceId = "testNamespaceDisconnect";
        populateAllGroupsInCache(namespaceId, "sameMd5");

        AsyncContext asyncContext = Mockito.mock(AsyncContext.class);
        MockHttpServletRequest req = new MockHttpServletRequest();
        setAllGroupParamsForNamespace(req, namespaceId);
        Mockito.when(asyncContext.getRequest()).thenReturn(req);
        Mockito.when(asyncContext.getResponse()).thenReturn(this.httpServletResponse);

        HttpLongPollingDataChangedListener.LongPollingClient client =
                listener.new LongPollingClient(asyncContext, "127.0.0.1", "8080", "info", 60000L, namespaceId);

        client.run();

        assertTrue(listener.getClientsMap().get(namespaceId).contains(client));

        // Simulate unexpected disconnect / error from servlet container
        client.onError(new AsyncEvent(asyncContext));

        assertTrue(client.isCompleted());
        assertFalse(listener.getClientsMap().get(namespaceId).contains(client));

        ScheduledFuture<?> heartbeatFuture = client.getHeartbeatFuture();
        assertNotNull(heartbeatFuture);
        assertTrue(heartbeatFuture.isCancelled());

        // Subsequent refresh or sendResponse does not execute
        Mockito.clearInvocations(instanceInfoReportEventPublisher);
        client.refreshLiveness();
        Mockito.verifyNoInteractions(instanceInfoReportEventPublisher);

        clearAllGroupsInCache(namespaceId);
    }

    @ParameterizedTest(name = "Servlet {0} while scheduling a heartbeat")
    @ValueSource(strings = {"error", "timeout", "complete"})
    void testTerminationDuringRegistration(final String callback) throws Exception {
        String namespaceId = "terminatingPoll";
        populateAllGroupsInCache(namespaceId, "sameMd5");
        ScheduledExecutorService liveness = Mockito.mock(ScheduledExecutorService.class);
        HttpLongPollingDataChangedListener polling = new HttpLongPollingDataChangedListener(httpSyncProperties, null, liveness);
        try {
            AsyncContext peerContext = pollingContext(namespaceId);
            HttpLongPollingDataChangedListener.LongPollingClient peer =
                    polling.new LongPollingClient(peerContext, "127.0.0.1", 60000L, namespaceId);
            peer.run();
            AsyncContext context = pollingContext(namespaceId);
            HttpLongPollingDataChangedListener.LongPollingClient client =
                    polling.new LongPollingClient(context, "127.0.0.1", "8080", "info", 60000L, namespaceId);
            ScheduledFuture<?> heartbeat = Mockito.mock(ScheduledFuture.class);
            Mockito.doAnswer(invocation -> {
                AsyncEvent event = new AsyncEvent(context);
                switch (callback) {
                    case "error" -> client.onError(event);
                    case "timeout" -> client.onTimeout(event);
                    default -> client.onComplete(event);
                }
                return heartbeat;
            }).when(liveness).scheduleWithFixedDelay(any(Runnable.class), Mockito.anyLong(), Mockito.anyLong(), any(TimeUnit.class));

            client.run();

            assertEquals(List.of(peer), List.copyOf(polling.getClientsMap().get(namespaceId)));
            assertTrue(client.isCompleted());
            assertTrue(client.getAsyncTimeoutFuture().isCancelled());
            Mockito.verify(heartbeat).cancel(false);
            assertFalse(peer.getAsyncTimeoutFuture().isCancelled());
            populateAllGroupsInCache(namespaceId, "updatedMd5");
            polling.new DataChangeTask(ConfigGroupEnum.PLUGIN, namespaceId).run();
            Mockito.verify(peerContext).complete();
            Mockito.verify(context, Mockito.never()).getResponse();
            Mockito.verify(context, Mockito.never()).complete();
        } finally {
            polling.destroy();
            clearAllGroupsInCache(namespaceId);
        }
    }

    @Test
    void testDisconnectWhileSchedulingTimeoutWithoutHeartbeat() throws Exception {
        String namespaceId = "terminatingPollWithoutPort";
        populateAllGroupsInCache(namespaceId, "sameMd5");
        ScheduledExecutorService scheduler = Mockito.mock(ScheduledExecutorService.class);
        HttpLongPollingDataChangedListener polling = new HttpLongPollingDataChangedListener(httpSyncProperties, scheduler, null);
        try {
            AsyncContext context = pollingContext(namespaceId);
            HttpLongPollingDataChangedListener.LongPollingClient client =
                    polling.new LongPollingClient(context, "127.0.0.1", 60000L, namespaceId);
            ScheduledFuture<?> timeout = Mockito.mock(ScheduledFuture.class);
            Mockito.doAnswer(invocation -> {
                client.onError(new AsyncEvent(context));
                return timeout;
            }).when(scheduler).schedule(any(Runnable.class), Mockito.anyLong(), any(TimeUnit.class));

            client.run();

            assertTrue(polling.getClientsMap().get(namespaceId).isEmpty());
            Mockito.verify(timeout).cancel(false);
            assertNull(client.getHeartbeatFuture());
            Mockito.verify(context, Mockito.never()).complete();
        } finally {
            polling.destroy();
            clearAllGroupsInCache(namespaceId);
        }
    }

    @Test
    void testFirstHeartbeatCanRunBeforeSchedulingReturns() throws Exception {
        String namespaceId = "earlyHeartbeat";
        populateAllGroupsInCache(namespaceId, "sameMd5");
        ScheduledExecutorService liveness = Mockito.mock(ScheduledExecutorService.class);
        HttpLongPollingDataChangedListener polling = new HttpLongPollingDataChangedListener(httpSyncProperties, null, liveness);
        try {
            AsyncContext context = pollingContext(namespaceId);
            HttpLongPollingDataChangedListener.LongPollingClient client =
                    polling.new LongPollingClient(context, "127.0.0.1", "8080", "info", 60000L, namespaceId);
            ScheduledFuture<?> heartbeat = Mockito.mock(ScheduledFuture.class);
            Mockito.doAnswer(invocation -> {
                invocation.<Runnable>getArgument(0).run();
                return heartbeat;
            }).when(liveness).scheduleWithFixedDelay(any(Runnable.class), Mockito.anyLong(), Mockito.anyLong(), any(TimeUnit.class));

            client.run();

            assertFalse(client.getAsyncTimeoutFuture().isCancelled());
            Mockito.verify(instanceInfoReportEventPublisher).publish(any(InstanceInfoReportEvent.class));
            client.sendResponse(List.of());
            Mockito.verify(context).complete();
            Mockito.verify(heartbeat).cancel(false);
        } finally {
            polling.destroy();
            clearAllGroupsInCache(namespaceId);
        }
    }

    private AsyncContext pollingContext(final String namespaceId) {
        AsyncContext context = Mockito.mock(AsyncContext.class);
        MockHttpServletRequest request = new MockHttpServletRequest();
        setAllGroupParamsForNamespace(request, namespaceId);
        Mockito.when(context.getRequest()).thenReturn(request);
        Mockito.when(context.getResponse()).thenReturn(new MockHttpServletResponse());
        return context;
    }

    /**
     * Verifies that when client port is '0', no heartbeat future is scheduled.
     */
    @Test
    public void testClientPortZeroDoesNotScheduleHeartbeat() throws Exception {
        final String namespaceId = "testNamespacePortZero";
        populateAllGroupsInCache(namespaceId, "sameMd5");

        AsyncContext asyncContext = Mockito.mock(AsyncContext.class);
        MockHttpServletRequest req = new MockHttpServletRequest();
        setAllGroupParamsForNamespace(req, namespaceId);
        Mockito.when(asyncContext.getRequest()).thenReturn(req);
        Mockito.when(asyncContext.getResponse()).thenReturn(this.httpServletResponse);

        HttpLongPollingDataChangedListener.LongPollingClient client =
                listener.new LongPollingClient(asyncContext, "127.0.0.1", "0", "info", 60000L, namespaceId);

        client.run();

        assertNull(client.getHeartbeatFuture());

        client.cleanUp();
        clearAllGroupsInCache(namespaceId);
    }

    // ---- helper methods ----

    private void cleanUpHeldDefaultNamespaceClient() throws Exception {
        ScheduledExecutorService scheduler = (ScheduledExecutorService) ReflectionTestUtils.getField(listener, "scheduler");
        scheduler.submit(() -> { }).get(5, TimeUnit.SECONDS);
        BlockingQueue<HttpLongPollingDataChangedListener.LongPollingClient> clients = listener.getClientsMap().get(DEFAULT_NAMESPACE);
        assertNotNull(clients);
        assertEquals(1, clients.size());
        clients.element().cleanUp();
    }

    private void populateAllGroupsInCache(final String namespaceId, final String md5) throws Exception {
        for (ConfigGroupEnum group : ConfigGroupEnum.values()) {
            String cacheKey = HttpLongPollingDataChangedListener.buildCacheKey(namespaceId, group.name());
            getCache().put(cacheKey, new ConfigDataCache(cacheKey, "{}", md5, 1000L, namespaceId));
        }
    }

    private void clearAllGroupsInCache(final String namespaceId) throws Exception {
        for (ConfigGroupEnum group : ConfigGroupEnum.values()) {
            String cacheKey = HttpLongPollingDataChangedListener.buildCacheKey(namespaceId, group.name());
            getCache().remove(cacheKey);
        }
    }

    private void setAllGroupParamsDefault(final MockHttpServletRequest request) {
        setAllGroupParamsForNamespace(request, DEFAULT_NAMESPACE);
    }

    private void setAllGroupParamsForNamespace(final MockHttpServletRequest request, final String namespaceId) {
        request.setParameter("namespaceId", namespaceId);
        for (ConfigGroupEnum group : ConfigGroupEnum.values()) {
            String cacheKey = HttpLongPollingDataChangedListener.buildCacheKey(namespaceId, group.name());
            ConfigDataCache existing = getUncheckedCache().get(cacheKey);
            String md5 = Objects.nonNull(existing) ? existing.getMd5() : "defaultMd5";
            request.setParameter(group.name(), md5 + ",500");
        }
    }

    private ConcurrentMap<String, ConfigDataCache> getUncheckedCache() {
        try {
            return getCache();
        } catch (Exception e) {
            throw new RuntimeException(e);
        }
    }

    private ConcurrentMap<String, ConfigDataCache> getCache() throws Exception {
        Field cacheField = AbstractDataChangedListener.class.getDeclaredField("CACHE");
        cacheField.setAccessible(true);
        return (ConcurrentMap<String, ConfigDataCache>) cacheField.get(null);
    }

    private boolean invokeCheckCacheDelayAndUpdate(final ConfigDataCache serverCache,
                                                   final String clientMd5, final long clientModifyTime) throws Exception {
        return invokeCheckCacheDelayAndUpdate(listener, serverCache, clientMd5, clientModifyTime);
    }

    private boolean invokeCheckCacheDelayAndUpdate(final HttpLongPollingDataChangedListener target,
                                                   final ConfigDataCache serverCache,
                                                   final String clientMd5, final long clientModifyTime) throws Exception {
        Method method = HttpLongPollingDataChangedListener.class.getDeclaredMethod(
                "checkCacheDelayAndUpdate", ConfigDataCache.class, String.class, long.class);
        method.setAccessible(true);
        return (boolean) method.invoke(target, serverCache, clientMd5, clientModifyTime);
    }

    @SuppressWarnings("unchecked")
    private List<ConfigGroupEnum> invokeCompareChangedGroup(final HttpServletRequest request) throws Exception {
        return invokeCompareChangedGroup(listener, request);
    }

    @SuppressWarnings("unchecked")
    private List<ConfigGroupEnum> invokeCompareChangedGroup(final HttpLongPollingDataChangedListener target,
                                                            final HttpServletRequest request) throws Exception {
        Method method = HttpLongPollingDataChangedListener.class.getDeclaredMethod(
                "compareChangedGroup", HttpServletRequest.class);
        method.setAccessible(true);
        return (List<ConfigGroupEnum>) method.invoke(target, request);
    }

    private void injectListenerField(final HttpLongPollingDataChangedListener target,
                                     final String fieldName,
                                     final Object value) throws Exception {
        Field field = AbstractDataChangedListener.class.getDeclaredField(fieldName);
        field.setAccessible(true);
        field.set(target, value);
    }

    private void invokeGenerateResponse(final jakarta.servlet.http.HttpServletResponse response,
                                        final List<ConfigGroupEnum> changedGroups) throws Exception {
        Method method = HttpLongPollingDataChangedListener.class.getDeclaredMethod(
                "generateResponse", jakarta.servlet.http.HttpServletResponse.class, List.class);
        method.setAccessible(true);
        method.invoke(listener, response, changedGroups);
    }

    private String invokeGetRemoteIp(final HttpServletRequest request) throws Exception {
        Method method = HttpLongPollingDataChangedListener.class.getDeclaredMethod("getRemoteIp", HttpServletRequest.class);
        method.setAccessible(true);
        return (String) method.invoke(null, request);
    }

    private String invokeGetNamespaceId(final HttpServletRequest request) throws Exception {
        Method method = HttpLongPollingDataChangedListener.class.getDeclaredMethod("getNamespaceId", HttpServletRequest.class);
        method.setAccessible(true);
        return (String) method.invoke(null, request);
    }

    private static final class RecordingHttpLongPollingDataChangedListener extends HttpLongPollingDataChangedListener {

        private final String refreshedId;

        private String refreshedNamespace;

        private RecordingHttpLongPollingDataChangedListener(final HttpSyncProperties httpSyncProperties, final String refreshedId) {
            super(httpSyncProperties);
            this.refreshedId = refreshedId;
        }

        private ConfigDataCache seedCache(final String namespaceId, final String id) {
            PluginData data = PluginData.builder().id(id).namespaceId(namespaceId).build();
            updateCache(ConfigGroupEnum.PLUGIN, () -> List.of(data), namespaceId);
            return CACHE.get(buildCacheKey(namespaceId, ConfigGroupEnum.PLUGIN.name()));
        }

        @Override
        protected void refreshLocalCache(final String namespaceId) {
            refreshedNamespace = namespaceId;
            seedCache(namespaceId, refreshedId);
        }
    }
}
