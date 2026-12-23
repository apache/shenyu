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

package org.apache.shenyu.admin.service.impl;

import org.apache.shenyu.admin.config.properties.InstanceRetentionProperties;
import org.apache.shenyu.admin.model.event.instance.InstanceInfoReportEvent;
import org.apache.shenyu.admin.model.vo.InstanceDataVisualVO;
import org.apache.shenyu.admin.model.vo.InstanceInfoVO;
import org.apache.shenyu.admin.service.InstanceInfoService;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingGuard;
import org.apache.shenyu.common.constant.InstanceTypeConstants;
import org.apache.shenyu.common.enums.InstanceStatusEnum;
import org.apache.shenyu.common.enums.ReadinessStatusEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.register.common.dto.InstanceBeatInfoDTO;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.NullAndEmptySource;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.Mockito;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;
import org.springframework.context.annotation.AnnotationConfigApplicationContext;
import org.springframework.test.util.ReflectionTestUtils;

import java.sql.Timestamp;
import java.time.Clock;
import java.time.Duration;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.ScheduledThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.locks.ReentrantLock;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.BiFunction;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.equalTo;
import static org.hamcrest.Matchers.greaterThan;
import static org.hamcrest.Matchers.hasSize;
import static org.hamcrest.Matchers.lessThan;
import static org.hamcrest.Matchers.notNullValue;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class InstanceCheckServiceTest {

    @InjectMocks
    private InstanceCheckService instanceCheckService;

    @Mock
    private InstanceInfoService instanceInfoService;

    @Mock
    private RegistrationFencingGuard registrationFencingGuard;

    @Mock
    private InstanceRetentionProperties instanceRetentionProperties;

    private InstanceInfoVO vo;

    @BeforeEach
    void setUp() {
        instanceCheckService = new InstanceCheckService(instanceInfoService, registrationFencingGuard, instanceRetentionProperties);
        vo = buildVO("127.0.0.1", "8080", "grpc", "ns");
    }

    @Test
    void testSpringCreatesServiceWithProductionClock() {
        try (AnnotationConfigApplicationContext context = new AnnotationConfigApplicationContext()) {
            context.registerBean(InstanceInfoService.class, () -> instanceInfoService);
            context.registerBean(RegistrationFencingGuard.class, () -> registrationFencingGuard);
            context.registerBean(InstanceRetentionProperties.class, InstanceRetentionProperties::new);
            context.register(InstanceCheckService.class);
            context.refresh();

            InstanceCheckService service = context.getBean(InstanceCheckService.class);
            InstanceBeatInfoDTO dto = buildDTO("127.0.0.1", "8080", "grpc", "ns");
            service.handleBeatInfo(dto);
            assertNotNull(service.getInstanceHealthBeatInfo(dto));
        }
    }

    @Test
    void testHeartbeatNormalizesLegacyInformation() {
        String information = "{\"cpu\":4,\"os\":\"Windows\"}";
        InstanceBeatInfoDTO dto = buildDTO("127.0.0.1", "8080", "http", "ns");
        dto.setInstanceInfo(GsonUtils.getInstance().toJson(information));

        instanceCheckService.handleBeatInfo(dto);

        InstanceInfoVO actual = instanceCheckService.getInstanceHealthBeatInfo(dto);
        assertEquals(information, actual.getInstanceInfo());
        assertEquals(1, actual.getInstanceState());
    }

    @Test
    void testCurrentHeartbeatInformationIsPreserved() {
        String information = "{\"cpu\":4}";
        InstanceBeatInfoDTO dto = buildDTO("127.0.0.1", "8080", "http", "ns");
        dto.setInstanceInfo(information);

        instanceCheckService.handleBeatInfo(dto);

        assertEquals(information, instanceCheckService.getInstanceHealthBeatInfo(dto).getInstanceInfo());
    }

    @ParameterizedTest
    @NullAndEmptySource
    @ValueSource(strings = {"{broken}", "[]", "true", "not-json"})
    void testInvalidOptionalInformationDoesNotStopHeartbeats(final String information) {
        InstanceBeatInfoDTO dto = buildDTO("127.0.0.1", "8080", "http", "ns");
        dto.setInstanceInfo(information);

        assertDoesNotThrow(() -> instanceCheckService.handleBeatInfo(dto));

        InstanceInfoVO actual = instanceCheckService.getInstanceHealthBeatInfo(dto);
        assertEquals("{}", actual.getInstanceInfo());
        assertEquals(1, actual.getInstanceState());
        actual.setLastHeartBeatTime(0L);
        assertDoesNotThrow(() -> instanceCheckService.handleBeatInfo(dto));
        assertThat(actual.getLastHeartBeatTime(), greaterThan(0L));
    }

    @Test
    void testFetchInstanceDataAndGetInstanceHealthBeatInfo() {
        when(instanceInfoService.list()).thenReturn(Collections.singletonList(vo));
        instanceCheckService.fetchInstanceData();
        String key = instanceCheckService.getInstanceKey(vo);
        InstanceInfoVO cached = instanceCheckService.getInstanceHealthBeatInfo(key);
        assertNotNull(cached);
        assertEquals(vo.getInstanceIp(), cached.getInstanceIp());
    }

    @Test
    void testFetchInstanceDataNormalizesNullState() {
        vo.setInstanceState(null);
        when(instanceInfoService.list()).thenReturn(Collections.singletonList(vo));

        instanceCheckService.fetchInstanceData();

        assertEquals(0, vo.getInstanceState());
    }

    @Test
    void testFetchInstanceDataKeepsLiveHeartbeatOverStaleSnapshot() {
        InstanceInfoVO dbVo = buildVO("127.0.0.1", "8080", "grpc", "ns");
        dbVo.setInstanceState(0);
        when(instanceInfoService.list()).thenReturn(Collections.singletonList(dbVo));

        // a heartbeat for the same identity was accepted before the restore completes
        instanceCheckService.handleBeatInfo(buildDTO("127.0.0.1", "8080", "grpc", "ns"));
        String key = "127.0.0.1:8080@grpc#ns";
        InstanceInfoVO live = instanceCheckService.getInstanceHealthBeatInfo(key);
        assertNotNull(live);
        long liveBeat = live.getLastHeartBeatTime();

        instanceCheckService.fetchInstanceData();

        InstanceInfoVO after = instanceCheckService.getInstanceHealthBeatInfo(key);
        assertNotNull(after);
        assertEquals(liveBeat, after.getLastHeartBeatTime());
        assertEquals(1, after.getInstanceState());
    }

    @Test
    void testFetchInstanceDataRestoresAbsentIdentity() {
        InstanceInfoVO dbVo = buildVO("10.1.1.1", "9090", "http", "ns2");
        when(instanceInfoService.list()).thenReturn(Collections.singletonList(dbVo));

        instanceCheckService.fetchInstanceData();

        assertNotNull(instanceCheckService.getInstanceHealthBeatInfo("10.1.1.1:9090@http#ns2"));
    }

    @Test
    void testFetchInstanceDataSkipsProtectedClientObservation() {
        InstanceInfoVO protectedInstance = buildVO("10.1.1.2", "9091", InstanceTypeConstants.CLIENT_INSTANCE_TYPE, "ns2");
        when(instanceInfoService.list()).thenReturn(Collections.singletonList(protectedInstance));
        when(registrationFencingGuard.isProtectedAddress("ns2", "10.1.1.2", 9091)).thenReturn(true);

        instanceCheckService.fetchInstanceData();

        assertNull(instanceCheckService.getInstanceHealthBeatInfo("10.1.1.2:9091@client#ns2"));
    }

    @Test
    void testProtectedClientHeartbeatIsNotCachedOrPersisted() {
        InstanceBeatInfoDTO protectedHeartbeat = buildDTO("10.1.1.3", "9092", InstanceTypeConstants.CLIENT_INSTANCE_TYPE, "ns2");
        when(registrationFencingGuard.isProtectedAddress("ns2", "10.1.1.3", 9092)).thenReturn(true);

        assertTrue(instanceCheckService.handleBeatInfo(protectedHeartbeat));
        assertNull(instanceCheckService.getInstanceHealthBeatInfo(protectedHeartbeat));

        instanceCheckService.syncDB();

        verify(instanceInfoService, never()).createOrUpdate(any(InstanceInfoVO.class));
    }

    @Test
    void testSyncDBSkipsClientObservationThatBecameProtected() {
        InstanceBeatInfoDTO heartbeat = buildDTO("10.1.1.4", "9093", InstanceTypeConstants.CLIENT_INSTANCE_TYPE, "ns2");
        when(registrationFencingGuard.isProtectedAddress("ns2", "10.1.1.4", 9093)).thenReturn(false, true);
        assertTrue(instanceCheckService.handleBeatInfo(heartbeat));
        assertNotNull(instanceCheckService.getInstanceHealthBeatInfo(heartbeat));

        instanceCheckService.syncDB();

        verify(instanceInfoService, never()).createOrUpdate(any(InstanceInfoVO.class));
    }

    @Test
    void testHandleBeatInfoIgnoresIncompleteIdentity() {
        InstanceBeatInfoDTO blankIp = buildDTO("", "8080", "grpc", "ns");
        InstanceBeatInfoDTO blankPort = buildDTO("127.0.0.1", "", "grpc", "ns");
        InstanceBeatInfoDTO blankType = buildDTO("127.0.0.1", "8080", "", "ns");
        InstanceBeatInfoDTO whitespaceIp = buildDTO(" ", "8080", "grpc", "ns");

        for (InstanceBeatInfoDTO dto : Arrays.asList(blankIp, blankPort, blankType, whitespaceIp)) {
            assertFalse(instanceCheckService.handleBeatInfo(dto));
            assertNull(instanceCheckService.getInstanceHealthBeatInfo(dto),
                    "an incomplete identity must not create a live entry");
        }

        instanceCheckService.syncDB();
        verify(instanceInfoService, times(0)).createOrUpdate(any(InstanceInfoVO.class));
    }

    @Test
    void testHandleBeatInfoDefaultsBlankNamespace() {
        final InstanceBeatInfoDTO blankNs = buildDTO("127.0.0.1", "8080", "grpc", "");
        final InstanceBeatInfoDTO whitespaceNs = buildDTO("10.0.0.1", "9090", "http", "  ");

        assertTrue(instanceCheckService.handleBeatInfo(blankNs));
        assertNotNull(instanceCheckService.getInstanceHealthBeatInfo(blankNs));
        assertEquals(SYS_DEFAULT_NAMESPACE_ID, instanceCheckService.getInstanceHealthBeatInfo(blankNs).getNamespaceId());

        assertTrue(instanceCheckService.handleBeatInfo(whitespaceNs));
        assertEquals(SYS_DEFAULT_NAMESPACE_ID, instanceCheckService.getInstanceHealthBeatInfo(whitespaceNs).getNamespaceId());
    }

    @Test
    void testHandleBeatInfoAcceptsCompleteIdentity() {
        assertTrue(instanceCheckService.handleBeatInfo(buildDTO("127.0.0.1", "8080", "grpc", "ns")));
        assertNotNull(instanceCheckService.getInstanceHealthBeatInfo("127.0.0.1:8080@grpc#ns"));
    }

    @Test
    void testGetInstanceKeyForVOAndDTO() {
        String keyVo = instanceCheckService.getInstanceKey(vo);
        InstanceBeatInfoDTO dto = buildDTO("127.0.0.1", "8080", "grpc", "ns");
        String keyDto = instanceCheckService.getInstanceKey(dto);
        assertThat(keyVo, equalTo("127.0.0.1:8080@grpc#ns"));
        assertThat(keyDto, equalTo("127.0.0.1:8080@grpc#ns"));
    }

    @Test
    void testGetInstanceHealthBeatInfoByDTO() {
        InstanceBeatInfoDTO dto = buildDTO("127.0.0.1", "8080", "grpc", "ns");
        instanceCheckService.handleBeatInfo(dto);
        InstanceInfoVO cached = instanceCheckService.getInstanceHealthBeatInfo(dto);
        assertNotNull(cached);
        assertEquals("127.0.0.1", cached.getInstanceIp());
    }

    @Test
    void testHandleBeatInfoNewAndExisting() {
        Clock clock = mock(Clock.class);
        when(clock.millis()).thenReturn(1000L, 2000L);
        InstanceCheckService controlledService = new InstanceCheckService(instanceInfoService, registrationFencingGuard, instanceRetentionProperties, clock);
        InstanceBeatInfoDTO dto = buildDTO("127.0.0.1", "8080", "grpc", "ns");
        controlledService.handleBeatInfo(dto);
        InstanceInfoVO first = controlledService.getInstanceHealthBeatInfo(dto);
        assertNotNull(first);
        long firstBeat = first.getLastHeartBeatTime();
        assertEquals(1000L, firstBeat);
        
        controlledService.handleBeatInfo(dto);
        InstanceInfoVO second = controlledService.getInstanceHealthBeatInfo(dto);
        assertNotNull(second);
        assertEquals(2000L, second.getLastHeartBeatTime());
        verify(clock, times(2)).millis();
    }

    @Test
    void testHandleBeatInfoRefreshesInstanceInfoOnExistingIdentity() {

        InstanceBeatInfoDTO first = buildDTO("127.0.0.1", "8080", "grpc", "ns");
        first.setInstanceInfo("{\"version\":\"1.0\"}");
        instanceCheckService.handleBeatInfo(first);
        InstanceInfoVO cached = instanceCheckService.getInstanceHealthBeatInfo(first);
        assertNotNull(cached);
        assertEquals("{\"version\":\"1.0\"}", cached.getInstanceInfo());

        // same identity reports again with changed metadata
        InstanceBeatInfoDTO second = buildDTO("127.0.0.1", "8080", "grpc", "ns");
        second.setInstanceInfo("{\"version\":\"2.0\"}");
        instanceCheckService.handleBeatInfo(second);

        assertEquals("{\"version\":\"2.0\"}", cached.getInstanceInfo());
    }

    @Test
    void testHandleBeatInfoKeepsInstanceInfoWhenBeatCarriesBlank() {
        InstanceBeatInfoDTO first = buildDTO("127.0.0.1", "8080", "grpc", "ns");

        first.setInstanceInfo("{\"version\":\"1.0\"}");
        instanceCheckService.handleBeatInfo(first);

        InstanceInfoVO cached =
                instanceCheckService.getInstanceHealthBeatInfo(first);
        assertNotNull(cached);

        InstanceBeatInfoDTO blank =
                buildDTO("127.0.0.1", "8080", "grpc", "ns");
        blank.setInstanceInfo("");
        instanceCheckService.handleBeatInfo(blank);
        assertEquals("{\"version\":\"1.0\"}", cached.getInstanceInfo());
    }

    @Test
    void testSyncDB() {
        InstanceBeatInfoDTO dto = buildDTO("127.0.0.1", "8080", "grpc", "ns");
        instanceCheckService.handleBeatInfo(dto);
        instanceCheckService.syncDB();
        verify(instanceInfoService, times(1)).createOrUpdate(any(InstanceInfoVO.class));
    }

    @Test
    void testScheduledSyncContinuesAfterPersistenceFailure() {
        final InstanceBeatInfoDTO failedInstance = buildDTO("127.0.0.1", "8080", "grpc", "ns");
        final InstanceBeatInfoDTO healthyInstance = buildDTO("127.0.0.2", "8080", "grpc", "ns");
        instanceCheckService.handleBeatInfo(failedInstance);
        instanceCheckService.handleBeatInfo(healthyInstance);
        final AtomicInteger failedInstanceAttempts = new AtomicInteger();
        final AtomicInteger healthyInstanceAttempts = new AtomicInteger();
        doAnswer(invocation -> {
            final InstanceInfoVO instanceInfo = invocation.getArgument(0);
            if ("127.0.0.1".equals(instanceInfo.getInstanceIp()) && failedInstanceAttempts.getAndIncrement() == 0) {
                throw new IllegalStateException("database unavailable");
            }
            if ("127.0.0.2".equals(instanceInfo.getInstanceIp())) {
                healthyInstanceAttempts.incrementAndGet();
            }
            return null;
        }).when(instanceInfoService).createOrUpdate(any(InstanceInfoVO.class));

        assertDoesNotThrow(() -> instanceCheckService.syncDB());
        assertDoesNotThrow(() -> instanceCheckService.syncDB());

        verify(instanceInfoService, times(4)).createOrUpdate(any(InstanceInfoVO.class));
        assertEquals(2, failedInstanceAttempts.get());
        assertEquals(2, healthyInstanceAttempts.get());
    }

    @Test
    void testCloseWithoutSetup() {
        assertDoesNotThrow(instanceCheckService::close);
    }

    @Test
    void testCloseContinuesAfterPersistenceFailure() {
        final InstanceBeatInfoDTO dto = buildDTO("127.0.0.1", "8080", "grpc", "ns");
        instanceCheckService.handleBeatInfo(dto);
        doThrow(new IllegalStateException("database unavailable"))
                .when(instanceInfoService).createOrUpdate(any(InstanceInfoVO.class));

        assertDoesNotThrow(instanceCheckService::close);

        assertNull(instanceCheckService.getInstanceHealthBeatInfo(dto));
    }

    @Test
    void testOnInstanceInfoReport() {
        InstanceInfoReportEvent event = InstanceInfoReportEvent.builder()
                .instanceIp("10.0.0.1")
                .instancePort("9000")
                .instanceType("http")
                .instanceInfo("info")
                .namespaceId("ns2")
                .build();
        instanceCheckService.onInstanceInfoReport(event);
        InstanceBeatInfoDTO dto = buildDTO("10.0.0.1", "9000", "http", "ns2");
        InstanceInfoVO cached = instanceCheckService.getInstanceHealthBeatInfo(dto);
        assertThat(cached, notNullValue());
        assertEquals("10.0.0.1", cached.getInstanceIp());
    }

    @Test
    void testGetInstanceDataVisual() {
        // add two instances, then adjust state of one
        InstanceBeatInfoDTO dto1 = buildDTO("1.1.1.1", "8081", "grpc", "nsA");
        InstanceBeatInfoDTO dto2 = buildDTO("2.2.2.2", "8082", "grpc", "nsB");
        instanceCheckService.handleBeatInfo(dto1);
        instanceCheckService.handleBeatInfo(dto2);
        // mark dto2 as DELETED by editing the cached VO
        InstanceInfoVO cached2 = instanceCheckService.getInstanceHealthBeatInfo(dto2);
        cached2.setInstanceState(0);

        InstanceDataVisualVO all = instanceCheckService.getInstanceDataVisual("");
        assertNotNull(all);
        assertThat(all.getPieData(), hasSize(2));
        assertThat(all.getLineData(), hasSize(3));
        all.getLineData().forEach(line -> assertThat(line.getData(), hasSize(20)));

        InstanceDataVisualVO nsAData = instanceCheckService.getInstanceDataVisual("nsA");
        assertNotNull(nsAData);
        assertThat(nsAData.getPieData(), hasSize(1));
    }

    @Test
    void testGetInstanceDataVisualIgnoresNullState() {
        InstanceBeatInfoDTO dto = buildDTO("3.3.3.3", "8083", "grpc", "nsC");
        instanceCheckService.handleBeatInfo(dto);
        instanceCheckService.getInstanceHealthBeatInfo(dto).setInstanceState(null);

        assertDoesNotThrow(() -> instanceCheckService.getInstanceDataVisual(""));
    }

    @Test
    void testChartsDistinguishDeletedAndUnrecognizedStates() {
        InstanceBeatInfoDTO deleted = buildDTO("3.3.3.3", "8083", "grpc", "ns");
        InstanceBeatInfoDTO unknown = buildDTO("4.4.4.4", "8084", "grpc", "ns");
        instanceCheckService.handleBeatInfo(deleted);
        instanceCheckService.handleBeatInfo(unknown);
        instanceCheckService.getInstanceHealthBeatInfo(deleted).setInstanceState(0);
        instanceCheckService.getInstanceHealthBeatInfo(unknown).setInstanceState(99);

        InstanceDataVisualVO charts = instanceCheckService.getInstanceDataVisual("ns");

        assertEquals(1L, charts.getPieData().stream().filter(entry -> "DELETED".equals(entry.getName())).findFirst().orElseThrow().getValue());
        assertEquals(1L, charts.getPieData().stream().filter(entry -> "UNKNOWN".equals(entry.getName())).findFirst().orElseThrow().getValue());
        assertEquals(0, instanceCheckService.getInstanceHealthBeatInfo(deleted).getInstanceState());
        assertEquals(99, instanceCheckService.getInstanceHealthBeatInfo(unknown).getInstanceState());
    }

    @Test
    void testExpiryAndRecoveryKeepPersistedStateCodes() {
        InstanceBeatInfoDTO heartbeat = buildDTO("5.5.5.5", "8085", "grpc", "ns");
        instanceCheckService.handleBeatInfo(heartbeat);
        InstanceInfoVO instance = instanceCheckService.getInstanceHealthBeatInfo(heartbeat);
        assertEquals(1, instance.getInstanceState());
        ReflectionTestUtils.setField(instanceCheckService, "instanceHeartBeatTimeOut", 1000L);
        ReflectionTestUtils.setField(instanceCheckService, "deleteTimeout", 10000L);
        instance.setLastHeartBeatTime(System.currentTimeMillis() - 5000L);

        ReflectionTestUtils.invokeMethod(instanceCheckService, "doCheck");
        assertEquals(2, instance.getInstanceState());
        instance.setLastHeartBeatTime(0L);
        ReflectionTestUtils.invokeMethod(instanceCheckService, "doCheck");
        assertEquals(0, instance.getInstanceState());

        instanceCheckService.handleBeatInfo(heartbeat);
        ReflectionTestUtils.invokeMethod(instanceCheckService, "doCheck");
        assertEquals(1, instance.getInstanceState());
    }

    @Test
    void testDoCheckWithNullStateDoesNotThrow() {
        InstanceBeatInfoDTO dto = buildDTO("4.4.4.4", "8084", "grpc", "nsD");
        instanceCheckService.handleBeatInfo(dto);
        InstanceInfoVO cached = instanceCheckService.getInstanceHealthBeatInfo(dto);
        cached.setInstanceState(null);

        assertDoesNotThrow(() -> ReflectionTestUtils.invokeMethod(instanceCheckService, "doCheck"));
    }

    @Test
    void testDoCheckAppendsOneHistorySamplePerCycle() {
        InstanceInfoVO first = buildVO("10.0.0.1", "8080", "http", "ns");
        InstanceInfoVO second = buildVO("10.0.0.2", "8080", "http", "ns");
        when(instanceInfoService.list()).thenReturn(Arrays.asList(first, second));
        instanceCheckService.fetchInstanceData();

        ReflectionTestUtils.invokeMethod(instanceCheckService, "doCheck");

        long sampledPoints = instanceCheckService.getInstanceDataVisual("ns").getLineData().stream()
                .flatMap(line -> line.getData().stream())
                .filter(value -> value > 0)
                .count();
        assertEquals(1, sampledPoints, "one scheduled check must append exactly one history sample");
    }

    @Test
    void testBlockedSyncDoesNotBlockLivenessCheck() throws Exception {
        InstanceBeatInfoDTO dto = buildDTO("192.168.1.10", "8080", "http", "ns-test");
        instanceCheckService.handleBeatInfo(dto);
        InstanceInfoVO cached = instanceCheckService.getInstanceHealthBeatInfo(dto);
        assertNotNull(cached);
        assertEquals(InstanceStatusEnum.ONLINE.getCode(), cached.getInstanceState());

        // Expire heartbeat beyond timeout threshold (20 seconds)
        cached.setLastHeartBeatTime(System.currentTimeMillis() - 25000);

        CountDownLatch syncStartedLatch = new CountDownLatch(1);
        CountDownLatch syncUnblockLatch = new CountDownLatch(1);

        Mockito.doAnswer(invocation -> {
            syncStartedLatch.countDown();
            syncUnblockLatch.await(5, TimeUnit.SECONDS);
            return null;
        }).when(instanceInfoService).createOrUpdate(any(InstanceInfoVO.class));

        Thread syncThread = new Thread(() -> instanceCheckService.syncDB());
        syncThread.start();

        boolean started = syncStartedLatch.await(5, TimeUnit.SECONDS);
        assertThat(started, equalTo(true));

        // Independent liveness check must advance state to OFFLINE without being blocked by syncDB
        ReflectionTestUtils.invokeMethod(instanceCheckService, "doCheck");
        assertEquals(InstanceStatusEnum.OFFLINE.getCode(), cached.getInstanceState());

        syncUnblockLatch.countDown();
        syncThread.join(5000);
        assertThat(syncThread.isAlive(), equalTo(false));
    }

    @Test
    void testSetupAndCloseWithMultipleNamespaces() {
        InstanceInfoVO vo1 = buildVO("10.0.0.1", "8080", "http", "ns1");
        InstanceInfoVO vo2 = buildVO("10.0.0.2", "8080", "http", "ns2");
        when(instanceInfoService.list()).thenReturn(Arrays.asList(vo1, vo2));

        assertDoesNotThrow(() -> {
            instanceCheckService.setup();
            instanceCheckService.close();
        });
        verify(instanceInfoService, times(2)).createOrUpdate(any(InstanceInfoVO.class));
    }

    @Test
    void testSyncDBExceptionHandling() {
        InstanceBeatInfoDTO dto = buildDTO("10.0.0.3", "8080", "http", "ns");
        instanceCheckService.handleBeatInfo(dto);
        Mockito.doThrow(new RuntimeException("database failure"))
                .when(instanceInfoService).createOrUpdate(any(InstanceInfoVO.class));

        assertDoesNotThrow(() -> instanceCheckService.syncDB());
    }

    @Test
    void testCloseShutsDownExecutorsWhenFinalSyncFails() {
        InstanceBeatInfoDTO dto = buildDTO("10.0.0.9", "8080", "http", "ns");
        instanceCheckService.handleBeatInfo(dto);
        instanceCheckService.setup();

        Mockito.doThrow(new RuntimeException("db error on close"))
                .when(instanceInfoService).createOrUpdate(any(InstanceInfoVO.class));

        assertDoesNotThrow(() -> instanceCheckService.close());

        ScheduledThreadPoolExecutor exec = (ScheduledThreadPoolExecutor) ReflectionTestUtils.getField(instanceCheckService, "executor");
        ScheduledThreadPoolExecutor syncExec = (ScheduledThreadPoolExecutor) ReflectionTestUtils.getField(instanceCheckService, "syncExecutor");
        assertNotNull(exec);
        assertNotNull(syncExec);
        assertThat(exec.isShutdown(), equalTo(true));
        assertThat(syncExec.isShutdown(), equalTo(true));

        // repeated close should also be safe and not throw
        assertDoesNotThrow(() -> instanceCheckService.close());
    }

    @Test
    void testSyncDBContinuesOnException() {
        InstanceBeatInfoDTO dto1 = buildDTO("127.0.0.1", "8080", "grpc", "ns1");
        InstanceBeatInfoDTO dto2 = buildDTO("127.0.0.2", "8081", "grpc", "ns2");
        instanceCheckService.handleBeatInfo(dto1);
        instanceCheckService.handleBeatInfo(dto2);

        Mockito.doThrow(new RuntimeException("db error"))
                .doNothing()
                .when(instanceInfoService).createOrUpdate(any(InstanceInfoVO.class));

        assertDoesNotThrow(() -> instanceCheckService.syncDB());
        verify(instanceInfoService, times(2)).createOrUpdate(any(InstanceInfoVO.class));
    }

    @Test
    void testSetupClosesExistingExecutorsOnReelection() {
        instanceCheckService.setup();
        ScheduledThreadPoolExecutor firstExec = (ScheduledThreadPoolExecutor) ReflectionTestUtils.getField(instanceCheckService, "executor");
        ScheduledThreadPoolExecutor firstSyncExec = (ScheduledThreadPoolExecutor) ReflectionTestUtils.getField(instanceCheckService, "syncExecutor");
        assertNotNull(firstExec);
        assertNotNull(firstSyncExec);
        assertFalse(firstExec.isShutdown());
        assertFalse(firstSyncExec.isShutdown());

        instanceCheckService.setup();
        assertTrue(firstExec.isShutdown());
        assertTrue(firstSyncExec.isShutdown());

        ScheduledThreadPoolExecutor secondExec = (ScheduledThreadPoolExecutor) ReflectionTestUtils.getField(instanceCheckService, "executor");
        ScheduledThreadPoolExecutor secondSyncExec = (ScheduledThreadPoolExecutor) ReflectionTestUtils.getField(instanceCheckService, "syncExecutor");
        assertNotNull(secondExec);
        assertNotNull(secondSyncExec);
        assertFalse(secondExec.isShutdown());
        assertFalse(secondSyncExec.isShutdown());

        instanceCheckService.close();
    }

    @Test
    void testCloseWithHungSyncDoesNotBlockIndefinitely() throws Exception {
        CountDownLatch lockAcquiredLatch = new CountDownLatch(1);
        CountDownLatch testFinishedLatch = new CountDownLatch(1);
        ReentrantLock lock = (ReentrantLock) ReflectionTestUtils.getField(instanceCheckService, "syncLock");
        assertNotNull(lock);

        Thread holdingThread = new Thread(() -> {
            lock.lock();
            try {
                lockAcquiredLatch.countDown();
                testFinishedLatch.await(5, TimeUnit.SECONDS);
            } catch (InterruptedException ignored) {
                Thread.currentThread().interrupt();
            } finally {
                lock.unlock();
            }
        });
        holdingThread.start();
        assertTrue(lockAcquiredLatch.await(5, TimeUnit.SECONDS));

        long start = System.currentTimeMillis();
        assertDoesNotThrow(() -> instanceCheckService.syncDB(50, TimeUnit.MILLISECONDS));
        long elapsed = System.currentTimeMillis() - start;
        assertThat(elapsed, lessThan(2000L));

        testFinishedLatch.countDown();
        holdingThread.join(5000);
    }

    @Test
    void testCopyInstanceInfoVO() {
        InstanceInfoVO original = new InstanceInfoVO();
        original.setId("test-id");
        original.setInstanceIp("127.0.0.1");
        original.setInstancePort("8080");
        original.setInstanceType("http");
        original.setInstanceInfo("{\"app\":\"test\"}");
        original.setNamespaceId("test-ns");
        original.setInstanceState(InstanceStatusEnum.ONLINE.getCode());
        original.setDateCreated(new Timestamp(System.currentTimeMillis()));
        original.setDateUpdated(new Timestamp(System.currentTimeMillis()));
        original.setLastHeartBeatTime(System.currentTimeMillis());

        InstanceInfoVO copy = ReflectionTestUtils.invokeMethod(instanceCheckService, "copyInstanceInfoVO", original);
        assertNotNull(copy);
        assertEquals(original.getId(), copy.getId());
        assertEquals(original.getInstanceIp(), copy.getInstanceIp());
        assertEquals(original.getInstancePort(), copy.getInstancePort());
        assertEquals(original.getInstanceType(), copy.getInstanceType());
        assertEquals(original.getInstanceInfo(), copy.getInstanceInfo());
        assertEquals(original.getNamespaceId(), copy.getNamespaceId());
        assertEquals(original.getInstanceState(), copy.getInstanceState());
        assertEquals(original.getDateCreated(), copy.getDateCreated());
        assertEquals(original.getDateUpdated(), copy.getDateUpdated());
        assertEquals(original.getLastHeartBeatTime(), copy.getLastHeartBeatTime());
    }

    @Test
    void testHistoryIsScopedByNamespace() {
        // Namespace A has two online instances.
        instanceCheckService.handleBeatInfo(
                buildDTO("10.0.0.1", "8080", "http", "nsA"));
        instanceCheckService.handleBeatInfo(
                buildDTO("10.0.0.2", "8080", "http", "nsA"));

        // Namespace B has three online instances.
        instanceCheckService.handleBeatInfo(
                buildDTO("10.0.0.3", "8080", "http", "nsB"));
        instanceCheckService.handleBeatInfo(
                buildDTO("10.0.0.4", "8080", "http", "nsB"));
        instanceCheckService.handleBeatInfo(
                buildDTO("10.0.0.5", "8080", "http", "nsB"));

        // Collect one history sample without waiting for the scheduler.
        ReflectionTestUtils.invokeMethod(instanceCheckService, "collectStateData");

        assertEquals(2L, lastOnlineCount("nsA"));
        assertEquals(3L, lastOnlineCount("nsB"));
        assertEquals(5L, lastOnlineCount(""));
    }

    @Test
    void testHistoryRetainsLatestTwentySamples() {
        for (int index = 1; index <= 25; index++) {
            instanceCheckService.handleBeatInfo(
                    buildDTO("10.1.0." + index, "8080", "http", "nsA"));

            ReflectionTestUtils.invokeMethod(
                    instanceCheckService, "collectStateData");
        }

        final List<Long> history = instanceCheckService
                .getInstanceDataVisual("nsA")
                .getLineData()
                .stream()
                .filter(line -> InstanceStatusEnum.getNameByCode(
                        InstanceStatusEnum.ONLINE.getCode()).equals(line.getName()))
                .findFirst()
                .orElseThrow()
                .getData();

        assertEquals(20, history.size());
        assertEquals(6L, history.get(0).longValue());
        assertEquals(25L, history.get(19).longValue());
        assertEquals(25L, lastOnlineCount(""));
    }

    @Test
    void testHistoryIsRemovedWhenNamespaceHasNoTrackedInstances() {
        instanceCheckService.handleBeatInfo(
                buildDTO("10.2.0.1", "8080", "http", "nsA"));
        instanceCheckService.handleBeatInfo(
                buildDTO("10.2.0.2", "8080", "http", "nsB"));

        ReflectionTestUtils.invokeMethod(
                instanceCheckService, "collectStateData");

        assertEquals(1L, lastOnlineCount("nsA"));
        assertEquals(1L, lastOnlineCount("nsB"));

        final Map<?, ?> instances = (Map<?, ?>) ReflectionTestUtils.getField(
                instanceCheckService, "instanceHealthBeatInfo");

        assertNotNull(instances);

        // Simulate namespace A having no tracked instances.
        instances.entrySet().removeIf(entry ->
                "nsA".equals(((InstanceInfoVO) entry.getValue()).getNamespaceId()));

        ReflectionTestUtils.invokeMethod(
                instanceCheckService, "collectStateData");

        final Map<?, ?> histories = (Map<?, ?>) ReflectionTestUtils.getField(
                instanceCheckService, "namespaceStateHistoryMap");

        assertNotNull(histories);
        assertFalse(histories.containsKey("nsA"));
        assertEquals(1L, lastOnlineCount("nsB"));
        assertEquals(1L, lastOnlineCount(""));

        // Missing namespaces return zero-filled curves without creating histories.
        for (String namespaceId : Arrays.asList("nsA", "missing")) {
            final InstanceDataVisualVO visual =
                    instanceCheckService.getInstanceDataVisual(namespaceId);

            assertTrue(visual.getPieData().isEmpty());
            assertEquals(3, visual.getLineData().size());
            visual.getLineData().forEach(line -> {
                assertEquals(20, line.getData().size());
                assertTrue(line.getData().stream().allMatch(value -> value == 0L));
            });

            assertFalse(histories.containsKey(namespaceId));
        }

        // No instances remain anywhere.
        instances.clear();

        ReflectionTestUtils.invokeMethod(
                instanceCheckService, "collectStateData");

        assertTrue(histories.isEmpty());
        assertEquals(0L, lastOnlineCount(""));
    }

    @Test
    void testHistorySeparatesStatesAcrossNamespaces() {
        final InstanceInfoVO onlineA =
                buildVO("10.3.0.1", "8080", "http", "nsA");
        final InstanceInfoVO offlineA =
                buildVO("10.3.0.2", "8080", "http", "nsA");
        final InstanceInfoVO deletedB =
                buildVO("10.3.0.3", "8080", "http", "nsB");

        onlineA.setInstanceState(InstanceStatusEnum.ONLINE.getCode());
        offlineA.setInstanceState(InstanceStatusEnum.OFFLINE.getCode());
        deletedB.setInstanceState(InstanceStatusEnum.DELETED.getCode());

        when(instanceInfoService.list()).thenReturn(
                Arrays.asList(onlineA, offlineA, deletedB));
        instanceCheckService.fetchInstanceData();

        ReflectionTestUtils.invokeMethod(
                instanceCheckService, "collectStateData");

        assertStateCount("nsA", InstanceStatusEnum.ONLINE, 1L);
        assertStateCount("nsA", InstanceStatusEnum.OFFLINE, 1L);
        assertStateCount("nsA", InstanceStatusEnum.DELETED, 0L);

        assertStateCount("nsB", InstanceStatusEnum.ONLINE, 0L);
        assertStateCount("nsB", InstanceStatusEnum.OFFLINE, 0L);
        assertStateCount("nsB", InstanceStatusEnum.DELETED, 1L);

        assertStateCount("", InstanceStatusEnum.ONLINE, 1L);
        assertStateCount("", InstanceStatusEnum.OFFLINE, 1L);
        assertStateCount("", InstanceStatusEnum.DELETED, 1L);
    }

    private void assertStateCount(final String namespaceId,
                                  final InstanceStatusEnum status,
                                  final long expected) {
        final InstanceDataVisualVO visual =
                instanceCheckService.getInstanceDataVisual(namespaceId);
        final String stateName =
                InstanceStatusEnum.getNameByCode(status.getCode());

        final List<Long> history = visual.getLineData().stream()
                .filter(line -> stateName.equals(line.getName()))
                .findFirst()
                .orElseThrow()
                .getData();

        assertEquals(expected, history.get(history.size() - 1).longValue());

        final long pieCount = visual.getPieData().stream()
                .filter(entry -> stateName.equals(entry.getName()))
                .mapToLong(InstanceDataVisualVO.Entry::getValue)
                .sum();

        assertEquals(expected, pieCount);
    }

    private long lastOnlineCount(final String namespaceId) {
        final List<Long> history = instanceCheckService
                .getInstanceDataVisual(namespaceId)
                .getLineData()
                .stream()
                .filter(line -> InstanceStatusEnum.getNameByCode(
                        InstanceStatusEnum.ONLINE.getCode()).equals(line.getName()))
                .findFirst()
                .orElseThrow()
                .getData();
        return history.get(history.size() - 1);
    }

    @Test
    void testRetentionCleanupDisabledByDefault() {
        InstanceBeatInfoDTO dto = buildDTO("5.5.5.5", "8085", "http", "nsE");
        instanceCheckService.handleBeatInfo(dto);
        InstanceInfoVO cached = instanceCheckService.getInstanceHealthBeatInfo(dto);
        cached.setInstanceState(InstanceStatusEnum.DELETED.getCode());
        cached.setLastHeartBeatTime(System.currentTimeMillis() - Duration.ofDays(30).toMillis());

        instanceCheckService.purgeExpiredInstances();

        assertNotNull(instanceCheckService.getInstanceHealthBeatInfo(dto));
        verify(instanceInfoService, never()).deleteExpired(anyLong());
    }

    @Test
    void testRetentionCleanupRemovesOnlyExpiredDeletedInstances() {
        when(instanceRetentionProperties.isEnabled()).thenReturn(true);
        when(instanceRetentionProperties.getTtl()).thenReturn(Duration.ofMinutes(10));
        InstanceBeatInfoDTO expiredDTO = buildDTO("6.6.6.6", "8086", "http", "nsF");
        InstanceBeatInfoDTO freshDeletedDTO = buildDTO("7.7.7.7", "8087", "http", "nsF");
        InstanceBeatInfoDTO onlineDTO = buildDTO("8.8.8.8", "8088", "http", "nsF");
        instanceCheckService.handleBeatInfo(expiredDTO);
        instanceCheckService.handleBeatInfo(freshDeletedDTO);
        instanceCheckService.handleBeatInfo(onlineDTO);
        InstanceInfoVO expired = instanceCheckService.getInstanceHealthBeatInfo(expiredDTO);
        expired.setInstanceState(InstanceStatusEnum.DELETED.getCode());
        expired.setLastHeartBeatTime(System.currentTimeMillis() - Duration.ofHours(1).toMillis());
        InstanceInfoVO freshDeleted = instanceCheckService.getInstanceHealthBeatInfo(freshDeletedDTO);
        freshDeleted.setInstanceState(InstanceStatusEnum.DELETED.getCode());

        instanceCheckService.purgeExpiredInstances();

        assertNull(instanceCheckService.getInstanceHealthBeatInfo(expiredDTO));
        assertNotNull(instanceCheckService.getInstanceHealthBeatInfo(freshDeletedDTO));
        assertNotNull(instanceCheckService.getInstanceHealthBeatInfo(onlineDTO));
        verify(instanceInfoService).deleteExpired(anyLong());
    }

    @Test
    void testHeartbeatRecreatesRecordEvictedByConcurrentRetentionCleanup() throws Exception {
        when(instanceRetentionProperties.isEnabled()).thenReturn(true);
        when(instanceRetentionProperties.getTtl()).thenReturn(Duration.ofMinutes(10));
        InstanceBeatInfoDTO dto = buildDTO("127.0.0.1", "8089", InstanceTypeConstants.BOOTSTRAP_INSTANCE_TYPE, "nsG");
        instanceCheckService.handleBeatInfo(dto);
        InstanceInfoVO stale = instanceCheckService.getInstanceHealthBeatInfo(dto);
        stale.setInstanceState(InstanceStatusEnum.DELETED.getCode());
        stale.setLastHeartBeatTime(System.currentTimeMillis() - Duration.ofHours(1).toMillis());

        CountDownLatch heartbeatEntered = new CountDownLatch(1);
        CountDownLatch cleanupFinished = new CountDownLatch(1);
        ConcurrentHashMap<String, InstanceInfoVO> instances = new ConcurrentHashMap<>() {
            @Override
            public boolean containsKey(final Object key) {
                boolean present = super.containsKey(key);
                awaitCleanup();
                return present;
            }

            @Override
            public InstanceInfoVO compute(final String key,
                                          final BiFunction<? super String, ? super InstanceInfoVO, ? extends InstanceInfoVO> remappingFunction) {
                awaitCleanup();
                return super.compute(key, remappingFunction);
            }

            // Pause the old two-step lookup after checking existence, or the atomic lookup before it starts.
            private void awaitCleanup() {
                heartbeatEntered.countDown();
                try {
                    assertTrue(cleanupFinished.await(5, TimeUnit.SECONDS));
                } catch (InterruptedException e) {
                    Thread.currentThread().interrupt();
                    throw new AssertionError(e);
                }
            }
        };
        instances.put(instanceCheckService.getInstanceKey(dto), stale);
        ReflectionTestUtils.setField(instanceCheckService, "instanceHealthBeatInfo", instances);

        ExecutorService worker = Executors.newSingleThreadExecutor();
        try {
            final Future<Boolean> accepted = worker.submit(() -> instanceCheckService.handleBeatInfo(dto));
            assertTrue(heartbeatEntered.await(5, TimeUnit.SECONDS));
            instanceCheckService.purgeExpiredInstances();
            assertNull(instanceCheckService.getInstanceHealthBeatInfo(dto));
            cleanupFinished.countDown();
            assertTrue(accepted.get(5, TimeUnit.SECONDS));
            InstanceInfoVO renewed = instanceCheckService.getInstanceHealthBeatInfo(dto);
            assertNotNull(renewed);
            assertEquals(InstanceStatusEnum.ONLINE.getCode(), renewed.getInstanceState());
            assertTrue(renewed.getLastHeartBeatTime() > stale.getLastHeartBeatTime());
        } finally {
            cleanupFinished.countDown();
            worker.shutdownNow();
        }
    }

    @Test
    void testInFlightRenewalWinsAgainstConcurrentCleanup() throws Exception {
        when(instanceRetentionProperties.isEnabled()).thenReturn(true);
        when(instanceRetentionProperties.getTtl()).thenReturn(Duration.ofMinutes(10));
        final Clock clock = mock(Clock.class);
        final long now = System.currentTimeMillis();
        when(clock.millis()).thenReturn(now);
        final InstanceCheckService service = new InstanceCheckService(instanceInfoService, registrationFencingGuard, instanceRetentionProperties, clock);
        final InstanceBeatInfoDTO dto = buildDTO("127.0.0.1", "8089", InstanceTypeConstants.BOOTSTRAP_INSTANCE_TYPE, "nsG");
        service.handleBeatInfo(dto);
        final String key = service.getInstanceKey(dto);
        final InstanceInfoVO existing = service.getInstanceHealthBeatInfo(dto);
        existing.setInstanceState(InstanceStatusEnum.DELETED.getCode());
        existing.setLastHeartBeatTime(now - Duration.ofHours(1).toMillis());
        final CountDownLatch inUpdate = new CountDownLatch(1);
        final CountDownLatch inPurge = new CountDownLatch(1);
        final CountDownLatch finishUpdate = new CountDownLatch(1);
        final ConcurrentHashMap<String, InstanceInfoVO> instances = new ConcurrentHashMap<>() {
            @Override
            public InstanceInfoVO computeIfPresent(final String name,
                    final BiFunction<? super String, ? super InstanceInfoVO, ? extends InstanceInfoVO> remapping) {
                inPurge.countDown();
                return super.computeIfPresent(name, remapping);
            }
        };
        instances.put(key, existing);
        ReflectionTestUtils.setField(service, "instanceHealthBeatInfo", instances);
        when(clock.millis()).thenAnswer(ignored -> {
            inUpdate.countDown();
            assertTrue(finishUpdate.await(5, TimeUnit.SECONDS));
            return now;
        });
        final ExecutorService workers = Executors.newFixedThreadPool(2);
        try {
            final Future<Boolean> heartbeat = workers.submit(() -> service.handleBeatInfo(dto));
            assertTrue(inUpdate.await(5, TimeUnit.SECONDS));
            final Future<?> purge = workers.submit(service::purgeExpiredInstances);
            assertTrue(inPurge.await(5, TimeUnit.SECONDS));
            finishUpdate.countDown();
            assertTrue(heartbeat.get(5, TimeUnit.SECONDS));
            purge.get(5, TimeUnit.SECONDS);
            assertSame(existing, service.getInstanceHealthBeatInfo(dto));
            assertEquals(now, existing.getLastHeartBeatTime());
            assertEquals(InstanceStatusEnum.DELETED.getCode(), existing.getInstanceState());
            ReflectionTestUtils.invokeMethod(service, "doCheck");
            assertEquals(InstanceStatusEnum.ONLINE.getCode(), existing.getInstanceState());
        } finally {
            finishUpdate.countDown();
            workers.shutdownNow();
        }
    }

    @Test
    void testRetentionCleanupKeepsRenewedIdentity() {
        when(instanceRetentionProperties.isEnabled()).thenReturn(true);
        when(instanceRetentionProperties.getTtl()).thenReturn(Duration.ofMinutes(10));
        InstanceBeatInfoDTO dto = buildDTO("9.9.9.9", "8089", "http", "nsG");
        instanceCheckService.handleBeatInfo(dto);
        InstanceInfoVO cached = instanceCheckService.getInstanceHealthBeatInfo(dto);
        cached.setInstanceState(InstanceStatusEnum.DELETED.getCode());
        cached.setLastHeartBeatTime(System.currentTimeMillis() - Duration.ofHours(1).toMillis());

        // the instance heartbeats again before the cleanup cycle runs, so its cached record is kept
        instanceCheckService.handleBeatInfo(dto);
        instanceCheckService.purgeExpiredInstances();

        assertNotNull(instanceCheckService.getInstanceHealthBeatInfo(dto));
    }

    @Test
    void testRetentionCleanupRemovesLegacyRowsWithoutHeartbeat() {
        when(instanceRetentionProperties.isEnabled()).thenReturn(true);
        when(instanceRetentionProperties.getTtl()).thenReturn(Duration.ofDays(7));
        InstanceInfoVO legacy = buildVO("11.0.0.1", "8090", "http", "nsH");
        legacy.setInstanceState(InstanceStatusEnum.DELETED.getCode());
        legacy.setLastHeartBeatTime(0L);
        when(instanceInfoService.list()).thenReturn(Collections.singletonList(legacy));
        instanceCheckService.fetchInstanceData();

        instanceCheckService.purgeExpiredInstances();

        assertNull(instanceCheckService.getInstanceHealthBeatInfo("11.0.0.1:8090@http#nsH"));
        verify(instanceInfoService).deleteExpired(anyLong());
    }

    @Test
    void testDatabaseSweepIsThrottledToConfiguredInterval() {
        when(instanceRetentionProperties.isEnabled()).thenReturn(true);
        when(instanceRetentionProperties.getTtl()).thenReturn(Duration.ofDays(7));

        instanceCheckService.purgeExpiredInstances();
        instanceCheckService.purgeExpiredInstances();
        verify(instanceInfoService, times(1)).deleteExpired(anyLong());

        // the database sweep runs again only after the cleanup interval has elapsed
        ReflectionTestUtils.setField(instanceCheckService, "lastDbCleanupTime",
                System.currentTimeMillis() - Duration.ofHours(2).toMillis());
        instanceCheckService.purgeExpiredInstances();
        verify(instanceInfoService, times(2)).deleteExpired(anyLong());
    }

    @Test
    void testBootIdValidationStaleFilterAndProcessRestart() {
        InstanceBeatInfoDTO initial = buildDTO("127.0.0.1", "8080", "http", "ns");
        initial.setBootId("boot-1");
        initial.setObservationTime(1000L);
        initial.setReadinessStatus(ReadinessStatusEnum.READY.getName());
        initial.setReasonCode("HEALTHY");

        assertTrue(instanceCheckService.handleBeatInfo(initial));
        InstanceInfoVO actual = instanceCheckService.getInstanceHealthBeatInfo(initial);
        assertNotNull(actual);
        assertEquals("boot-1", actual.getBootId());
        assertEquals(1000L, actual.getObservationTime());
        assertEquals(ReadinessStatusEnum.READY.getName(), actual.getReadinessStatus());
        assertEquals("HEALTHY", actual.getReasonCode());

        // Out-of-order heartbeat for the same bootId with older observationTime still refreshes liveness
        // and returns true, while keeping the newer readiness/observationTime payload.
        InstanceBeatInfoDTO outOfOrder = buildDTO("127.0.0.1", "8080", "http", "ns");
        outOfOrder.setBootId("boot-1");
        outOfOrder.setObservationTime(800L);
        outOfOrder.setReadinessStatus(ReadinessStatusEnum.READINESS_FAILED.getName());
        outOfOrder.setReasonCode("STALE_FAILURE");
        assertTrue(instanceCheckService.handleBeatInfo(outOfOrder));
        actual = instanceCheckService.getInstanceHealthBeatInfo(initial);
        assertEquals("boot-1", actual.getBootId());
        assertEquals(1000L, actual.getObservationTime());
        assertEquals(ReadinessStatusEnum.READY.getName(), actual.getReadinessStatus());
        assertEquals("HEALTHY", actual.getReasonCode());

        // Process restart with new bootId and older observationTime (clock skew) must be accepted
        InstanceBeatInfoDTO clockSkewRestart = buildDTO("127.0.0.1", "8080", "http", "ns");
        clockSkewRestart.setBootId("boot-2");
        clockSkewRestart.setObservationTime(500L);
        clockSkewRestart.setReadinessStatus(ReadinessStatusEnum.INITIALIZING.getName());
        clockSkewRestart.setReasonCode("RESTART_CLOCK_SKEW");
        assertTrue(instanceCheckService.handleBeatInfo(clockSkewRestart));

        actual = instanceCheckService.getInstanceHealthBeatInfo(initial);
        assertEquals("boot-2", actual.getBootId());
        assertEquals(500L, actual.getObservationTime());
        assertEquals(ReadinessStatusEnum.INITIALIZING.getName(), actual.getReadinessStatus());
        assertEquals("RESTART_CLOCK_SKEW", actual.getReasonCode());

        // Process restart with new bootId and newer observationTime must be accepted
        InstanceBeatInfoDTO restart = buildDTO("127.0.0.1", "8080", "http", "ns");
        restart.setBootId("boot-3");
        restart.setObservationTime(2000L);
        restart.setReadinessStatus(ReadinessStatusEnum.READY.getName());
        restart.setReasonCode("RESTART_READY");
        assertTrue(instanceCheckService.handleBeatInfo(restart));

        actual = instanceCheckService.getInstanceHealthBeatInfo(initial);
        assertEquals("boot-3", actual.getBootId());
        assertEquals(2000L, actual.getObservationTime());
        assertEquals(ReadinessStatusEnum.READY.getName(), actual.getReadinessStatus());
        assertEquals("RESTART_READY", actual.getReasonCode());
    }

    @Test
    void testDelayedHeartbeatFromRetiredBootSessionIsIgnored() {
        InstanceBeatInfoDTO firstBoot = buildDTO("127.0.0.1", "8080", "http", "ns");
        firstBoot.setBootId("boot-a");
        firstBoot.setObservationTime(1000L);
        firstBoot.setReadinessStatus(ReadinessStatusEnum.READY.getName());
        firstBoot.setReasonCode("FIRST_READY");
        assertTrue(instanceCheckService.handleBeatInfo(firstBoot));

        // A new process replaces A; A becomes a retired boot session.
        InstanceBeatInfoDTO secondBoot = buildDTO("127.0.0.1", "8080", "http", "ns");
        secondBoot.setBootId("boot-b");
        secondBoot.setObservationTime(2000L);
        secondBoot.setReadinessStatus(ReadinessStatusEnum.INITIALIZING.getName());
        secondBoot.setReasonCode("SECOND_INITIALIZING");
        assertTrue(instanceCheckService.handleBeatInfo(secondBoot));

        // A delayed heartbeat from the retired session must not resurrect it.
        InstanceBeatInfoDTO delayedFirstBoot = buildDTO("127.0.0.1", "8080", "http", "ns");
        delayedFirstBoot.setBootId("boot-a");
        delayedFirstBoot.setObservationTime(1500L);
        delayedFirstBoot.setReadinessStatus(ReadinessStatusEnum.READY.getName());
        delayedFirstBoot.setReasonCode("DELAYED_READY");
        instanceCheckService.handleBeatInfo(delayedFirstBoot);

        InstanceInfoVO actual = instanceCheckService.getInstanceHealthBeatInfo(firstBoot);
        assertNotNull(actual);
        assertEquals("boot-b", actual.getBootId());
        assertEquals(2000L, actual.getObservationTime());
        assertEquals(ReadinessStatusEnum.INITIALIZING.getName(), actual.getReadinessStatus());
        assertEquals("SECOND_INITIALIZING", actual.getReasonCode());

        // A genuinely new boot is still accepted even with an older clock value.
        InstanceBeatInfoDTO thirdBoot = buildDTO("127.0.0.1", "8080", "http", "ns");
        thirdBoot.setBootId("boot-c");
        thirdBoot.setObservationTime(500L);
        thirdBoot.setReadinessStatus(ReadinessStatusEnum.READY.getName());
        thirdBoot.setReasonCode("THIRD_READY");
        assertTrue(instanceCheckService.handleBeatInfo(thirdBoot));

        actual = instanceCheckService.getInstanceHealthBeatInfo(firstBoot);
        assertEquals("boot-c", actual.getBootId());
        assertEquals(500L, actual.getObservationTime());
        assertEquals(ReadinessStatusEnum.READY.getName(), actual.getReadinessStatus());

        // The immediately replaced boot is retired as well and cannot take over again.
        instanceCheckService.handleBeatInfo(secondBoot);
        actual = instanceCheckService.getInstanceHealthBeatInfo(firstBoot);
        assertEquals("boot-c", actual.getBootId());
        assertEquals(500L, actual.getObservationTime());
        assertEquals(ReadinessStatusEnum.READY.getName(), actual.getReadinessStatus());
    }

    @Test
    void testHeartbeatOfRetiredSessionDoesNotKeepActiveOneOnline() {
        Clock clock = mock(Clock.class);
        InstanceCheckService service = new InstanceCheckService(instanceInfoService, registrationFencingGuard, instanceRetentionProperties, clock);
        when(clock.millis()).thenReturn(1_000L);
        service.handleBeatInfo(beat("boot-a", 1_000L, "{\"from\":\"a\"}"));
        when(clock.millis()).thenReturn(2_000L);
        service.handleBeatInfo(beat("boot-b", 2_000L, "{\"from\":\"b\"}"));
        // boot-b dies here; a delayed heartbeat of boot-a arrives 13 s later
        when(clock.millis()).thenReturn(15_000L);
        service.handleBeatInfo(beat("boot-a", 1_500L, "{\"from\":\"a\"}"));
        when(clock.millis()).thenReturn(25_000L);
        ReflectionTestUtils.invokeMethod(service, "doCheck");

        InstanceInfoVO actual = service.getInstanceHealthBeatInfo(beat("boot-b", 0L, ""));
        assertEquals("boot-b OFFLINE {\"from\":\"b\"}",
                actual.getBootId() + " " + InstanceStatusEnum.getNameByCode(actual.getInstanceState()).toUpperCase() + " " + actual.getInstanceInfo());
    }

    @Test
    void testRunningSessionBecomesActiveAgainAfterLateHeartbeatOfOlderOne() {
        Clock clock = mock(Clock.class);
        InstanceCheckService service = new InstanceCheckService(instanceInfoService, registrationFencingGuard, instanceRetentionProperties, clock);
        // Admin has just restarted: it sees the running boot-b first, then a late heartbeat of boot-a
        when(clock.millis()).thenReturn(10_000L);
        service.handleBeatInfo(beat("boot-b", 10_000L, "{\"from\":\"b\"}"));
        when(clock.millis()).thenReturn(11_000L);
        service.handleBeatInfo(beat("boot-a", 1_000L, "{\"from\":\"a\"}"));
        // only boot-b is running, for the next five minutes
        for (long time = 15_000L; time <= 310_000L; time += 5_000L) {
            when(clock.millis()).thenReturn(time);
            service.handleBeatInfo(beat("boot-b", time, "{\"from\":\"b\"}"));
            ReflectionTestUtils.invokeMethod(service, "doCheck");
        }

        InstanceInfoVO actual = service.getInstanceHealthBeatInfo(beat("boot-b", 0L, ""));
        assertEquals("boot-b ONLINE 310000",
                actual.getBootId() + " " + InstanceStatusEnum.getNameByCode(actual.getInstanceState()).toUpperCase() + " " + actual.getObservationTime());
    }

    private InstanceBeatInfoDTO beat(final String bootId, final long observationTime, final String info) {
        InstanceBeatInfoDTO dto = buildDTO("127.0.0.1", "8080", "http", "ns");
        dto.setBootId(bootId);
        dto.setObservationTime(observationTime);
        dto.setReadinessStatus(ReadinessStatusEnum.READY.getName());
        dto.setInstanceInfo(info);
        return dto;
    }

    @Test
    void testReadinessSeparatedFromLiveness() {
        InstanceBeatInfoDTO dto = buildDTO("127.0.0.1", "8080", "http", "ns");
        dto.setBootId("boot-readiness-test");
        dto.setObservationTime(1000L);
        dto.setReadinessStatus(ReadinessStatusEnum.READINESS_FAILED.getName());
        dto.setReasonCode("DEPENDENCY_DOWN");

        assertTrue(instanceCheckService.handleBeatInfo(dto));
        InstanceInfoVO actual = instanceCheckService.getInstanceHealthBeatInfo(dto);
        assertNotNull(actual);
        // Transport liveness must strictly reflect heartbeat presence (ONLINE)
        assertEquals(InstanceStatusEnum.ONLINE.getCode(), actual.getInstanceState());
        // Readiness must expose true readiness failure
        assertEquals(ReadinessStatusEnum.READINESS_FAILED.getName(), actual.getReadinessStatus());
        assertEquals("DEPENDENCY_DOWN", actual.getReasonCode());
        assertNotNull(actual.getLastObservationAge());
    }

    @Test
    void testLegacyClientHeartbeatFallback() {
        // Legacy client without bootId, readinessStatus, observationTime
        InstanceBeatInfoDTO legacy = buildDTO("127.0.0.1", "8080", "http", "ns");
        legacy.setBootId(null);
        legacy.setReadinessStatus(null);
        legacy.setObservationTime(null);

        assertTrue(instanceCheckService.handleBeatInfo(legacy));
        InstanceInfoVO actual = instanceCheckService.getInstanceHealthBeatInfo(legacy);
        assertNotNull(actual);
        assertEquals(InstanceStatusEnum.ONLINE.getCode(), actual.getInstanceState());
        assertEquals(ReadinessStatusEnum.UNKNOWN.getName(), actual.getReadinessStatus());
        assertNull(actual.getObservationTime());
        assertNull(actual.getLastObservationAge());
    }

    @Test
    void testReadinessStateIsolatedByNamespace() {
        InstanceBeatInfoDTO ns1Beat = buildDTO("127.0.0.1", "8080", "http", "ns-1");
        ns1Beat.setBootId("boot-ns1");
        ns1Beat.setObservationTime(1000L);
        ns1Beat.setReadinessStatus(ReadinessStatusEnum.READY.getName());
        ns1Beat.setReasonCode("NS1_READY");

        InstanceBeatInfoDTO ns2Beat = buildDTO("127.0.0.1", "8080", "http", "ns-2");
        ns2Beat.setBootId("boot-ns2");
        ns2Beat.setObservationTime(2000L);
        ns2Beat.setReadinessStatus(ReadinessStatusEnum.READINESS_FAILED.getName());
        ns2Beat.setReasonCode("NS2_FAILED");

        assertTrue(instanceCheckService.handleBeatInfo(ns1Beat));
        assertTrue(instanceCheckService.handleBeatInfo(ns2Beat));

        InstanceInfoVO ns1Actual = instanceCheckService.getInstanceHealthBeatInfo(ns1Beat);
        InstanceInfoVO ns2Actual = instanceCheckService.getInstanceHealthBeatInfo(ns2Beat);
        assertNotNull(ns1Actual);
        assertNotNull(ns2Actual);

        assertEquals("boot-ns1", ns1Actual.getBootId());
        assertEquals(ReadinessStatusEnum.READY.getName(), ns1Actual.getReadinessStatus());
        assertEquals("NS1_READY", ns1Actual.getReasonCode());
        assertEquals(1000L, ns1Actual.getObservationTime());

        assertEquals("boot-ns2", ns2Actual.getBootId());
        assertEquals(ReadinessStatusEnum.READINESS_FAILED.getName(), ns2Actual.getReadinessStatus());
        assertEquals("NS2_FAILED", ns2Actual.getReasonCode());
        assertEquals(2000L, ns2Actual.getObservationTime());
    }

    @Test
    void testBackwardClockStepRefreshesLivenessButKeepsNewerReadiness() {
        Clock clock = mock(Clock.class);
        when(clock.millis()).thenReturn(1000L, 2000L);

        InstanceBeatInfoDTO initial = buildDTO("127.0.0.1", "8080", "http", "ns");
        initial.setBootId("boot-1");
        initial.setObservationTime(1000L);
        initial.setReadinessStatus(ReadinessStatusEnum.READY.getName());
        initial.setReasonCode("HEALTHY");
        final InstanceCheckService controlledService = new InstanceCheckService(
                instanceInfoService, registrationFencingGuard, instanceRetentionProperties, clock);
        assertTrue(controlledService.handleBeatInfo(initial));

        InstanceBeatInfoDTO backward = buildDTO("127.0.0.1", "8080", "http", "ns");
        backward.setBootId("boot-1");
        backward.setObservationTime(800L);
        backward.setReadinessStatus(ReadinessStatusEnum.READINESS_FAILED.getName());
        backward.setReasonCode("CLOCK_SKEW");
        assertTrue(controlledService.handleBeatInfo(backward));

        InstanceInfoVO actual = controlledService.getInstanceHealthBeatInfo(initial);
        assertNotNull(actual);
        assertEquals(2000L, actual.getLastHeartBeatTime());
        ReflectionTestUtils.invokeMethod(controlledService, "doCheck");
        assertEquals(InstanceStatusEnum.ONLINE.getCode(), actual.getInstanceState());
        assertEquals(1000L, actual.getObservationTime());
        assertEquals(ReadinessStatusEnum.READY.getName(), actual.getReadinessStatus());
        assertEquals("HEALTHY", actual.getReasonCode());
    }

    private InstanceInfoVO buildVO(final String ip, final String port, final String type, final String ns) {
        InstanceInfoVO v = new InstanceInfoVO();
        v.setInstanceIp(ip);
        v.setInstancePort(port);
        v.setInstanceType(type);
        v.setInstanceInfo("info");
        v.setNamespaceId(ns);
        v.setInstanceState(1);
        v.setLastHeartBeatTime(System.currentTimeMillis());
        v.setDateCreated(new Timestamp(System.currentTimeMillis()));
        v.setDateUpdated(new Timestamp(System.currentTimeMillis()));
        return v;
    }

    private InstanceBeatInfoDTO buildDTO(final String ip, final String port, final String type, final String ns) {
        InstanceBeatInfoDTO dto = new InstanceBeatInfoDTO();
        dto.setInstanceIp(ip);
        dto.setInstancePort(port);
        dto.setInstanceType(type);
        dto.setInstanceInfo("info");
        dto.setNamespaceId(ns);
        return dto;
    }
}
