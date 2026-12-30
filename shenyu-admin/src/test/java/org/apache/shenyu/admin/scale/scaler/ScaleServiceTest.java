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

package org.apache.shenyu.admin.scale.scaler;

import org.apache.shenyu.admin.model.entity.ScalePolicyDO;
import org.apache.shenyu.admin.model.entity.ScaleRuleDO;
import org.apache.shenyu.admin.scale.collector.PrometheusMetricsProvider;
import org.apache.shenyu.admin.scale.collector.provider.MetricData;
import org.apache.shenyu.admin.scale.config.PrometheusProperties;
import org.apache.shenyu.admin.scale.config.ScaleControllerMode;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery;
import org.apache.shenyu.admin.scale.monitor.RuleSourceFreshnessGuard;
import org.apache.shenyu.admin.scale.monitor.observer.ScaleObserver;
import org.apache.shenyu.admin.scale.monitor.subject.MetricsMonitor;
import org.apache.shenyu.admin.scale.monitor.subject.cache.ScaleRuleCache;
import org.apache.shenyu.admin.scale.scaler.cache.ScalePolicyCache;
import org.apache.shenyu.admin.scale.scaler.dynamic.ScaleAction;
import org.apache.shenyu.admin.scale.scaler.dynamic.ScaleRuleEvaluator;
import org.apache.shenyu.admin.scale.scaler.dynamic.TaskSchedulerManager;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.mockito.InOrder;

import java.time.Clock;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Date;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.BooleanSupplier;
import java.util.function.Predicate;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.verifyNoMoreInteractions;
import static org.mockito.Mockito.when;

/**
 * Tests for scaling policy transitions, controller ownership fencing, and monitoring task cancellation.
 */
public final class ScaleServiceTest {

    private TaskSchedulerManager schedulerManager;

    private KubernetesScaler kubernetesScaler;

    private ScalePolicyCache policyCache;

    private Clock clock;

    private ScaleService service;

    private Instant now;

    @BeforeEach
    public void setUp() {
        schedulerManager = mock(TaskSchedulerManager.class);
        kubernetesScaler = mock(KubernetesScaler.class);
        policyCache = new ScalePolicyCache();
        clock = mock(Clock.class);
        now = Instant.parse("2026-01-15T12:00:00Z");
        when(clock.instant()).thenAnswer(invocation -> now);
        when(kubernetesScaler.scaleByNum(anyInt())).thenReturn(true);

        final ScaleProperties properties = new ScaleProperties();
        properties.setEnabled(true);
        properties.setMonitorInterval(1000L);

        service = new ScaleService(
                mock(MetricsMonitor.class), schedulerManager,
                policyCache, properties, kubernetesScaler, clock);
        service.start();
        clearInvocations(schedulerManager, kubernetesScaler);
    }

    @Test
    public void testInactiveExecuteScalingDoesNothing() {
        service.stop();
        clearInvocations(schedulerManager, kubernetesScaler);

        service.executeScaling();

        verifyNoInteractions(schedulerManager, kubernetesScaler);
    }

    @Test
    public void testStartActivatesAndReconciles() {
        service.stop();
        final ScalePolicyDO fixedPolicy = policy("1", 1, 1);
        fixedPolicy.setNum(3);
        policyCache.initialize(List.of(fixedPolicy));
        clearInvocations(schedulerManager, kubernetesScaler);

        service.start();

        verify(kubernetesScaler).scaleByNum(3);
    }

    @Test
    public void testStopCancelsAllTasksAndIsIdempotent() {
        service.stop();
        service.stop();

        verify(schedulerManager, times(2)).cancelMonitorTask("DynamicScalingTask");
        verifyWindowTaskCancellations(2);
        verifyNoMoreInteractions(schedulerManager);

        service.executeScaling();
        verifyNoMoreInteractions(schedulerManager);
        verifyNoInteractions(kubernetesScaler);
    }

    @Test
    public void testDisableLastPolicyStopsDynamicMonitoring() {
        policyCache.initialize(List.of(policy("3", 1, 1)));

        service.executeScaling();

        policyCache.updatePolicy(policy("3", 0, 1));
        service.executeScaling();
        service.executeScaling();

        verify(schedulerManager).registerMonitorTask(
                eq("DynamicScalingTask"), any(Runnable.class), eq(1000L));
        verify(schedulerManager, times(2)).cancelMonitorTask("DynamicScalingTask");
        verifyWindowTaskCancellations(3);
        verifyNoMoreInteractions(schedulerManager);

        verifyNoInteractions(kubernetesScaler);
    }

    @Test
    public void testEmptyPoliciesCancelDynamicMonitoring() {
        service.executeScaling();

        verify(schedulerManager).cancelMonitorTask("DynamicScalingTask");
        verifyWindowTaskCancellations(1);
        verifyNoMoreInteractions(schedulerManager);
        verifyNoInteractions(kubernetesScaler);
    }

    @Test
    public void testActiveDynamicPolicyRegistersMonitoring() {
        policyCache.initialize(List.of(
                policy("1", 0, 0),
                policy("3", 1, 1)));

        service.executeScaling();

        verify(schedulerManager).registerMonitorTask(
                eq("DynamicScalingTask"), any(Runnable.class), eq(1000L));
        verifyWindowTaskCancellations(1);
        verifyNoMoreInteractions(schedulerManager);
        verifyNoInteractions(kubernetesScaler);
    }

    @Test
    public void testSwitchToFixedPolicyCancelsDynamicMonitoring() {
        policyCache.initialize(List.of(policy("3", 1, 1)));
        service.executeScaling();

        final ScalePolicyDO fixedPolicy = policy("1", 1, 0);
        fixedPolicy.setNum(2);
        policyCache.updatePolicy(fixedPolicy);
        service.executeScaling();

        final InOrder order = inOrder(schedulerManager, kubernetesScaler);
        order.verify(schedulerManager).registerMonitorTask(
                eq("DynamicScalingTask"), any(Runnable.class), eq(1000L));
        order.verify(schedulerManager).cancelMonitorTask("DynamicScalingTask");
        order.verify(kubernetesScaler).scaleByNum(2);
        verifyWindowTaskCancellations(2);
    }

    @Test
    public void testFutureWindowSchedulesActivation() {
        final Instant begin = now.plusSeconds(60);
        policyCache.initialize(List.of(windowPolicy(3, begin, begin.plusSeconds(60))));

        service.executeScaling();

        verify(kubernetesScaler, never()).scaleByNum(anyInt());
        verify(schedulerManager).registerOnceTask(
                eq("ScaleWindowActivation"), any(Runnable.class), eq(begin));
    }

    @Test
    public void testActiveWindowAppliesTargetAndSchedulesDeactivation() {
        final Instant end = now.plusSeconds(60);
        policyCache.initialize(List.of(windowPolicy(3, now.minusSeconds(60), end)));

        service.executeScaling();

        verify(kubernetesScaler).scaleByNum(3);
        verify(schedulerManager).registerOnceTask(
                eq("ScaleWindowDeactivation"), any(Runnable.class), eq(end));
    }

    @Test
    public void testRepeatedReconciliationDoesNotReapplyTarget() {
        final ScalePolicyDO fixedPolicy = policy("1", 1, 1);
        fixedPolicy.setNum(3);
        policyCache.initialize(List.of(fixedPolicy));

        service.executeScaling();
        service.executeScaling();

        verify(kubernetesScaler).scaleByNum(3);
    }

    @Test
    public void testNewWindowReappliesTargetAfterPeriodWithNoActivePolicy() {
        final Instant firstEnd = now.plusSeconds(60);
        policyCache.initialize(List.of(windowPolicy(5, now.minusSeconds(60), firstEnd)));

        service.executeScaling();
        verify(kubernetesScaler).scaleByNum(5);

        now = firstEnd.plusSeconds(1);
        service.executeScaling();
        verify(kubernetesScaler).scaleByNum(5);

        policyCache.updatePolicy(windowPolicy(5, now.minusSeconds(1), now.plusSeconds(60)));
        service.executeScaling();

        verify(kubernetesScaler, times(2)).scaleByNum(5);
    }

    @Test
    public void testExpiredWindowFallsBackToFixedPolicy() {
        final ScalePolicyDO windowPolicy = windowPolicy(5, now.minusSeconds(120), now.minusSeconds(60));
        windowPolicy.setSort(2);
        final ScalePolicyDO fixedPolicy = policy("1", 1, 3);
        fixedPolicy.setNum(2);
        policyCache.initialize(List.of(windowPolicy, fixedPolicy));

        service.executeScaling();

        verify(kubernetesScaler).scaleByNum(2);
        verify(schedulerManager, never()).registerOnceTask(any(), any(), any());
    }

    @Test
    public void testUnboundedWindowAppliesTarget() {
        final ScalePolicyDO windowPolicy = policy("2", 1, 2);
        windowPolicy.setNum(4);
        policyCache.initialize(List.of(windowPolicy));

        service.executeScaling();

        verify(kubernetesScaler).scaleByNum(4);
        verify(schedulerManager, never()).registerOnceTask(any(), any(), any());
    }

    @Test
    public void testActivationCallbackAppliesTargetAtWindowStart() {
        final Instant begin = now.plusSeconds(60);
        policyCache.initialize(List.of(windowPolicy(3, begin, begin.plusSeconds(60))));
        final ArgumentCaptor<Runnable> callback = ArgumentCaptor.forClass(Runnable.class);

        service.executeScaling();
        verify(schedulerManager).registerOnceTask(eq("ScaleWindowActivation"), callback.capture(), eq(begin));

        now = begin;
        callback.getValue().run();

        verify(kubernetesScaler).scaleByNum(3);
    }

    @Test
    public void testNonAdminControllerModeSkipsSchedulingAndScaling() {
        final ScaleProperties externalProps = new ScaleProperties();
        externalProps.setEnabled(true);
        externalProps.setController(ScaleControllerMode.EXTERNAL);
        externalProps.setMonitorInterval(1000L);
        final MetricsMonitor monitor = mock(MetricsMonitor.class);
        final ScaleService externalService = new ScaleService(
                monitor, schedulerManager, policyCache, externalProps, kubernetesScaler, clock);

        policyCache.initialize(List.of(
                windowPolicy(3, now.plusSeconds(60), now.plusSeconds(120)),
                policy("3", 1, 3)));
        clearInvocations(schedulerManager, kubernetesScaler, monitor);

        externalService.start();

        verify(schedulerManager, never()).registerMonitorTask(any(), any(), anyLong());
        verify(schedulerManager, never()).registerOnceTask(any(), any(), any());
        verifyNoInteractions(kubernetesScaler, monitor);

        final ScaleProperties disabledProps = new ScaleProperties();
        disabledProps.setMonitorInterval(1000L);
        final ScaleService disabledService = new ScaleService(
                monitor, schedulerManager, policyCache, disabledProps, kubernetesScaler, clock);
        clearInvocations(schedulerManager, kubernetesScaler, monitor);

        disabledService.start();

        verify(schedulerManager, never()).registerMonitorTask(any(), any(), anyLong());
        verify(schedulerManager, never()).registerOnceTask(any(), any(), any());
        verifyNoInteractions(kubernetesScaler, monitor);
    }

    @Test
    public void testInFlightDynamicTickIsFencedOutOnPolicySwitch() throws Exception {
        final ScaleProperties props = new ScaleProperties();
        props.setEnabled(true);
        props.setController(ScaleControllerMode.ADMIN);
        props.setMonitorInterval(1000L);
        props.setMaxReplicas(20);
        final MetricsMonitor monitor = mock(MetricsMonitor.class);
        final ScaleService fencedService = new ScaleService(
                monitor, schedulerManager, policyCache, props, kubernetesScaler, clock);
        fencedService.start();
        clearInvocations(schedulerManager, kubernetesScaler, monitor);

        policyCache.initialize(List.of(policy("3", 1, 1)));
        ArgumentCaptor<Runnable> dynamicTickCaptor = ArgumentCaptor.forClass(Runnable.class);
        fencedService.executeScaling();
        verify(schedulerManager).registerMonitorTask(eq("DynamicScalingTask"), dynamicTickCaptor.capture(), eq(1000L));

        CountDownLatch tickInProgress = new CountDownLatch(1);
        CountDownLatch allowWriteAttempt = new CountDownLatch(1);
        AtomicBoolean writeExecuted = new AtomicBoolean(false);
        AtomicReference<Boolean> gateResult = new AtomicReference<>();

        doAnswer(inv -> {
            final Runnable evaluationTask = inv.getArgument(1);
            evaluationTask.run();
            tickInProgress.countDown();
            assertTrue(allowWriteAttempt.await(5, TimeUnit.SECONDS));
            final Predicate<BooleanSupplier> gate = inv.getArgument(0);
            gateResult.set(gate.test(() -> {
                writeExecuted.set(true);
                return true;
            }));
            return null;
        }).when(kubernetesScaler).runWithWriteGate(any(), any());

        Thread tickThread = new Thread(dynamicTickCaptor.getValue());
        tickThread.start();
        assertTrue(tickInProgress.await(5, TimeUnit.SECONDS));

        // Switch from dynamic policy 3 to fixed policy 1 while the old dynamic tick is in flight
        ScalePolicyDO fixed = policy("1", 1, 0);
        fixed.setNum(5);
        policyCache.updatePolicy(fixed);
        fencedService.executeScaling();

        allowWriteAttempt.countDown();
        tickThread.join(5000L);

        assertFalse(writeExecuted.get());
        assertFalse(gateResult.get());
        verify(monitor).monitorMetrics();
        verify(kubernetesScaler).scaleByNum(5);
    }

    @Test
    public void testInFlightDynamicTickIsFencedOutOnStop() throws Exception {
        policyCache.initialize(List.of(policy("3", 1, 1)));
        ArgumentCaptor<Runnable> dynamicTickCaptor = ArgumentCaptor.forClass(Runnable.class);
        service.executeScaling();
        verify(schedulerManager).registerMonitorTask(eq("DynamicScalingTask"), dynamicTickCaptor.capture(), eq(1000L));
        CountDownLatch stopTickStarted = new CountDownLatch(1);
        CountDownLatch allowStopTickWrite = new CountDownLatch(1);
        AtomicBoolean writeAfterStop = new AtomicBoolean(false);
        AtomicReference<Boolean> stopGateResult = new AtomicReference<>();
        doAnswer(inv -> {
            stopTickStarted.countDown();
            assertTrue(allowStopTickWrite.await(5, TimeUnit.SECONDS));
            final Predicate<BooleanSupplier> gate = inv.getArgument(0);
            stopGateResult.set(gate.test(() -> {
                writeAfterStop.set(true);
                return true;
            }));
            return null;
        }).when(kubernetesScaler).runWithWriteGate(any(), any());
        Thread stopTickThread = new Thread(dynamicTickCaptor.getValue());
        stopTickThread.start();
        assertTrue(stopTickStarted.await(5, TimeUnit.SECONDS));
        service.stop();
        allowStopTickWrite.countDown();
        stopTickThread.join(5000L);
        assertFalse(writeAfterStop.get());
        assertFalse(stopGateResult.get());
    }

    @Test
    public void testDisablingLastDynamicPolicyWaitsForInFlightKubernetesWrite() throws Exception {
        final ScaleProperties props = new ScaleProperties();
        props.setEnabled(true);
        props.setController(ScaleControllerMode.ADMIN);
        props.setMonitorInterval(1000L);
        final MetricsMonitor monitor = mock(MetricsMonitor.class);
        final ScaleService barrierService = new ScaleService(
                monitor, schedulerManager, policyCache, props, kubernetesScaler, clock);
        barrierService.start();
        clearInvocations(schedulerManager, kubernetesScaler, monitor);

        final ScalePolicyDO dynamicPolicy = policy("3", 1, 1);
        policyCache.initialize(List.of(dynamicPolicy));
        final ArgumentCaptor<Runnable> dynamicTickCaptor = ArgumentCaptor.forClass(Runnable.class);
        barrierService.executeScaling();
        verify(schedulerManager).registerMonitorTask(eq("DynamicScalingTask"), dynamicTickCaptor.capture(), eq(1000L));

        final CountDownLatch writeStarted = new CountDownLatch(1);
        final CountDownLatch allowWriteComplete = new CountDownLatch(1);
        final CountDownLatch disableFinished = new CountDownLatch(1);
        final List<String> sequence = Collections.synchronizedList(new ArrayList<>());

        doAnswer(inv -> {
            final Predicate<BooleanSupplier> gate = inv.getArgument(0);
            assertTrue(gate.test(() -> {
                writeStarted.countDown();
                try {
                    assertTrue(allowWriteComplete.await(5, TimeUnit.SECONDS));
                } catch (InterruptedException ex) {
                    Thread.currentThread().interrupt();
                }
                sequence.add("write-completed");
                return true;
            }));
            return null;
        }).when(kubernetesScaler).runWithWriteGate(any(), any());

        final Thread tickThread = new Thread(dynamicTickCaptor.getValue());
        tickThread.start();
        assertTrue(writeStarted.await(5, TimeUnit.SECONDS));

        final Thread disableThread = new Thread(() -> {
            dynamicPolicy.setStatus(0);
            policyCache.updatePolicy(dynamicPolicy);
            barrierService.executeScaling();
            sequence.add("disable-returned");
            disableFinished.countDown();
        });
        disableThread.start();

        assertFalse(disableFinished.await(150, TimeUnit.MILLISECONDS));
        allowWriteComplete.countDown();

        tickThread.join(5000L);
        disableThread.join(5000L);
        assertTrue(disableFinished.await(1, TimeUnit.SECONDS));
        assertEquals(List.of("write-completed", "disable-returned"), sequence);
    }

    @Test
    public void testStartAndExplicitPolicyApplyNotifyMetricsMonitor() {
        final ScaleProperties props = new ScaleProperties();
        props.setEnabled(true);
        props.setController(ScaleControllerMode.ADMIN);
        props.setMonitorInterval(1000L);
        final MetricsMonitor monitor = mock(MetricsMonitor.class);
        final ScaleService adminService = new ScaleService(
                monitor, schedulerManager, policyCache, props, kubernetesScaler, clock);

        final ScalePolicyDO initialFixed = policy("1", 1, 0);
        initialFixed.setNum(1);
        policyCache.initialize(List.of(initialFixed));
        adminService.start();

        final ScalePolicyDO failedFixed = policy("1", 1, 0);
        failedFixed.setNum(3);
        policyCache.updatePolicy(failedFixed);
        when(kubernetesScaler.scaleByNum(3)).thenReturn(false).thenReturn(true);
        adminService.executeScaling();
        adminService.executeScaling();

        verify(monitor, times(1)).onScalingStarted();
        verify(monitor, times(2)).onExternalScaleApplied();
        verify(kubernetesScaler, times(2)).scaleByNum(3);
    }

    @Test
    public void testStartupGraceBlocksScaleDownButAllowsUrgentScaleUp() throws Exception {
        final ScaleProperties props = new ScaleProperties();
        props.setEnabled(true);
        props.setController(ScaleControllerMode.ADMIN);
        props.setMonitorInterval(1000L);
        props.setStartupGraceMs(60_000L);
        props.setMaxMetricStalenessMs(0L);
        final ScaleRuleDO rule = new ScaleRuleDO();
        rule.setId("r1");
        rule.setMetricName("cpu_usage");
        rule.setStatus(1);
        rule.setSort(1);
        rule.setMinimum("20");
        rule.setMaximum("80");
        final ScaleRuleCache ruleCache = mock(ScaleRuleCache.class);
        when(ruleCache.getAllRules()).thenReturn(List.of(rule));
        doAnswer(inv -> {
            final Predicate<BooleanSupplier> gate = inv.getArgument(0);
            final Runnable task = inv.getArgument(1);
            task.run();
            gate.test(() -> true);
            return null;
        }).when(kubernetesScaler).runWithWriteGate(any(), any());
        when(kubernetesScaler.scaleByAction(any())).thenReturn(true);

        final PrometheusMetricsProvider provider = mock(PrometheusMetricsProvider.class);
        final ScaleObserver realObserver = new ScaleObserver(
                kubernetesScaler,
                new ScaleRuleEvaluator(),
                props,
                new RuleSourceFreshnessGuard(provider, new PrometheusProperties(), props));
        final MetricsMonitor realMonitor = new MetricsMonitor(
                provider, ruleCache, List.of(realObserver), props, mock(DeploymentPodDiscovery.class));
        final ScaleService wiredService = new ScaleService(
                realMonitor, schedulerManager, policyCache, props, kubernetesScaler, clock);
        policyCache.initialize(List.of(policy("3", 1, 0)));
        wiredService.start();
        final ArgumentCaptor<Runnable> tickCaptor = ArgumentCaptor.forClass(Runnable.class);
        verify(schedulerManager).registerMonitorTask(eq("DynamicScalingTask"), tickCaptor.capture(), eq(1000L));

        when(provider.getMetricData("cpu_usage")).thenReturn(new MetricData("cpu_usage", 5.0, null, false));
        tickCaptor.getValue().run();
        verify(kubernetesScaler, never()).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));

        when(provider.getMetricData("cpu_usage")).thenReturn(new MetricData("cpu_usage", 95.0, null, false));
        tickCaptor.getValue().run();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));
    }

    private ScalePolicyDO windowPolicy(final int num, final Instant begin, final Instant end) {
        final ScalePolicyDO policy = policy("2", 1, 2);
        policy.setNum(num);
        policy.setBeginTime(Date.from(begin));
        policy.setEndTime(Date.from(end));
        return policy;
    }

    private void verifyWindowTaskCancellations(final int times) {
        verify(schedulerManager, times(times)).cancelMonitorTask("ScaleWindowActivation");
        verify(schedulerManager, times(times)).cancelMonitorTask("ScaleWindowDeactivation");
    }

    private ScalePolicyDO policy(final String id, final int status, final int sort) {
        final ScalePolicyDO policy = new ScalePolicyDO();
        policy.setId(id);
        policy.setStatus(status);
        policy.setSort(sort);
        return policy;
    }
}
