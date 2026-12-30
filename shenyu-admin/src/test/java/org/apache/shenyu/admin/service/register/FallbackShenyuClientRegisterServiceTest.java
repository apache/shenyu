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

package org.apache.shenyu.admin.service.register;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingException;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.timer.TaskEntity;
import org.apache.shenyu.common.timer.Timer;
import org.apache.shenyu.common.timer.TimerTask;
import org.apache.shenyu.register.common.dto.ApiDocRegisterDTO;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.ArrayList;
import java.util.Map;
import java.util.Objects;
import java.util.Collections;
import java.util.List;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Test cases for FallbackShenyuClientRegisterService.
 */
class FallbackShenyuClientRegisterServiceTest {

    @Test
    public void testRegisterURI() {

        MockFallbackShenyuClientRegisterService mockFallbackShenyuClientRegisterService = new MockFallbackShenyuClientRegisterService();
        assertEquals("doRegisterURI", mockFallbackShenyuClientRegisterService.registerURI("Selector_Name", new ArrayList<>(), SYS_DEFAULT_NAMESPACE_ID));

        MockFallbackShenyuClientRegisterServiceException mockFallbackShenyuClientRegisterServiceException = new MockFallbackShenyuClientRegisterServiceException();
        assertEquals(StringUtils.EMPTY, mockFallbackShenyuClientRegisterServiceException.registerURI("Selector_Name", new ArrayList<>(), SYS_DEFAULT_NAMESPACE_ID));
    }


    @Test
    public void fallbackRetryIsNamespaced() throws Exception {
        final NamespacedFailService service = new NamespacedFailService();
        // namespace A fails and queues a pending retry
        service.registerURI("orders", new ArrayList<>(), "ns-a");
        // namespace B registers the same selector name successfully
        service.registerURI("orders", new ArrayList<>(), "ns-b");

        @SuppressWarnings("unchecked")
        final Map<String, Object> falls = (Map<String, Object>) ReflectionTestUtils.getField(service, "fallsRegisters");
        assertTrue(falls.keySet().stream().anyMatch(key -> key.endsWith(":ns-a")),
                "namespace A's pending retry must survive namespace B's registration of the same selector name");
        assertTrue(falls.keySet().stream().noneMatch(key -> key.endsWith(":ns-b")),
                "namespace B's successful registration must not leave a pending retry");
    }

    @Test
    public void fallbackRetryKeepsPendingInstanceWhenAnotherInstanceRegisters() {
        final FlakyRegisterService service = new FlakyRegisterService();
        final URIRegisterDTO first = uri("10.0.0.1");
        service.failing = true;
        // the first instance fails, for example because the selector does not exist yet
        service.registerURI("orders", List.of(first), SYS_DEFAULT_NAMESPACE_ID);
        service.failing = false;
        // a second instance of the same service registers before the retry runs
        service.registerURI("orders", List.of(uri("10.0.0.2")), SYS_DEFAULT_NAMESPACE_ID);

        service.runScheduledRetries();

        assertTrue(service.registered.contains(first), "the retry must still register the first instance");
        assertEquals(0, service.timer.size(), "no retry may stay scheduled after it succeeded");
    }

    @Test
    public void fallbackRetryRegistersEveryInstanceThatFailed() {
        final FlakyRegisterService service = new FlakyRegisterService();
        final URIRegisterDTO first = uri("10.0.0.1");
        final URIRegisterDTO second = uri("10.0.0.2");
        service.failing = true;
        service.registerURI("orders", List.of(first), SYS_DEFAULT_NAMESPACE_ID);
        service.registerURI("orders", List.of(second), SYS_DEFAULT_NAMESPACE_ID);
        service.failing = false;

        assertEquals(1, service.timer.size(), "the second failure joins the retry the first one scheduled");
        service.runScheduledRetries();

        assertTrue(service.registered.contains(first), "the retry must register the first instance");
        assertTrue(service.registered.contains(second), "the retry must register the second instance");
        assertEquals(0, service.timer.size());
    }

    @Test
    public void fencedAddressDoesNotDropOtherPendingInstances() {
        final FlakyRegisterService service = new FlakyRegisterService();
        final URIRegisterDTO fenced = uri("10.0.0.1");
        final URIRegisterDTO other = uri("10.0.0.2");
        service.failing = true;
        service.registerURI("orders", List.of(fenced), SYS_DEFAULT_NAMESPACE_ID);
        service.registerURI("orders", List.of(other), SYS_DEFAULT_NAMESPACE_ID);
        service.failing = false;
        // the first address is claimed by a fenced session before the retry runs
        service.fencedHost = "10.0.0.1";

        service.runScheduledRetries();

        assertTrue(service.registered.contains(other), "a fenced address must not drop the retry of another instance");
        assertFalse(service.registered.contains(fenced));
        assertEquals(0, service.timer.size(), "a fenced address is dropped, not retried");
    }

    @Test
    public void fencedRetryKeepsOnlyTheAddressThatFailsAgain() {
        final FlakyRegisterService service = new FlakyRegisterService();
        final URIRegisterDTO fenced = uri("10.0.0.1");
        final URIRegisterDTO other = uri("10.0.0.2");
        service.failing = true;
        service.registerURI("orders", List.of(fenced, other), SYS_DEFAULT_NAMESPACE_ID);
        service.failing = false;
        service.fencedHost = "10.0.0.1";
        service.failingHosts.add("10.0.0.2");

        // one by one: the fenced address is dropped, the other one fails again
        service.runScheduledRetries();

        assertTrue(service.registered.isEmpty());
        assertEquals(1, service.timer.size(), "the address that failed again needs another retry");
        service.failingHosts.clear();
        service.runScheduledRetries();
        assertEquals(List.of(other), service.registered, "only the address that failed again is retried");
        assertEquals(0, service.timer.size());
    }

    @Test
    public void successfulRegistrationClearsItsOwnPendingRetry() {
        final FlakyRegisterService service = new FlakyRegisterService();
        service.failing = true;
        service.registerURI("orders", List.of(uri("10.0.0.1")), SYS_DEFAULT_NAMESPACE_ID);
        service.failing = false;
        service.registerURI("orders", List.of(uri("10.0.0.1")), SYS_DEFAULT_NAMESPACE_ID);

        service.runScheduledRetries();

        assertEquals(1, service.registered.size(), "a registration that succeeded must not be registered again by the retry");
        assertEquals(0, service.timer.size());
    }

    @Test
    public void offlineCancelsThePendingRetryOfItsAddress() {
        final FlakyRegisterService service = new FlakyRegisterService();
        final URIRegisterDTO offline = uri("10.0.0.1");
        final URIRegisterDTO other = uri("10.0.0.2");
        service.failing = true;
        service.registerURI("orders", List.of(offline, other), SYS_DEFAULT_NAMESPACE_ID);
        service.failing = false;

        service.cancelPendingRegistration("orders", List.of(uri("10.0.0.1")), SYS_DEFAULT_NAMESPACE_ID);
        service.runScheduledRetries();

        assertEquals(List.of(other), service.registered, "the retry must not register an instance that went offline");
    }

    @Test
    public void retryDoesNotWriteOverANewerRegistrationOfTheSameAddress() throws InterruptedException {
        final FlakyRegisterService service = new FlakyRegisterService();
        service.failing = true;
        service.registerURI("orders", List.of(uri("10.0.0.1", "old")), SYS_DEFAULT_NAMESPACE_ID);
        service.failing = false;
        service.gatedProtocol = "old";

        // the retry of the old registration is writing while the instance registers again
        final Thread retry = start(service::runScheduledRetries);
        assertTrue(service.gateEntered.await(5, TimeUnit.SECONDS));
        final Thread newer = start(() -> service.registerURI("orders", List.of(uri("10.0.0.1", "new")), SYS_DEFAULT_NAMESPACE_ID));
        waitUntilBlockedOrDone(newer);
        service.gate.countDown();
        retry.join(TimeUnit.SECONDS.toMillis(5));
        newer.join(TimeUnit.SECONDS.toMillis(5));

        assertEquals("new", lastProtocol(service), "the newer registration must be written last");
    }

    @Test
    public void newerFailedRegistrationOfTheSameAddressIsRetriedAfterARunningRetry() throws InterruptedException {
        final FlakyRegisterService service = new FlakyRegisterService();
        service.failing = true;
        service.registerURI("orders", List.of(uri("10.0.0.1", "old")), SYS_DEFAULT_NAMESPACE_ID);
        service.failing = false;
        service.gatedProtocol = "old";
        service.failingProtocols.add("new");

        final Thread retry = start(service::runScheduledRetries);
        assertTrue(service.gateEntered.await(5, TimeUnit.SECONDS));
        final Thread newer = start(() -> service.registerURI("orders", List.of(uri("10.0.0.1", "new")), SYS_DEFAULT_NAMESPACE_ID));
        waitUntilBlockedOrDone(newer);
        service.gate.countDown();
        retry.join(TimeUnit.SECONDS.toMillis(5));
        newer.join(TimeUnit.SECONDS.toMillis(5));
        service.failingProtocols.clear();
        service.runScheduledRetries();

        assertEquals("new", lastProtocol(service), "a newer registration that failed while the retry ran must be retried");
        assertEquals(0, service.timer.size());
    }

    @Test
    public void registrationOfAnotherAddressDuringARunningRetryIsRetried() throws InterruptedException {
        final FlakyRegisterService service = new FlakyRegisterService();
        final URIRegisterDTO first = uri("10.0.0.1", "old");
        final URIRegisterDTO second = uri("10.0.0.2");
        service.failing = true;
        service.registerURI("orders", List.of(first), SYS_DEFAULT_NAMESPACE_ID);
        service.failing = false;
        service.gatedProtocol = "old";
        service.failingHosts.add("10.0.0.2");

        final Thread retry = start(service::runScheduledRetries);
        assertTrue(service.gateEntered.await(5, TimeUnit.SECONDS));
        final Thread other = start(() -> service.registerURI("orders", List.of(second), SYS_DEFAULT_NAMESPACE_ID));
        waitUntilBlockedOrDone(other);
        service.gate.countDown();
        retry.join(TimeUnit.SECONDS.toMillis(5));
        other.join(TimeUnit.SECONDS.toMillis(5));

        assertEquals(List.of(first), service.registered);
        assertEquals(1, service.timer.size(), "the second address failed, so a retry stays scheduled for it");
        service.failingHosts.clear();
        service.runScheduledRetries();
        assertEquals(List.of(first, second), service.registered);
        assertEquals(0, service.timer.size());
    }

    @Test
    public void cancelWaitsForARunningRetryOfItsSelector() throws InterruptedException {
        final FlakyRegisterService service = new FlakyRegisterService();
        service.failing = true;
        service.registerURI("orders", List.of(uri("10.0.0.1", "old")), SYS_DEFAULT_NAMESPACE_ID);
        service.failing = false;
        service.gatedProtocol = "old";

        final Thread retry = start(service::runScheduledRetries);
        assertTrue(service.gateEntered.await(5, TimeUnit.SECONDS));
        final Thread cancel = start(() -> service.cancelPendingRegistration("orders", List.of(uri("10.0.0.1", "old")), SYS_DEFAULT_NAMESPACE_ID));
        waitUntilBlockedOrDone(cancel);

        assertTrue(cancel.isAlive(), "the offline must wait until the running retry has written");
        service.gate.countDown();
        retry.join(TimeUnit.SECONDS.toMillis(5));
        cancel.join(TimeUnit.SECONDS.toMillis(5));
        assertFalse(cancel.isAlive());
    }

    @Test
    public void emptyPendingRetryIsDroppedInsteadOfRescheduled() {
        final FlakyRegisterService service = new FlakyRegisterService();
        service.failing = true;
        service.registerURI("orders", Collections.emptyList(), SYS_DEFAULT_NAMESPACE_ID);
        service.failing = false;

        service.runScheduledRetries();

        assertEquals(0, service.timer.size(), "a pending retry without addresses must not be scheduled again");
    }

    private static URIRegisterDTO uri(final String host) {
        return URIRegisterDTO.builder().host(host).port(8080).namespaceId(SYS_DEFAULT_NAMESPACE_ID).build();
    }

    private static URIRegisterDTO uri(final String host, final String protocol) {
        return URIRegisterDTO.builder().host(host).port(8080).protocol(protocol).namespaceId(SYS_DEFAULT_NAMESPACE_ID).build();
    }

    private static String lastProtocol(final FlakyRegisterService service) {
        return service.registered.get(service.registered.size() - 1).getProtocol();
    }

    private static Thread start(final Runnable action) {
        final Thread thread = new Thread(action);
        thread.start();
        return thread;
    }

    /**
     * Waits until the thread waits for the lock of its selector, or ends when nothing makes it wait.
     */
    private static void waitUntilBlockedOrDone(final Thread thread) throws InterruptedException {
        final long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(5);
        while (thread.isAlive() && thread.getState() != Thread.State.BLOCKED && System.nanoTime() < deadline) {
            Thread.sleep(10);
        }
    }

    @Test
    public void testHeartbeat() {

        MockFallbackShenyuClientRegisterService mockService = new MockFallbackShenyuClientRegisterService();
        List<URIRegisterDTO> uriList = Collections.singletonList(new URIRegisterDTO());
        String result = mockService.heartbeat("Selector_Name", uriList, SYS_DEFAULT_NAMESPACE_ID);

        assertEquals("doHeartbeat", result);

        MockFallbackShenyuClientRegisterServiceException mockExceptionService = new MockFallbackShenyuClientRegisterServiceException();

        assertThrows(ShenyuException.class, () -> mockExceptionService.heartbeat("Selector_Name", uriList, SYS_DEFAULT_NAMESPACE_ID));
    }

    @Test
    public void testReadinessDelegation() {
        MockFallbackShenyuClientRegisterService mockService = new MockFallbackShenyuClientRegisterService();
        List<URIRegisterDTO> uriList = Collections.singletonList(new URIRegisterDTO());

        assertEquals("doNotReady", mockService.notReady("Selector_Name", uriList, SYS_DEFAULT_NAMESPACE_ID));
        assertEquals("doReady", mockService.ready("Selector_Name", uriList, SYS_DEFAULT_NAMESPACE_ID));

        MockFallbackShenyuClientRegisterServiceException mockExceptionService = new MockFallbackShenyuClientRegisterServiceException();
        assertThrows(ShenyuException.class, () -> mockExceptionService.notReady("Selector_Name", uriList, SYS_DEFAULT_NAMESPACE_ID));
        assertThrows(ShenyuException.class, () -> mockExceptionService.ready("Selector_Name", uriList, SYS_DEFAULT_NAMESPACE_ID));
    }

    @Test
    public void testRpcType() {

        MockFallbackShenyuClientRegisterService mockService = new MockFallbackShenyuClientRegisterService();

        assertEquals("grpc", mockService.rpcType());
    }

    @Test
    public void testRegisterMetaDataAndApiDoc() {

        MockFallbackShenyuClientRegisterService mockService = new MockFallbackShenyuClientRegisterService();

        assertEquals(null, mockService.register(new MetaDataRegisterDTO()));
        assertEquals(null, mockService.registerApiDoc(new ApiDocRegisterDTO()));
    }

    @Test
    public void testCheckNamespacePluginRel() {
        MockFallbackShenyuClientRegisterService mockService = new MockFallbackShenyuClientRegisterService();
        // Should not throw any exception
        mockService.checkNamespacePluginRel("namespace", "plugin");
    }


    static class NamespacedFailService extends FallbackShenyuClientRegisterService {

        @Override
        String doRegisterURI(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
            if ("ns-a".equals(namespaceId)) {
                throw new RuntimeException("namespace A registration backend down");
            }
            return "ok";
        }

        @Override
        String doHeartbeat(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
            return "ok";
        }

        @Override
        String doDraining(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
            return "ok";
        }

        @Override
        String doNotReady(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
            return "ok";
        }

        @Override
        String doReady(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
            return "ok";
        }

        @Override
        public String rpcType() {
            return "grpc";
        }

        @Override
        public String register(final MetaDataRegisterDTO metaDataRegisterDTO) {
            return null;
        }

        @Override
        public String registerApiDoc(final ApiDocRegisterDTO apiDocRegisterDTO) {
            return null;
        }

        @Override
        public void checkNamespacePluginRel(final String namespaceId, final String pluginName) {
        }
    }

    static class FlakyRegisterService extends MockFallbackShenyuClientRegisterService {

        private final RecordingTimer timer;

        private final List<URIRegisterDTO> registered = Collections.synchronizedList(new ArrayList<>());

        private final Set<String> failingHosts = ConcurrentHashMap.newKeySet();

        private final Set<String> failingProtocols = ConcurrentHashMap.newKeySet();

        private final CountDownLatch gateEntered = new CountDownLatch(1);

        private final CountDownLatch gate = new CountDownLatch(1);

        private volatile boolean failing;

        private volatile String fencedHost;

        private volatile String gatedProtocol;

        FlakyRegisterService() {
            this(new RecordingTimer());
        }

        private FlakyRegisterService(final RecordingTimer timer) {
            super(timer);
            this.timer = timer;
        }

        /**
         * Runs each scheduled retry once, the way the timer runs it; a retry it schedules waits for the next call.
         */
        void runScheduledRetries() {
            timer.drain().forEach(task -> task.run(new ScheduledEntry(timer, task)));
        }

        @Override
        String doRegisterURI(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
            // like the real registration, a fenced address rejects the whole list before anything is written
            if (uriList.stream().anyMatch(uri -> uri.getHost().equals(fencedHost))) {
                throw new RegistrationFencingException("FENCED", "address is protected");
            }
            if (failing || uriList.stream().anyMatch(this::fails)) {
                throw new ShenyuException("selector does not exist yet");
            }
            if (Objects.nonNull(gatedProtocol) && uriList.stream().anyMatch(uri -> gatedProtocol.equals(uri.getProtocol()))) {
                gateEntered.countDown();
                awaitGate();
            }
            registered.addAll(uriList);
            return "ok";
        }

        private boolean fails(final URIRegisterDTO uri) {
            return failingHosts.contains(uri.getHost()) || failingProtocols.contains(String.valueOf(uri.getProtocol()));
        }

        private void awaitGate() {
            try {
                assertTrue(gate.await(5, TimeUnit.SECONDS));
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
            }
        }
    }

    /**
     * Records the scheduled retries instead of running them after their delay.
     */
    static final class RecordingTimer implements Timer {

        private final List<TimerTask> tasks = Collections.synchronizedList(new ArrayList<>());

        @Override
        public void add(final TimerTask timerTask) {
            tasks.add(timerTask);
        }

        @Override
        public void advanceClock(final long timeoutMs) {
        }

        @Override
        public int size() {
            return tasks.size();
        }

        @Override
        public void shutdown() {
        }

        List<TimerTask> drain() {
            synchronized (tasks) {
                final List<TimerTask> due = new ArrayList<>(tasks);
                tasks.clear();
                return due;
            }
        }
    }

    /**
     * The entry of a retry that is due.
     */
    private record ScheduledEntry(Timer timer, TimerTask task) implements TaskEntity {

        @Override
        public Timer getTimer() {
            return timer;
        }

        @Override
        public TimerTask getTimerTask() {
            return task;
        }

        @Override
        public boolean cancelled() {
            return false;
        }

        @Override
        public void cancel() {
        }
    }

    static class MockFallbackShenyuClientRegisterService extends FallbackShenyuClientRegisterService {

        MockFallbackShenyuClientRegisterService() {
        }

        MockFallbackShenyuClientRegisterService(final Timer timer) {
            super(timer);
        }

        @Override
        String doRegisterURI(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
            return "doRegisterURI";
        }
        
        @Override
        String doHeartbeat(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
            return "doHeartbeat";
        }

        @Override
        String doDraining(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
            return "doDraining";
        }

        @Override
        String doNotReady(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
            return "doNotReady";
        }

        @Override
        String doReady(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
            return "doReady";
        }
        
        @Override
        public String rpcType() {
            return "grpc";
        }

        @Override
        public String register(final MetaDataRegisterDTO metaDataRegisterDTO) {
            return null;
        }

        @Override
        public String registerApiDoc(final ApiDocRegisterDTO apiDocRegisterDTO) {
            return null;
        }

        @Override
        public void checkNamespacePluginRel(final String namespaceId, final String pluginName) {

        }
    }

    static class MockFallbackShenyuClientRegisterServiceException extends FallbackShenyuClientRegisterService {

        @Override
        String doRegisterURI(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
            throw new ShenyuException("Exception");
        }
        
        @Override
        String doHeartbeat(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
            throw new ShenyuException("Exception");
        }

        @Override
        String doDraining(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
            throw new ShenyuException("Exception");
        }

        @Override
        String doNotReady(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
            throw new ShenyuException("Exception");
        }

        @Override
        String doReady(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
            throw new ShenyuException("Exception");
        }
        
        @Override
        public String rpcType() {
            return "grpc";
        }

        @Override
        public String register(final MetaDataRegisterDTO metaDataRegisterDTO) {
            return null;
        }

        @Override
        public String registerApiDoc(final ApiDocRegisterDTO apiDocRegisterDTO) {
            return null;
        }

        @Override
        public void checkNamespacePluginRel(final String namespaceId, final String pluginName) {

        }
    }
}
