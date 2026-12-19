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
import org.apache.shenyu.register.common.dto.ApiDocRegisterDTO;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;

import java.lang.reflect.Constructor;
import java.util.ArrayList;
import java.util.Map;
import java.util.Collections;
import java.util.List;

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
    public void fallbackRetryKeepsPendingInstanceWhenAnotherInstanceRegisters() throws ReflectiveOperationException {
        final FlakyRegisterService service = new FlakyRegisterService();
        final URIRegisterDTO first = uri("10.0.0.1");
        service.failing = true;
        // the first instance fails, for example because the selector does not exist yet
        service.registerURI("orders", List.of(first), SYS_DEFAULT_NAMESPACE_ID);
        service.failing = false;
        // a second instance of the same service registers before the retry runs
        service.registerURI("orders", List.of(uri("10.0.0.2")), SYS_DEFAULT_NAMESPACE_ID);

        runPendingRetries(service);

        assertTrue(service.registered.contains(first), "the retry must still register the first instance");
        assertTrue(pendingRetries(service).isEmpty(), "no retry may stay pending after it succeeded");
    }

    @Test
    public void fallbackRetryRegistersEveryInstanceThatFailed() throws ReflectiveOperationException {
        final FlakyRegisterService service = new FlakyRegisterService();
        final URIRegisterDTO first = uri("10.0.0.1");
        final URIRegisterDTO second = uri("10.0.0.2");
        service.failing = true;
        service.registerURI("orders", List.of(first), SYS_DEFAULT_NAMESPACE_ID);
        service.registerURI("orders", List.of(second), SYS_DEFAULT_NAMESPACE_ID);
        service.failing = false;

        runPendingRetries(service);

        assertTrue(service.registered.contains(first), "the retry must register the first instance");
        assertTrue(service.registered.contains(second), "the retry must register the second instance");
    }

    @Test
    public void fencedAddressDoesNotDropOtherPendingInstances() throws ReflectiveOperationException {
        final FlakyRegisterService service = new FlakyRegisterService();
        final URIRegisterDTO fenced = uri("10.0.0.1");
        final URIRegisterDTO other = uri("10.0.0.2");
        service.failing = true;
        service.registerURI("orders", List.of(fenced), SYS_DEFAULT_NAMESPACE_ID);
        service.registerURI("orders", List.of(other), SYS_DEFAULT_NAMESPACE_ID);
        service.failing = false;
        // the first address is claimed by a fenced session before the retry runs
        service.fencedHost = "10.0.0.1";

        runPendingRetries(service);

        assertTrue(service.registered.contains(other), "a fenced address must not drop the retry of another instance");
        assertFalse(service.registered.contains(fenced));
        assertTrue(pendingRetries(service).isEmpty(), "a fenced address is dropped, not retried");
    }

    @Test
    public void successfulRegistrationClearsItsOwnPendingRetry() {
        final FlakyRegisterService service = new FlakyRegisterService();
        service.failing = true;
        service.registerURI("orders", List.of(uri("10.0.0.1")), SYS_DEFAULT_NAMESPACE_ID);
        service.failing = false;
        service.registerURI("orders", List.of(uri("10.0.0.1")), SYS_DEFAULT_NAMESPACE_ID);

        assertTrue(pendingRetries(service).isEmpty(), "a registration that succeeded must not stay queued for retry");
    }

    private static URIRegisterDTO uri(final String host) {
        return URIRegisterDTO.builder().host(host).port(8080).namespaceId(SYS_DEFAULT_NAMESPACE_ID).build();
    }

    @SuppressWarnings("unchecked")
    private static Map<String, Object> pendingRetries(final FallbackShenyuClientRegisterService service) {
        return (Map<String, Object>) ReflectionTestUtils.getField(service, "fallsRegisters");
    }

    /**
     * Runs the retry of every pending key the way the scheduled FallbackRegisterTask does.
     */
    private static void runPendingRetries(final FallbackShenyuClientRegisterService service) throws ReflectiveOperationException {
        final Constructor<?> taskConstructor = Class.forName(FallbackShenyuClientRegisterService.class.getName() + "$FallbackRegisterTask")
                .getDeclaredConstructor(String.class, FallbackShenyuClientRegisterService.class);
        taskConstructor.setAccessible(true);
        for (String key : new ArrayList<>(pendingRetries(service).keySet())) {
            final Object task = taskConstructor.newInstance(key, service);
            ReflectionTestUtils.invokeMethod(task, "doRetry", key, null);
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

        private final List<URIRegisterDTO> registered = new ArrayList<>();

        private boolean failing;

        private String fencedHost;

        @Override
        String doRegisterURI(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
            if (failing) {
                throw new ShenyuException("selector does not exist yet");
            }
            // like the real registration, a fenced address rejects the whole list before anything is written
            if (uriList.stream().anyMatch(uri -> uri.getHost().equals(fencedHost))) {
                throw new RegistrationFencingException("FENCED", "address is protected");
            }
            registered.addAll(uriList);
            return "ok";
        }
    }

    static class MockFallbackShenyuClientRegisterService extends FallbackShenyuClientRegisterService {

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
