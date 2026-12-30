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

package org.apache.shenyu.registry.eureka;

import com.netflix.appinfo.ApplicationInfoManager;
import com.netflix.appinfo.InstanceInfo;
import com.netflix.appinfo.providers.VipAddressResolver;
import com.netflix.discovery.DiscoveryClient;
import com.netflix.discovery.EurekaClient;
import com.netflix.discovery.EurekaEventListener;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.registry.api.config.RegisterConfig;
import org.apache.shenyu.registry.api.entity.InstanceEntity;
import org.apache.shenyu.registry.api.event.ChangedEventListener;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.mockito.ArgumentCaptor;
import org.mockito.InOrder;
import org.mockito.MockedConstruction;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.net.URI;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.nullable;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockConstruction;
import static org.mockito.Mockito.timeout;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoMoreInteractions;
import static org.mockito.Mockito.when;

public final class EurekaInstanceRegisterRepositoryTest {

    private EurekaInstanceRegisterRepository repository;

    private final InstanceEntity instance = new InstanceEntity("shenyu-instances", "shenyu-host", 9195);

    private final Map<String, InstanceInfo> instanceStorage = new HashMap<>();

    private final Map<String, EurekaEventListener> eurekaEventStorage = new HashMap<>();

    private MockedConstruction<DiscoveryClient> discoveryClientMockedConstruction;

    @BeforeEach
    public void setUp() throws Exception {
        repository = new EurekaInstanceRegisterRepository();
        Class<? extends EurekaInstanceRegisterRepository> clazz = repository.getClass();

        Field eurekaClientField = clazz.getDeclaredField("eurekaClient");
        eurekaClientField.setAccessible(true);
        eurekaClientField.set(repository, mockEurekaClient());

        RegisterConfig registerConfig = new RegisterConfig();
        registerConfig.setServerLists("");
        repository.init(registerConfig);

        // mock the function discoveryClient#register().
        discoveryClientMockedConstruction = mockConstruction(DiscoveryClient.class, (mock, context) -> {
            InstanceInfo.Builder builder = repository.instanceInfoBuilder();
            builder.setAppName(instance.getAppName())
                    .setIPAddr(instance.getHost())
                    .setHostName(instance.getHost())
                    .setPort(instance.getPort())
                    .setStatus(InstanceInfo.InstanceStatus.UP);
            InstanceInfo instanceInfo = builder.build();
            instanceStorage.put(instanceInfo.getAppName(), instanceInfo);
        });
    }

    private EurekaClient mockEurekaClient() {
        DiscoveryClient discoveryClient = mock(DiscoveryClient.class);

        doAnswer(invocationOnMock -> {
            eurekaEventStorage.clear();
            return null;
        }).when(discoveryClient).shutdown();

        return discoveryClient;
    }

    @Test
    public void persistInstance() {
        repository.persistInstance(instance);
        assertTrue(instanceStorage.containsKey(instance.getAppName().toUpperCase()));
        InstanceInfo instanceInfo = instanceStorage.get(instance.getAppName().toUpperCase());
        assertEquals(instance.getHost(), instanceInfo.getHostName());
        assertEquals(instance.getPort(), instanceInfo.getPort());
        assertEquals(instance.getAppName().toUpperCase(), instanceInfo.getAppName());
    }

    @Test
    public void testSelectInstancesAndWatcher() {
        repository.selectInstances(instance.getAppName());
        repository.close();
        assertTrue(eurekaEventStorage.isEmpty());
    }

    @Test
    public void testSelectedInstanceAddressMatchesUpdatedUpstream() throws ReflectiveOperationException {
        InstanceInfo previous = newInstance("instance-1");
        EurekaClient client = mock(EurekaClient.class);
        when(client.getInstancesByVipAddressAndAppName(nullable(String.class), eq(instance.getAppName()), anyBoolean()))
                .thenReturn(Collections.singletonList(previous));
        Field clientField = EurekaInstanceRegisterRepository.class.getDeclaredField("eurekaClient");
        clientField.setAccessible(true);
        clientField.set(repository, client);

        InstanceEntity selected = repository.selectInstances(instance.getAppName()).get(0);
        assertEquals("10.0.0.1", selected.getHost());
        assertEquals(selected.getUri().getHost(), selected.getHost());
        assertEquals(selected.getUri().getPort(), selected.getPort());

        InstanceInfo current = newInstance("instance-1");
        current.getMetadata().put("weight", "20");
        ChangedEventListener listener = notifyChange(Collections.singletonList(previous), Collections.singletonList(current));
        ArgumentCaptor<String> payload = ArgumentCaptor.forClass(String.class);
        verify(listener).onEvent(eq("SHENYU-INSTANCES"), payload.capture(), eq(ChangedEventListener.Event.UPDATED));
        assertEquals(selected.getHost() + ":" + selected.getPort(), GsonUtils.getInstance().fromJson(payload.getValue(), Map.class).get("url"));
        verifyNoMoreInteractions(listener);
    }

    @Test
    public void testWatchInstancesKeepsPollingAfterFailure() throws Exception {
        InstanceInfo info = mock(InstanceInfo.class);
        when(info.getAppName()).thenReturn(instance.getAppName());
        when(info.getIPAddr()).thenReturn("10.0.0.1");
        when(info.getPort()).thenReturn(8080);
        when(info.getInstanceId()).thenReturn("instance-1");
        when(info.getMetadata()).thenReturn(new HashMap<>());
        when(info.isPortEnabled(InstanceInfo.PortType.SECURE)).thenReturn(false);
        when(info.getStatus()).thenReturn(InstanceInfo.InstanceStatus.UP);

        EurekaClient failingThenRecovering = mock(EurekaClient.class);
        when(failingThenRecovering.getApplicationInfoManager()).thenReturn(mock(ApplicationInfoManager.class));
        when(failingThenRecovering.getInstancesByVipAddressAndAppName(nullable(String.class), eq(instance.getAppName()), anyBoolean()))
                .thenReturn(new ArrayList<>())
                .thenThrow(new RuntimeException("eureka temporarily unavailable"))
                .thenReturn(Collections.singletonList(info));

        Field eurekaClientField = repository.getClass().getDeclaredField("eurekaClient");
        eurekaClientField.setAccessible(true);
        eurekaClientField.set(repository, failingThenRecovering);

        ChangedEventListener listener = mock(ChangedEventListener.class);
        repository.watchInstances(instance.getAppName(), listener);

        verify(listener, timeout(5000).atLeastOnce())
                .onEvent(eq(instance.getAppName()), anyString(), eq(ChangedEventListener.Event.ADDED));
        repository.close();
        Field executor = repository.getClass().getDeclaredField("executorService");
        executor.setAccessible(true);
        assertTrue(((ScheduledExecutorService) executor.get(repository)).awaitTermination(5, TimeUnit.SECONDS));
    }

    @ParameterizedTest
    @CsvSource({"weight, 20", "protocol, https://", "props, new-props"})
    public void testMetadataChangeOnlyPublishesUpdate(final String field, final String value) throws ReflectiveOperationException {
        InstanceInfo previous = newInstance("instance-1");
        InstanceInfo current = newInstance("instance-1");
        current.getMetadata().put(field, value);
        assertEquals(previous, current);

        ChangedEventListener listener = notifyChange(Collections.singletonList(previous), Collections.singletonList(current));
        ArgumentCaptor<String> payload = ArgumentCaptor.forClass(String.class);
        verify(listener).onEvent(eq("SHENYU-INSTANCES"), payload.capture(), eq(ChangedEventListener.Event.UPDATED));
        assertEquals(value, GsonUtils.getInstance().fromJson(payload.getValue(), Map.class).get(field));
        verifyNoMoreInteractions(listener);
        assertEquals(InstanceInfo.InstanceStatus.UP, previous.getStatus());
    }

    @ParameterizedTest
    @CsvSource({"10.0.0.2, 8080", "10.0.0.1, 9090"})
    public void testAddressChangePublishesAddThenDelete(final String ip, final int port) throws ReflectiveOperationException {
        InstanceInfo previous = newInstance("instance-1");
        InstanceInfo current = newInstance("instance-1", ip, port);
        current.getMetadata().put("weight", "20");

        ChangedEventListener listener = notifyChange(Collections.singletonList(previous), Collections.singletonList(current));

        ArgumentCaptor<String> payload = ArgumentCaptor.forClass(String.class);
        InOrder order = inOrder(listener);
        order.verify(listener).onEvent(eq("SHENYU-INSTANCES"), payload.capture(), eq(ChangedEventListener.Event.ADDED));
        order.verify(listener).onEvent(eq("SHENYU-INSTANCES"), payload.capture(), eq(ChangedEventListener.Event.DELETED));
        Map<?, ?> added = GsonUtils.getInstance().fromJson(payload.getAllValues().get(0), Map.class);
        assertEquals(ip + ":" + port, added.get("url"));
        assertEquals("20", added.get("weight"));
        assertEquals("10.0.0.1:8080", GsonUtils.getInstance().fromJson(payload.getAllValues().get(1), Map.class).get("url"));
        verifyNoMoreInteractions(listener);
    }

    @Test
    public void testStatusChangeOnlyPublishesUpdate() throws ReflectiveOperationException {
        InstanceInfo previous = newInstance("instance-1");
        InstanceInfo current = newInstance("instance-1");
        current.setStatus(InstanceInfo.InstanceStatus.DOWN);

        ChangedEventListener listener = notifyChange(Collections.singletonList(previous), Collections.singletonList(current));

        ArgumentCaptor<String> payload = ArgumentCaptor.forClass(String.class);
        verify(listener).onEvent(eq("SHENYU-INSTANCES"), payload.capture(), eq(ChangedEventListener.Event.UPDATED));
        assertEquals(1.0, GsonUtils.getInstance().fromJson(payload.getValue(), Map.class).get("status"));
        verifyNoMoreInteractions(listener);
        assertEquals(InstanceInfo.InstanceStatus.UP, previous.getStatus());
    }

    @Test
    public void testUnchangedUpstreamDoesNotPublishEvent() throws ReflectiveOperationException {
        InstanceInfo previous = newInstance("instance-1");
        InstanceInfo current = newInstance("instance-1");
        current.setLastDirtyTimestamp(123L);
        ChangedEventListener listener = notifyChange(Collections.singletonList(previous), Collections.singletonList(current));
        verifyNoMoreInteractions(listener);
    }

    @Test
    public void testUnrelatedMetadataDoesNotPublishEvent() throws ReflectiveOperationException {
        InstanceInfo previous = newInstance("instance-1");
        InstanceInfo current = newInstance("instance-1");
        current.getMetadata().put("zone", "another-zone");
        ChangedEventListener listener = notifyChange(Collections.singletonList(previous), Collections.singletonList(current));
        verifyNoMoreInteractions(listener);
    }

    @Test
    public void testDifferentInstanceIdsOnlyPublishAddAndDelete() throws ReflectiveOperationException {
        ChangedEventListener listener = notifyChange(
                Collections.singletonList(newInstance("instance-1", "10.0.0.1", 8080)),
                Collections.singletonList(newInstance("instance-2", "10.0.0.2", 8080)));
        ArgumentCaptor<String> payload = ArgumentCaptor.forClass(String.class);
        verify(listener).onEvent(eq("SHENYU-INSTANCES"), anyString(), eq(ChangedEventListener.Event.ADDED));
        verify(listener).onEvent(eq("SHENYU-INSTANCES"), payload.capture(), eq(ChangedEventListener.Event.DELETED));
        assertEquals(1.0, GsonUtils.getInstance().fromJson(payload.getValue(), Map.class).get("status"));
        verifyNoMoreInteractions(listener);
    }

    @Test
    public void testSameAddressRestartSkipsDeleteAndEmitsUpdated() throws ReflectiveOperationException {
        InstanceInfo replacement = newInstance("id-b", "10.0.0.1", 8080);
        replacement.getMetadata().put("protocol", "https://");
        replacement.getMetadata().put("weight", "20");
        ChangedEventListener listener = notifyChange(
                Collections.singletonList(newInstance("id-a", "10.0.0.1", 8080)),
                Collections.singletonList(replacement));
        ArgumentCaptor<String> payload = ArgumentCaptor.forClass(String.class);
        verify(listener).onEvent(eq("SHENYU-INSTANCES"), payload.capture(), eq(ChangedEventListener.Event.UPDATED));
        Map<?, ?> updated = GsonUtils.getInstance().fromJson(payload.getValue(), Map.class);
        assertEquals("10.0.0.1:8080", updated.get("url"));
        assertEquals("https://", updated.get("protocol"));
        assertEquals("20", updated.get("weight"));
        verifyNoMoreInteractions(listener);
    }

    @Test
    public void testAddressReuseDuringRelocationSkipsDeleteAndEmitsUpdated() throws ReflectiveOperationException {
        InstanceInfo takeover = newInstance("id-b", "10.0.0.1", 8080);
        takeover.getMetadata().put("protocol", "https://");
        ChangedEventListener listener = notifyChange(
                Collections.singletonList(newInstance("id-a", "10.0.0.1", 8080)),
                List.of(newInstance("id-a", "10.0.0.2", 8080), takeover));
        ArgumentCaptor<String> addedPayload = ArgumentCaptor.forClass(String.class);
        ArgumentCaptor<String> updatedPayload = ArgumentCaptor.forClass(String.class);
        verify(listener).onEvent(eq("SHENYU-INSTANCES"), addedPayload.capture(), eq(ChangedEventListener.Event.ADDED));
        verify(listener).onEvent(eq("SHENYU-INSTANCES"), updatedPayload.capture(), eq(ChangedEventListener.Event.UPDATED));
        assertEquals("10.0.0.2:8080", GsonUtils.getInstance().fromJson(addedPayload.getValue(), Map.class).get("url"));
        Map<?, ?> updated = GsonUtils.getInstance().fromJson(updatedPayload.getValue(), Map.class);
        assertEquals("10.0.0.1:8080", updated.get("url"));
        assertEquals("https://", updated.get("protocol"));
        verifyNoMoreInteractions(listener);
    }

    @ParameterizedTest
    @CsvSource({
        "true, false, , https://, https://10.0.0.1:8080",
        "false, true, , http://, http://10.0.0.1:7001",
        "true, true, , https://, https://10.0.0.1:8080",
        "true, true, http://, http://, http://10.0.0.1:7001",
        "true, true, https://, https://, https://10.0.0.1:8080",
        "false, true, https://, http://, http://10.0.0.1:7001",
        "true, false, http://, https://, https://10.0.0.1:8080",
        "true, true, HTTP, http://, http://10.0.0.1:7001",
        "false, true, https, http://, http://10.0.0.1:7001",
        "true, true, ws://, ws://, http://10.0.0.1:7001",
        "true, false, ws://, wss://, https://10.0.0.1:8080",
        "false, true, grpc://, grpc://, http://10.0.0.1:7001"
    })
    public void testPortBelongsToTheProtocol(final boolean secure, final boolean unsecure, final String metadataProtocol,
                                             final String protocol, final URI uri) throws ReflectiveOperationException {
        InstanceInfo current = new InstanceInfo.Builder(newInstance("instance-1", "10.0.0.1", 7001))
                .setSecurePort(8080)
                .enablePort(InstanceInfo.PortType.SECURE, secure)
                .enablePort(InstanceInfo.PortType.UNSECURE, unsecure)
                .build();
        current.getMetadata().remove("protocol");
        if (Objects.nonNull(metadataProtocol)) {
            current.getMetadata().put("protocol", metadataProtocol);
        }

        ChangedEventListener listener = notifyChange(Collections.emptyList(), Collections.singletonList(current));

        ArgumentCaptor<String> payload = ArgumentCaptor.forClass(String.class);
        verify(listener).onEvent(eq("SHENYU-INSTANCES"), payload.capture(), eq(ChangedEventListener.Event.ADDED));
        Map<?, ?> upstream = GsonUtils.getInstance().fromJson(payload.getValue(), Map.class);
        assertEquals(protocol, upstream.get("protocol"));
        assertEquals(uri.getAuthority(), upstream.get("url"));

        InstanceEntity selected = select(current);
        assertEquals(uri.getPort(), selected.getPort());
        assertEquals(uri, selected.getUri());
    }

    @ParameterizedTest
    @CsvSource({"true, https://10.0.0.1:443", "false, http://10.0.0.1:80"})
    public void testMissingPortNumberIsTheDefaultOfTheProtocol(final boolean secure, final URI uri) throws ReflectiveOperationException {
        InstanceInfo current = new InstanceInfo.Builder(newInstance("instance-1", "10.0.0.1", 0))
                .setSecurePort(0)
                .enablePort(InstanceInfo.PortType.SECURE, secure)
                .enablePort(InstanceInfo.PortType.UNSECURE, !secure)
                .build();

        ChangedEventListener listener = notifyChange(Collections.emptyList(), Collections.singletonList(current));

        ArgumentCaptor<String> payload = ArgumentCaptor.forClass(String.class);
        verify(listener).onEvent(eq("SHENYU-INSTANCES"), payload.capture(), eq(ChangedEventListener.Event.ADDED));
        assertEquals(uri.getAuthority(), GsonUtils.getInstance().fromJson(payload.getValue(), Map.class).get("url"));
        InstanceEntity selected = select(current);
        assertEquals(uri.getPort(), selected.getPort());
        assertEquals(uri, selected.getUri());
    }

    private InstanceEntity select(final InstanceInfo current) throws ReflectiveOperationException {
        EurekaClient client = mock(EurekaClient.class);
        when(client.getInstancesByVipAddressAndAppName(nullable(String.class), eq(instance.getAppName()), anyBoolean()))
                .thenReturn(Collections.singletonList(current));
        Field clientField = EurekaInstanceRegisterRepository.class.getDeclaredField("eurekaClient");
        clientField.setAccessible(true);
        clientField.set(repository, client);
        return repository.selectInstances(instance.getAppName()).get(0);
    }

    private ChangedEventListener notifyChange(final List<InstanceInfo> previous, final List<InstanceInfo> current) throws ReflectiveOperationException {
        Method compare = EurekaInstanceRegisterRepository.class.getDeclaredMethod("compareInstances", Set.class, Set.class, ChangedEventListener.class);
        compare.setAccessible(true);
        ChangedEventListener listener = mock(ChangedEventListener.class);
        compare.invoke(repository, new HashSet<>(previous), new HashSet<>(current), listener);
        return listener;
    }

    private InstanceInfo newInstance(final String instanceId) {
        return newInstance(instanceId, "10.0.0.1", 8080);
    }

    private InstanceInfo newInstance(final String instanceId, final String ip, final int port) {
        Map<String, String> metadata = new HashMap<>();
        metadata.put("weight", "10");
        metadata.put("protocol", "http://");
        metadata.put("props", "old-props");
        return InstanceInfo.Builder.newBuilder((VipAddressResolver) vipAddress -> vipAddress)
                .setInstanceId(instanceId)
                .setAppName(instance.getAppName())
                .setHostName("shenyu-host")
                .setIPAddr(ip)
                .setPort(port)
                // the protocol in the metadata chooses between two enabled ports
                .setSecurePort(port)
                .enablePort(InstanceInfo.PortType.SECURE, true)
                .setStatus(InstanceInfo.InstanceStatus.UP)
                .setMetadata(metadata)
                .build();
    }

    @AfterEach
    public void clear() {
        discoveryClientMockedConstruction.close();
    }
}
