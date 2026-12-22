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

package org.apache.shenyu.admin.discovery;

import org.apache.shenyu.admin.mapper.DiscoveryHandlerMapper;
import org.apache.shenyu.admin.mapper.DiscoveryMapper;
import org.apache.shenyu.admin.mapper.DiscoveryRelMapper;
import org.apache.shenyu.admin.mapper.DiscoveryUpstreamMapper;
import org.apache.shenyu.admin.mapper.PluginMapper;
import org.apache.shenyu.admin.mapper.ProxySelectorMapper;
import org.apache.shenyu.admin.mapper.SelectorMapper;
import org.apache.shenyu.admin.model.entity.DiscoveryDO;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingGuard;
import org.apache.shenyu.admin.service.impl.DiscoveryServiceImpl;
import org.apache.shenyu.common.exception.ShenyuException;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.springframework.dao.DataAccessResourceFailureException;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.transaction.PlatformTransactionManager;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoMoreInteractions;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link DiscoverySyncRetryer}.
 */
class DiscoverySyncRetryerTest {

    private final List<String> synchronizedIds = new ArrayList<>();

    private final Map<String, RuntimeException> failures = new HashMap<>();

    private final DiscoverySyncRetryer retryer = new DiscoverySyncRetryer(discoveryId -> {
        synchronizedIds.add(discoveryId);
        if (failures.containsKey(discoveryId)) {
            throw failures.get(discoveryId);
        }
        return !"busy".equals(discoveryId);
    });

    @AfterEach
    void tearDown() {
        retryer.close();
    }

    @Test
    void testRetryKeepsOnlyTheDiscoveriesThatAreStillUnavailable() {
        failures.put("registry-down", new ShenyuException("registry is down"));
        failures.put("database-down", new DataAccessResourceFailureException("database is down"));
        retryer.retryLater(Arrays.asList("healthy", "registry-down", "database-down", "busy"));
        assertEquals(Arrays.asList("busy", "database-down", "healthy", "registry-down"), retry());
        assertEquals(Arrays.asList("busy", "database-down", "registry-down"), retry());
        failures.clear();
        assertEquals(Arrays.asList("busy", "database-down", "registry-down"), retry());
        assertEquals(Collections.singletonList("busy"), retry());
    }

    @Test
    void testRetryDropsAnUnexpectedFailure() {
        failures.put("broken", new IllegalStateException("broken configuration"));
        retryer.retryLater(Arrays.asList("broken", "healthy"));
        assertEquals(Arrays.asList("broken", "healthy"), retry());
        assertEquals(Collections.emptyList(), retry());
    }

    @Test
    void testRegistryClientIsNotCreatedRepeatedly() {
        DiscoveryDO discovery = DiscoveryDO.builder().id("discovery-id").discoveryType("etcd").build();
        DiscoveryMapper discoveryMapper = mock(DiscoveryMapper.class);
        when(discoveryMapper.selectAll()).thenReturn(Collections.singletonList(discovery));
        when(discoveryMapper.selectById("discovery-id")).thenReturn(discovery);
        DiscoveryProcessor processor = mock(DiscoveryProcessor.class);
        doThrow(new ShenyuException("etcd is down")).when(processor).createDiscovery(discovery);
        DiscoveryProcessorHolder holder = mock(DiscoveryProcessorHolder.class);
        when(holder.chooseProcessor("etcd")).thenReturn(processor);
        DiscoveryServiceImpl service = new DiscoveryServiceImpl(discoveryMapper, mock(ProxySelectorMapper.class), mock(DiscoveryRelMapper.class),
                mock(DiscoveryHandlerMapper.class), mock(SelectorMapper.class), holder, mock(RegistrationFencingGuard.class),
                mock(PlatformTransactionManager.class), mock(PluginMapper.class), mock(DiscoveryUpstreamMapper.class));
        try {
            assertThrows(ShenyuException.class, service::syncData);
            DiscoverySyncRetryer syncRetryer = (DiscoverySyncRetryer) ReflectionTestUtils.getField(service, "syncRetryer");
            syncRetryer.retry();
            syncRetryer.retry();
            verify(processor, times(2)).createDiscovery(discovery);
            verifyNoMoreInteractions(processor);
        } finally {
            service.close();
        }
    }

    private List<String> retry() {
        synchronizedIds.clear();
        retryer.retry();
        Collections.sort(synchronizedIds);
        return new ArrayList<>(synchronizedIds);
    }
}
