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

package org.apache.shenyu.admin.service;

import org.apache.shenyu.admin.exception.ShenyuAdminException;
import org.apache.shenyu.admin.mapper.NamespaceUserRelMapper;
import org.apache.shenyu.admin.model.entity.NamespaceDO;
import org.apache.shenyu.admin.model.entity.NamespaceUserRelDO;
import org.apache.shenyu.admin.model.event.namespace.NamespaceCreatedEvent;
import org.apache.shenyu.admin.service.impl.MachineMembershipCache;
import org.apache.shenyu.admin.service.impl.NamespaceUserServiceImpl;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.transaction.support.TransactionSynchronization;
import org.springframework.transaction.support.TransactionSynchronizationManager;

import java.util.Arrays;
import java.util.Collections;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/** Tests for {@link NamespaceUserServiceImpl}. */
@ExtendWith(MockitoExtension.class)
public final class NamespaceUserServiceImplTest {
    @Mock
    private NamespaceUserRelMapper mapper;

    @Mock
    private MachineMembershipCache machineMembershipCache;

    @InjectMocks
    private NamespaceUserServiceImpl service;

    @Test
    public void testCreateAndList() {
        when(mapper.selectByNamespaceIdAndUserId("n", "u")).thenReturn(null);
        assertEquals("n", service.create("n", "u").getNamespaceId());
        when(mapper.selectListByUserId("u")).thenReturn(Arrays.asList(NamespaceUserRelDO.builder().namespaceId("n1").build(),
                NamespaceUserRelDO.builder().namespaceId("n2").build()));
        assertEquals(Arrays.asList("n1", "n2"), service.listNamespaceIdByUserId("u"));
        when(mapper.selectListByUserId("empty")).thenReturn(null);
        assertEquals(Collections.emptyList(), service.listNamespaceIdByUserId("empty"));
        verify(mapper).insertSelective(any(NamespaceUserRelDO.class));
        verify(machineMembershipCache).evict("u");
    }

    @Test
    public void testCreateEvictsOnlyAfterCommit() {
        when(mapper.selectByNamespaceIdAndUserId("n", "u")).thenReturn(null);
        TransactionSynchronizationManager.initSynchronization();
        try {
            service.create("n", "u");
            verify(mapper).insertSelective(any(NamespaceUserRelDO.class));
            verify(machineMembershipCache, never()).evict(anyString());

            TransactionSynchronizationManager.getSynchronizations().forEach(TransactionSynchronization::afterCommit);
            verify(machineMembershipCache, times(1)).evict("u");
        } finally {
            TransactionSynchronizationManager.clearSynchronization();
        }
    }

    @Test
    public void testDuplicateAndNamespaceEvent() {
        when(mapper.selectByNamespaceIdAndUserId("n", "u")).thenReturn(NamespaceUserRelDO.builder().build());
        assertThrows(ShenyuAdminException.class, () -> service.create("n", "u"));
        NamespaceDO namespace = NamespaceDO.builder().namespaceId("n2").build();
        when(mapper.selectByNamespaceIdAndUserId("n2", "u2")).thenReturn(null);
        service.onNamespaceCreated(new NamespaceCreatedEvent(namespace, "u2"));
        verify(mapper).selectByNamespaceIdAndUserId("n2", "u2");
    }

    @Test
    public void testDeleteByNamespaceIdsDeletesAndEvictsAffectedUsersOnce() {
        List<String> namespaceIds = Arrays.asList("ns-1", "ns-2");
        when(mapper.selectListByNamespaceId("ns-1")).thenReturn(Arrays.asList(
                NamespaceUserRelDO.builder().namespaceId("ns-1").userId("u1").build(),
                NamespaceUserRelDO.builder().namespaceId("ns-1").userId("u2").build()));
        when(mapper.selectListByNamespaceId("ns-2")).thenReturn(Collections.singletonList(
                NamespaceUserRelDO.builder().namespaceId("ns-2").userId("u1").build()));

        service.deleteByNamespaceIds(namespaceIds);

        verify(mapper, times(1)).deleteByNamespaceIdList(namespaceIds);
        verify(machineMembershipCache, times(1)).evict("u1");
        verify(machineMembershipCache, times(1)).evict("u2");
    }

    @Test
    public void testDeleteByNamespaceIdsIgnoresNullAndEmptyInput() {
        service.deleteByNamespaceIds(null);
        service.deleteByNamespaceIds(Collections.emptyList());

        verifyNoInteractions(mapper, machineMembershipCache);
    }

    @Test
    public void testDeleteByNamespaceIdsEvictsOnlyAfterCommit() {
        when(mapper.selectListByNamespaceId("ns-1")).thenReturn(Collections.singletonList(
                NamespaceUserRelDO.builder().namespaceId("ns-1").userId("u1").build()));
        TransactionSynchronizationManager.initSynchronization();
        try {
            service.deleteByNamespaceIds(Collections.singletonList("ns-1"));
            verify(mapper).deleteByNamespaceIdList(Collections.singletonList("ns-1"));
            verify(machineMembershipCache, never()).evict(anyString());

            TransactionSynchronizationManager.getSynchronizations().forEach(TransactionSynchronization::afterCommit);
            verify(machineMembershipCache, times(1)).evict("u1");
        } finally {
            TransactionSynchronizationManager.clearSynchronization();
        }
    }

    @Test
    public void testDeleteByNamespaceIdsDoesNotEvictOnRollback() {
        when(mapper.selectListByNamespaceId("ns-1")).thenReturn(Collections.singletonList(
                NamespaceUserRelDO.builder().namespaceId("ns-1").userId("u1").build()));
        TransactionSynchronizationManager.initSynchronization();
        try {
            service.deleteByNamespaceIds(Collections.singletonList("ns-1"));

            TransactionSynchronizationManager.getSynchronizations()
                    .forEach(sync -> sync.afterCompletion(TransactionSynchronization.STATUS_ROLLED_BACK));
            verify(machineMembershipCache, never()).evict(anyString());
        } finally {
            TransactionSynchronizationManager.clearSynchronization();
        }
    }
}
