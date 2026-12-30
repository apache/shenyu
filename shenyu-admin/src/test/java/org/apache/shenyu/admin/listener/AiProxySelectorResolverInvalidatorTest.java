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

package org.apache.shenyu.admin.listener;

import org.apache.shenyu.admin.service.AiProxyConnectionService;
import org.apache.shenyu.admin.service.support.AiProxyRealKeyResolver;
import org.apache.shenyu.common.dto.ProxySelectorData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.transaction.support.TransactionSynchronization;
import org.springframework.transaction.support.TransactionSynchronizationManager;

import java.util.Arrays;
import java.util.Collections;

import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;

/**
 * Unit tests for {@link AiProxySelectorResolverInvalidator}.
 */
@ExtendWith(MockitoExtension.class)
public final class AiProxySelectorResolverInvalidatorTest {

    @Mock
    private AiProxyRealKeyResolver resolver;

    @Mock
    private AiProxyConnectionService connectionService;

    private AiProxySelectorResolverInvalidator invalidator;

    @BeforeEach
    public void setUp() {
        invalidator = new AiProxySelectorResolverInvalidator(resolver, connectionService);
        if (TransactionSynchronizationManager.isSynchronizationActive()) {
            TransactionSynchronizationManager.clearSynchronization();
        }
    }

    @AfterEach
    public void tearDown() {
        if (TransactionSynchronizationManager.isSynchronizationActive()) {
            TransactionSynchronizationManager.clearSynchronization();
        }
    }

    @Test
    public void testOnSelectorChangedFiltersInvalidAndNonAiProxyEntries() {
        invalidator.onSelectorChanged(Collections.emptyList(), DataEventTypeEnum.UPDATE);

        SelectorData nullId = SelectorData.builder().pluginName(PluginEnum.AI_PROXY.getName()).build();
        SelectorData otherPlugin = SelectorData.builder().id("sel-other").pluginName(PluginEnum.DIVIDE.getName()).build();
        SelectorData aiProxy = SelectorData.builder().id("sel-ai").pluginName(PluginEnum.AI_PROXY.getName()).build();

        invalidator.onSelectorChanged(Arrays.asList(null, nullId, otherPlugin, aiProxy), DataEventTypeEnum.UPDATE);

        verify(resolver, times(1)).invalidate("sel-ai");
        verify(connectionService, times(1)).refreshApiKeysBySelectorId("sel-ai");
        verify(resolver, never()).invalidate("sel-other");
    }

    @Test
    public void testOnSelectorChangedDefersRefreshUntilTransactionCommit() {
        TransactionSynchronizationManager.initSynchronization();
        SelectorData aiProxy = SelectorData.builder().id("sel-tx").pluginName(PluginEnum.AI_PROXY.getName()).build();

        invalidator.onSelectorChanged(Collections.singletonList(aiProxy), DataEventTypeEnum.UPDATE);

        verify(resolver).invalidate("sel-tx");
        verify(connectionService, never()).refreshApiKeysBySelectorId(anyString());

        for (TransactionSynchronization sync : TransactionSynchronizationManager.getSynchronizations()) {
            sync.afterCommit();
        }
        verify(connectionService, times(1)).refreshApiKeysBySelectorId("sel-tx");
    }

    @Test
    public void testOnProxySelectorChangedHandlesRefreshExceptionsGracefully() {
        invalidator.onProxySelectorChanged(null, DataEventTypeEnum.DELETE);

        ProxySelectorData proxyOther = new ProxySelectorData();
        proxyOther.setId("ps-other");
        proxyOther.setPluginName(PluginEnum.DIVIDE.getName());

        ProxySelectorData proxyAi = new ProxySelectorData();
        proxyAi.setId("ps-ai");
        proxyAi.setPluginName(PluginEnum.AI_PROXY.getName());

        doThrow(new IllegalStateException("refresh failed")).when(connectionService).refreshApiKeysBySelectorId("ps-ai");

        invalidator.onProxySelectorChanged(Arrays.asList(null, proxyOther, proxyAi), DataEventTypeEnum.UPDATE);

        verify(resolver, times(1)).invalidate("ps-ai");
        verify(connectionService, times(1)).refreshApiKeysBySelectorId("ps-ai");
        verify(resolver, never()).invalidate("ps-other");
    }
}
