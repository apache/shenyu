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

package org.apache.shenyu.admin.config;

import org.apache.shenyu.admin.listener.DataChangedInit;
import org.apache.shenyu.admin.listener.DataChangedListener;
import org.apache.shenyu.admin.listener.apollo.ApolloClient;
import org.apache.shenyu.admin.listener.apollo.ApolloDataChangedInit;
import org.apache.shenyu.admin.listener.apollo.ApolloDataChangedListener;
import org.apache.shenyu.admin.service.SyncDataService;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.junit.jupiter.api.Test;
import org.mockito.MockedConstruction;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockConstruction;
import static org.mockito.Mockito.verify;

class ApolloSyncConfigurationTest {

    private final SyncDataService syncService = mock(SyncDataService.class);

    private final ApplicationContextRunner runner = new ApplicationContextRunner()
            .withUserConfiguration(ApolloSyncConfiguration.class)
            .withBean(SyncDataService.class, () -> syncService);

    @Test
    void testPortalUrlAloneDoesNotEnableApollo() {
        runner.withPropertyValues("shenyu.sync.apollo.portal-url=http://portal").run(context ->
                assertThat(context).doesNotHaveBean(ApolloClient.class).doesNotHaveBean(DataChangedListener.class).doesNotHaveBean(DataChangedInit.class));
    }

    @Test
    void testCustomListenerKeepsDefaultInitializer() {
        ApolloDataChangedListener listener = mock(ApolloDataChangedListener.class);
        try (MockedConstruction<ApolloClient> clients = mockConstruction(ApolloClient.class)) {
            runner.withPropertyValues("shenyu.sync.apollo.meta=http://meta")
                    .withBean(ApolloDataChangedListener.class, () -> listener)
                    .run(context -> {
                        assertThat(context.getBean(ApolloClient.class)).isSameAs(clients.constructed().get(0));
                        assertThat(context.getBean(DataChangedListener.class)).isSameAs(listener);
                        DataChangedInit initializer = context.getBean(DataChangedInit.class);
                        assertThat(initializer).isInstanceOf(ApolloDataChangedInit.class);
                        initializer.run();
                        verify(syncService).syncAll(DataEventTypeEnum.REFRESH);
                    });
        }
    }

    @Test
    void testCustomInitializerKeepsDefaultListener() {
        ApolloDataChangedInit initializer = mock(ApolloDataChangedInit.class);
        try (MockedConstruction<ApolloClient> clients = mockConstruction(ApolloClient.class)) {
            runner.withPropertyValues("shenyu.sync.apollo.meta=http://meta")
                    .withBean(ApolloDataChangedInit.class, () -> initializer)
                    .run(context -> {
                        assertThat(context.getBean(ApolloClient.class)).isSameAs(clients.constructed().get(0));
                        assertThat(context.getBean(DataChangedInit.class)).isSameAs(initializer);
                        assertThat(context.getBean(DataChangedListener.class)).isInstanceOf(ApolloDataChangedListener.class);
                    });
        }
    }
}
