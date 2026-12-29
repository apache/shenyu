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

package org.apache.shenyu.springboot.sync.data.etcd;

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.DefaultPathConstants;
import org.apache.shenyu.infra.etcd.client.EtcdClient;
import org.apache.shenyu.sync.data.api.MetaDataSubscriber;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.apache.shenyu.sync.data.api.SyncDataService;
import org.apache.shenyu.sync.data.etcd.EtcdSyncDataService;
import org.junit.jupiter.api.Test;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;

import java.util.function.BiConsumer;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;

class EtcdSyncDataConfigurationTest {

    private final EtcdClient client = mock(EtcdClient.class);

    private final ApplicationContextRunner runner = new ApplicationContextRunner()
            .withUserConfiguration(EtcdSyncDataConfiguration.class)
            .withBean(EtcdClient.class, () -> client)
            .withBean(PluginDataSubscriber.class, () -> mock(PluginDataSubscriber.class))
            .withBean(ShenyuConfig.class, () -> {
                ShenyuConfig config = new ShenyuConfig();
                config.setNamespace("orders");
                return config;
            });

    @Test
    void testMissingUrlSkipsWatchRegistration() {
        runner.run(context -> {
            assertThat(context).doesNotHaveBean(SyncDataService.class);
            verifyNoInteractions(client);
        });
    }

    @Test
    void testMetadataEventWithoutOptionalSubscribers() {
        registerMetadataEvent();
        runner.withPropertyValues("shenyu.sync.etcd.url=http://etcd:2379").run(context ->
                assertThat(context.getBean(SyncDataService.class)).isInstanceOf(EtcdSyncDataService.class));
        verify(client).watchChildChange(eq("/orders" + DefaultPathConstants.META_DATA), any(), any());
    }

    @Test
    void testMetadataEventReachesAllRegisteredSubscribers() {
        MetaDataSubscriber first = mock(MetaDataSubscriber.class);
        MetaDataSubscriber second = mock(MetaDataSubscriber.class);
        registerMetadataEvent();
        runner.withPropertyValues("shenyu.sync.etcd.url=http://etcd:2379")
                .withBean("first", MetaDataSubscriber.class, () -> first)
                .withBean("second", MetaDataSubscriber.class, () -> second)
                .run(context -> {
                    assertThat(context).hasSingleBean(SyncDataService.class);
                    verify(first).onSubscribe(argThat(data -> "/list".equals(data.getPath())));
                    verify(second).onSubscribe(argThat(data -> "/list".equals(data.getPath())));
                });
    }

    private void registerMetadataEvent() {
        String path = "/orders" + DefaultPathConstants.META_DATA;
        doAnswer(invocation -> {
            BiConsumer<String, String> update = invocation.getArgument(1);
            update.accept(path + "/list", "{\"path\":\"/list\"}");
            return null;
        }).when(client).watchChildChange(eq(path), any(), any());
    }
}
