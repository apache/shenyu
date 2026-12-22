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

package org.apache.shenyu.admin.listener.zookeeper;

import org.apache.curator.test.TestingServer;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.constant.DefaultPathConstants;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.infra.zookeeper.client.ZookeeperClient;
import org.apache.shenyu.infra.zookeeper.config.ZookeeperConfig;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;

import java.util.Collections;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link ZookeeperDataChangedInit}.
 */
@ExtendWith(MockitoExtension.class)
public class ZookeeperDataChangedInitTest {

    @Mock
    private ZookeeperClient zkClient;

    @Test
    public void testNotExist() {
        ZookeeperDataChangedInit zookeeperDataChangedInit = new ZookeeperDataChangedInit(zkClient);

        when(zkClient.isExist(inDefaultNamespace(DefaultPathConstants.PLUGIN_PARENT))).thenReturn(true);
        boolean pluginExist = zookeeperDataChangedInit.notExist();
        assertFalse(pluginExist, "plugin exist.");
        when(zkClient.isExist(inDefaultNamespace(DefaultPathConstants.PLUGIN_PARENT))).thenReturn(false);

        when(zkClient.isExist(inDefaultNamespace(DefaultPathConstants.APP_AUTH_PARENT))).thenReturn(true);
        boolean appAuthExist = zookeeperDataChangedInit.notExist();
        assertFalse(appAuthExist, "app auth exist.");
        when(zkClient.isExist(inDefaultNamespace(DefaultPathConstants.APP_AUTH_PARENT))).thenReturn(false);

        when(zkClient.isExist(inDefaultNamespace(DefaultPathConstants.META_DATA))).thenReturn(true);
        boolean metaDataExist = zookeeperDataChangedInit.notExist();
        assertFalse(metaDataExist, "metadata exist.");
        when(zkClient.isExist(inDefaultNamespace(DefaultPathConstants.META_DATA))).thenReturn(false);
        boolean metaDataNotExist = zookeeperDataChangedInit.notExist();
        assertTrue(metaDataNotExist, "metadata not exist.");
    }

    @Test
    public void testNotExistSeesNodesWrittenByTheListener() throws Exception {
        try (TestingServer server = new TestingServer()) {
            ZookeeperClient client = new ZookeeperClient(ZookeeperConfig.builder().url(server.getConnectString())
                    .maxSleepTimeMilliseconds(3000).baseSleepTimeMilliseconds(1000)
                    .connectionTimeoutMilliseconds(3000).sessionTimeoutMilliseconds(3000).maxRetries(3).build());
            client.start();
            try {
                ZookeeperDataChangedInit init = new ZookeeperDataChangedInit(client);
                assertTrue(init.notExist(), "nothing was written yet.");
                PluginData plugin = PluginData.builder().id("5").name("divide").enabled(true)
                        .namespaceId(Constants.SYS_DEFAULT_NAMESPACE_ID).build();
                new ZookeeperDataChangedListener(client).onPluginChanged(Collections.singletonList(plugin), DataEventTypeEnum.UPDATE);
                assertFalse(init.notExist(), "the listener wrote the divide plugin.");
            } finally {
                client.close();
            }
        }
    }

    private static String inDefaultNamespace(final String path) {
        return Constants.PATH_SEPARATOR + Constants.SYS_DEFAULT_NAMESPACE_ID + path;
    }
}
