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

package org.apache.shenyu.admin.disruptor.subscriber;

import org.apache.shenyu.admin.service.register.ShenyuClientRegisterMcpServiceImpl;
import org.apache.shenyu.admin.service.register.ShenyuClientRegisterService;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.register.common.dto.McpToolsRegisterDTO;
import org.apache.shenyu.register.common.type.DataType;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;

import java.util.Arrays;
import java.util.Collections;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.Mockito.verify;

/**
 * Unit tests for {@link McpToolsRegisterExecutorSubscriber}.
 */
@ExtendWith(MockitoExtension.class)
public final class McpToolsRegisterExecutorSubscriberTest {

    @Mock
    private ShenyuClientRegisterMcpServiceImpl mcpRegisterService;

    @Test
    public void testGetTypeReturnsMcpTools() {
        McpToolsRegisterExecutorSubscriber subscriber =
                new McpToolsRegisterExecutorSubscriber(Collections.singletonMap(RpcTypeEnum.MCP.getName(), mcpRegisterService));
        assertEquals(DataType.MCP_TOOLS, subscriber.getType());
    }

    @Test
    public void testExecutorRegistersEachMcpToolsDto() {
        Map<String, ShenyuClientRegisterService> services =
                Collections.singletonMap(RpcTypeEnum.MCP.getName(), mcpRegisterService);
        McpToolsRegisterExecutorSubscriber subscriber = new McpToolsRegisterExecutorSubscriber(services);
        McpToolsRegisterDTO first = new McpToolsRegisterDTO();
        first.setNamespaceId("ns-1");
        McpToolsRegisterDTO second = new McpToolsRegisterDTO();
        second.setNamespaceId("ns-2");

        subscriber.executor(Arrays.asList(first, second));

        verify(mcpRegisterService).registerMcpTools(first);
        verify(mcpRegisterService).registerMcpTools(second);
    }
}
