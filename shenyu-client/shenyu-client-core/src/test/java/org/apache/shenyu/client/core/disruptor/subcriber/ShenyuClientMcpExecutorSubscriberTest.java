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

package org.apache.shenyu.client.core.disruptor.subcriber;

import org.apache.shenyu.register.client.api.ShenyuClientRegisterRepository;
import org.apache.shenyu.register.common.dto.McpToolsRegisterDTO;
import org.apache.shenyu.register.common.type.DataType;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;

/**
 * Test cases for {@link ShenyuClientMcpExecutorSubscriber}.
 */
public final class ShenyuClientMcpExecutorSubscriberTest {

    private ShenyuClientRegisterRepository shenyuClientRegisterRepository;

    private ShenyuClientMcpExecutorSubscriber executorSubscriber;

    @BeforeEach
    public void setUp() {
        shenyuClientRegisterRepository = mock(ShenyuClientRegisterRepository.class);
        executorSubscriber = new ShenyuClientMcpExecutorSubscriber(shenyuClientRegisterRepository);
    }

    @Test
    public void testGetType() {
        assertEquals(DataType.MCP_TOOLS, executorSubscriber.getType());
    }

    @Test
    public void testExecutorWithEmptyData() {
        executorSubscriber.executor(new ArrayList<>());
        verify(shenyuClientRegisterRepository, never()).persistMcpTools(any());
    }

    @Test
    public void testExecutorPersistsEveryTool() {
        McpToolsRegisterDTO first = buildDto("first");
        McpToolsRegisterDTO second = buildDto("second");
        Collection<McpToolsRegisterDTO> dataList = Arrays.asList(first, second);

        executorSubscriber.executor(dataList);

        verify(shenyuClientRegisterRepository, times(1)).persistMcpTools(first);
        verify(shenyuClientRegisterRepository, times(1)).persistMcpTools(second);
    }

    private static McpToolsRegisterDTO buildDto(final String mcpConfig) {
        McpToolsRegisterDTO dto = new McpToolsRegisterDTO();
        dto.setMcpConfig(mcpConfig);
        dto.setNamespaceId("namespace");
        return dto;
    }
}
