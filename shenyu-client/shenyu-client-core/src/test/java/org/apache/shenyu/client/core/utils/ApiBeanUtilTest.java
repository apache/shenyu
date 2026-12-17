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

package org.apache.shenyu.client.core.utils;

import org.apache.shenyu.client.core.register.ApiBean;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.junit.jupiter.api.Test;

import java.lang.reflect.Method;
import java.util.Collections;
import java.util.Objects;

import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * Test cases for {@link ApiBeanUtil}.
 */
public final class ApiBeanUtilTest {

    private static final String RPC_TYPE = "rpcType";

    private static final String CUSTOM_RPC_TYPE = "customRpc";

    private static final String UNKNOWN_RPC_TYPE = "unknown";

    @Test
    public void testGetRpcTypeFromBeanProperties() {
        ApiBean apiBean = newApiBean(RpcTypeEnum.HTTP.getName(), CUSTOM_RPC_TYPE);
        assertEquals(CUSTOM_RPC_TYPE, ApiBeanUtil.getRpcType(apiBean));
    }

    @Test
    public void testGetRpcTypeFallsBackToBeanClientName() {
        ApiBean apiBean = newApiBean(RpcTypeEnum.DUBBO.getName(), null);
        assertEquals(RpcTypeEnum.DUBBO.getName(), ApiBeanUtil.getRpcType(apiBean));
    }

    @Test
    public void testGetRpcTypeFallsBackWhenPropertyIsBlank() {
        ApiBean apiBean = newApiBean(RpcTypeEnum.HTTP.getName(), "  ");
        assertEquals(RpcTypeEnum.HTTP.getName(), ApiBeanUtil.getRpcType(apiBean));
    }

    @Test
    public void testGetRpcTypeIsUnknownForUnmatchedBeanClientName() {
        ApiBean apiBean = newApiBean("notARpcType", null);
        assertEquals(UNKNOWN_RPC_TYPE, ApiBeanUtil.getRpcType(apiBean));
    }

    @Test
    public void testGetRpcTypeFromDefinitionProperties() throws NoSuchMethodException {
        ApiBean.ApiDefinition definition = newApiDefinition(RpcTypeEnum.HTTP.getName(), CUSTOM_RPC_TYPE);
        assertEquals(CUSTOM_RPC_TYPE, ApiBeanUtil.getRpcType(definition));
    }

    @Test
    public void testGetRpcTypeOfDefinitionFallsBackToClientName() throws NoSuchMethodException {
        ApiBean.ApiDefinition definition = newApiDefinition(RpcTypeEnum.GRPC.getName(), null);
        assertEquals(RpcTypeEnum.GRPC.getName(), ApiBeanUtil.getRpcType(definition));
    }

    @Test
    public void testGetRpcTypeOfDefinitionIsUnknownForUnmatchedClientName() throws NoSuchMethodException {
        ApiBean.ApiDefinition definition = newApiDefinition("notARpcType", " ");
        assertEquals(UNKNOWN_RPC_TYPE, ApiBeanUtil.getRpcType(definition));
    }

    private static ApiBean newApiBean(final String clientName, final String rpcType) {
        ApiBean apiBean = new ApiBean(clientName, "testBean", new Object());
        if (Objects.nonNull(rpcType)) {
            apiBean.addProperties(RPC_TYPE, rpcType);
        }
        return apiBean;
    }

    private static ApiBean.ApiDefinition newApiDefinition(final String clientName, final String rpcType) throws NoSuchMethodException {
        Method method = Object.class.getDeclaredMethod("toString");
        ApiBean.ApiDefinition definition = new ApiBean.ApiDefinition(method);
        new ApiBean(clientName, "testBean", new Object(), Collections.singletonList(definition));
        if (Objects.nonNull(rpcType)) {
            definition.addProperties(RPC_TYPE, rpcType);
        }
        return definition;
    }
}
