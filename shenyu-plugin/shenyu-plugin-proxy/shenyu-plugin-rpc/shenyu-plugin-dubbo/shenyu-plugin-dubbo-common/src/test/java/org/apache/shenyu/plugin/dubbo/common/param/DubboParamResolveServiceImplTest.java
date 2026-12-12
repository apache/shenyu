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

package org.apache.shenyu.plugin.dubbo.common.param;

import org.apache.commons.lang3.tuple.Pair;
import org.junit.jupiter.api.Test;

import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;

/**
 * Test cases for {@link DubboParamResolveServiceImpl}.
 */
public final class DubboParamResolveServiceImplTest {

    private final DubboParamResolveServiceImpl service = new DubboParamResolveServiceImpl();

    @Test
    public void testBuildParameterHandlesSinglePrimitiveComplexObjectAndMultiParameters() {
        Pair<String[], Object[]> singlePrimitive = service.buildParameter("{\"id\":\"order-1\"}", "java.lang.String");
        assertArrayEquals(new String[]{"java.lang.String"}, singlePrimitive.getLeft());
        assertArrayEquals(new Object[]{"order-1"}, singlePrimitive.getRight());

        Pair<String[], Object[]> complex = service.buildParameter(
                "{\"id\":\"order-1\",\"amount\":99}", "org.example.OrderDTO");
        assertArrayEquals(new String[]{"org.example.OrderDTO"}, complex.getLeft());
        assertEquals(1, complex.getRight().length);
        Map<?, ?> orderMap = assertInstanceOf(Map.class, complex.getRight()[0]);
        assertEquals("order-1", orderMap.get("id"));

        Pair<String[], Object[]> multi = service.buildParameter(
                "{\"name\":\"alice\",\"age\":30}", "java.lang.String,java.lang.Integer");
        assertArrayEquals(new String[]{"java.lang.String", "java.lang.Integer"}, multi.getLeft());
        assertEquals(2, multi.getRight().length);
        assertEquals("alice", multi.getRight()[0]);
        // GsonUtils deserializes integral JSON numbers as Long, so the declared java.lang.Integer is not honoured here.
        assertInstanceOf(Long.class, multi.getRight()[1]);
        assertEquals(Long.valueOf(30), multi.getRight()[1]);
    }
}
