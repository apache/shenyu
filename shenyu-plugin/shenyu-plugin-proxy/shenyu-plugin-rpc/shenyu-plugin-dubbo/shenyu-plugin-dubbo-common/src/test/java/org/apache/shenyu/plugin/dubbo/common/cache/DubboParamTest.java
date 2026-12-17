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

package org.apache.shenyu.plugin.dubbo.common.cache;

import org.apache.shenyu.common.utils.GsonUtils;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;

/**
 * Test cases for {@link DubboParam}.
 */
public final class DubboParamTest {

    @Test
    public void testAccessorsAndNestedMethodsJsonRoundTrip() {
        DubboMethodParam method = new DubboMethodParam();
        method.setName("query");
        method.setTimeout(1500);

        DubboParam param = new DubboParam();
        param.setGroup("orders");
        param.setVersion("1.0.0");
        param.setLoadbalance("random");
        param.setRetries(3);
        param.setTimeout(5000);
        param.setUrl("dubbo://127.0.0.1:20880");
        param.setSent(Boolean.FALSE);
        param.setCluster("failover");
        param.setProtocol("tri");
        param.setSerialization("hessian2");
        List<DubboMethodParam> methods = List.of(method);
        param.setMethods(methods);

        assertEquals("orders", param.getGroup());
        assertEquals("1.0.0", param.getVersion());
        assertEquals("random", param.getLoadbalance());
        assertEquals(Integer.valueOf(3), param.getRetries());
        assertEquals(Integer.valueOf(5000), param.getTimeout());
        assertEquals("dubbo://127.0.0.1:20880", param.getUrl());
        assertFalse(param.getSent());
        assertEquals("failover", param.getCluster());
        assertEquals("tri", param.getProtocol());
        assertEquals("hessian2", param.getSerialization());
        assertEquals(1, param.getMethods().size());
        assertEquals("query", param.getMethods().get(0).getName());
        assertEquals(Integer.valueOf(1500), param.getMethods().get(0).getTimeout());

        DubboParam decoded = GsonUtils.getInstance().fromJson(GsonUtils.getInstance().toJson(param), DubboParam.class);
        assertEquals("orders", decoded.getGroup());
        assertEquals("1.0.0", decoded.getVersion());
        assertEquals("tri", decoded.getProtocol());
        assertEquals("hessian2", decoded.getSerialization());
        assertEquals(1, decoded.getMethods().size());
        assertEquals("query", decoded.getMethods().get(0).getName());
    }
}
