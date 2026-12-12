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

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link DubboMethodParam}.
 */
public final class DubboMethodParamTest {

    @Test
    public void testAccessorsAndJsonRoundTrip() {
        DubboMethodParam param = new DubboMethodParam();
        assertNull(param.getName());
        assertNull(param.getLoadbalance());
        assertNull(param.getRetries());
        assertNull(param.getTimeout());
        assertNull(param.getSent());

        param.setName("findById");
        param.setLoadbalance("roundrobin");
        param.setRetries(2);
        param.setTimeout(3000);
        param.setSent(Boolean.TRUE);

        assertEquals("findById", param.getName());
        assertEquals("roundrobin", param.getLoadbalance());
        assertEquals(Integer.valueOf(2), param.getRetries());
        assertEquals(Integer.valueOf(3000), param.getTimeout());
        assertTrue(param.getSent());

        String json = GsonUtils.getInstance().toJson(param);
        DubboMethodParam decoded = GsonUtils.getInstance().fromJson(json, DubboMethodParam.class);
        assertEquals("findById", decoded.getName());
        assertEquals("roundrobin", decoded.getLoadbalance());
        assertEquals(Integer.valueOf(2), decoded.getRetries());
        assertEquals(Integer.valueOf(3000), decoded.getTimeout());
        assertTrue(decoded.getSent());
    }
}
