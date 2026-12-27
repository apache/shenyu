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

package org.apache.shenyu.alert.strategy;

import com.fasterxml.jackson.databind.ObjectMapper;
import org.junit.jupiter.api.Test;

import java.io.IOException;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * Tests for robot response field mappings.
 */
class CommonRobotNotifyRespTest {

    private final ObjectMapper mapper = new ObjectMapper();

    @Test
    void testReadIndependentResponseFields() throws IOException {
        String json = "{\"errcode\":40001,\"errmsg\":\"invalid token\",\"code\":0,\"msg\":\"ok\"}";
        CommonRobotNotifyResp response = mapper.readValue(json, CommonRobotNotifyResp.class);

        assertEquals(40001, response.getErrCode());
        assertEquals("invalid token", response.getErrMsg());
        assertEquals(0, response.getCode());
        assertEquals("ok", response.getMsg());
    }

    @Test
    void testMissingGenericFieldsRemainUnset() throws IOException {
        CommonRobotNotifyResp response = mapper.readValue("{\"errcode\":0,\"errmsg\":\"ok\"}", CommonRobotNotifyResp.class);

        assertNull(response.getCode());
        assertNull(response.getMsg());
    }

    @Test
    void testWriteWireFieldNames() throws IOException {
        CommonRobotNotifyResp response = new CommonRobotNotifyResp(0, "ok", 503, "unavailable");

        assertEquals(mapper.readTree("{\"errcode\":0,\"errmsg\":\"ok\",\"code\":503,\"msg\":\"unavailable\"}"), mapper.valueToTree(response));
    }
}
