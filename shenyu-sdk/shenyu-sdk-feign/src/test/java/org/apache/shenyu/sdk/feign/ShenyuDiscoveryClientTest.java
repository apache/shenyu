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

package org.apache.shenyu.sdk.feign;

import org.apache.shenyu.registry.api.config.RegisterConfig;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.cloud.client.ServiceInstance;

import java.util.Properties;

import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * Tests for local gateway discovery.
 */
class ShenyuDiscoveryClientTest {

    @ParameterizedTest
    @ValueSource(strings = {" 127.0.0.1:9195 ", " http://127.0.0.1:9195 ", " , 127.0.0.1:9195 , "})
    void testGetInstanceWithWhitespaceInLocalServerList(final String servers) {
        ShenyuDiscoveryClient client = new ShenyuDiscoveryClient(new RegisterConfig("local", servers, new Properties()));

        ServiceInstance instance = client.getInstance("gateway");

        assertEquals("127.0.0.1", instance.getHost());
        assertEquals(9195, instance.getPort());
    }
}
