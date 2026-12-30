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

package org.apache.shenyu.admin.discovery;

import org.apache.commons.lang3.NotImplementedException;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

@ExtendWith(MockitoExtension.class)
public class DiscoveryProcessorHolderTest {

    private DiscoveryProcessorHolder processorHolder;

    @Mock
    private DefaultDiscoveryProcessor defaultProcessor;

    @Mock
    private DiscoveryProcessor localProcessor;

    @Mock
    private APDiscoveryProcessor eurekaProcessor;

    @BeforeEach
    void setUp() {
        processorHolder = new DiscoveryProcessorHolder(defaultProcessor, localProcessor, eurekaProcessor);
    }

    @Test
    void chooseProcessor() {
        // Test the local mode selection
        assertEquals(localProcessor, processorHolder.chooseProcessor(DiscoveryMode.LOCAL.name()));

        // Test the situation of selecting other modes
        assertEquals(defaultProcessor, processorHolder.chooseProcessor(DiscoveryMode.ZOOKEEPER.name()));
        assertEquals(defaultProcessor, processorHolder.chooseProcessor(DiscoveryMode.ETCD.name()));
        assertEquals(defaultProcessor, processorHolder.chooseProcessor(DiscoveryMode.NACOS.name()));
        assertEquals(eurekaProcessor, processorHolder.chooseProcessor(DiscoveryMode.EUREKA.name()));
        assertEquals(eurekaProcessor, processorHolder.getEurekaProcessor());

        // Testing unsupported modes
        assertThrows(NotImplementedException.class, () -> processorHolder.chooseProcessor("UNKNOWN_MODE"));
    }
}
