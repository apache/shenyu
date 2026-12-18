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

package org.apache.shenyu.protocol.mqtt;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;

/**
 * Reproduction probe for S04: bossGroupThreadCount is ignored by MqttServerConfiguration.
 */
public final class S04BossGroupThreadCountReproTest {

    @AfterEach
    public void tearDown() {
        MqttContext context = new MqttContext();
        context.setPort(0);
        context.setBossGroupThreadCount(0);
        context.setWorkerGroupThreadCount(0);
        context.setMaxPayloadSize(0);
        context.setUserName(null);
        context.setPassword(null);
        context.setLeakDetectorLevel(null);
    }

    @Test
    public void afterPropertiesSetShouldApplyBossGroupThreadCountToContext() {
        MqttServerConfiguration configuration = new MqttServerConfiguration();
        configuration.setBossGroupThreadCount(3);

        configuration.afterPropertiesSet();

        int actual = new MqttContext().getBossGroupThreadCount();
        assertEquals(configuration.getBossGroupThreadCount(), actual,
                "afterPropertiesSet did not copy bossGroupThreadCount into MqttContext: configured="
                        + configuration.getBossGroupThreadCount() + ", context=" + actual);
    }

    @Test
    public void hasSameRuntimeSettingsShouldCompareBossGroupThreadCount() {
        MqttServerConfiguration first = new MqttServerConfiguration();
        first.setBossGroupThreadCount(1);
        MqttServerConfiguration second = new MqttServerConfiguration();
        second.setBossGroupThreadCount(4);

        boolean same = first.hasSameRuntimeSettings(second);
        assertFalse(same, "hasSameRuntimeSettings reported equality for different bossGroupThreadCount values");
    }
}
