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
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link MqttServerConfiguration}.
 */
public final class MqttServerConfigurationTest {

    private static final int CONFIGURED_BOSS_GROUP_THREAD_COUNT = 3;

    private static final int DIFFERENT_BOSS_GROUP_THREAD_COUNT = 4;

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
        configuration.setBossGroupThreadCount(CONFIGURED_BOSS_GROUP_THREAD_COUNT);

        configuration.afterPropertiesSet();

        int actual = new MqttContext().getBossGroupThreadCount();
        assertEquals(CONFIGURED_BOSS_GROUP_THREAD_COUNT, actual,
                "afterPropertiesSet did not copy bossGroupThreadCount into MqttContext: configured="
                        + CONFIGURED_BOSS_GROUP_THREAD_COUNT + ", context=" + actual);
    }

    @Test
    public void hasSameRuntimeSettingsShouldCompareBossGroupThreadCount() {
        MqttServerConfiguration first = new MqttServerConfiguration();
        first.setBossGroupThreadCount(CONFIGURED_BOSS_GROUP_THREAD_COUNT);
        MqttServerConfiguration second = new MqttServerConfiguration();
        second.setBossGroupThreadCount(DIFFERENT_BOSS_GROUP_THREAD_COUNT);

        assertFalse(first.hasSameRuntimeSettings(second),
                "hasSameRuntimeSettings reported equality for different bossGroupThreadCount values");

        second.setBossGroupThreadCount(CONFIGURED_BOSS_GROUP_THREAD_COUNT);
        assertTrue(first.hasSameRuntimeSettings(second),
                "hasSameRuntimeSettings reported inequality for equal bossGroupThreadCount values");
    }

    @Test
    public void testApplyEffectiveSettingsToContext() {
        MqttServerConfiguration configuration = new MqttServerConfiguration();
        configuration.setPort(1883);
        configuration.setMaxPayloadSize(4096);
        configuration.setWorkerGroupThreadCount(3);
        configuration.setUserName("client");
        configuration.setPassword("secret");
        configuration.setEncryptPassword(true);
        configuration.setEncryptMode("MD5");
        configuration.setLeakDetectorLevel("ADVANCED");

        configuration.afterPropertiesSet();

        MqttContext context = new MqttContext();
        assertEquals(1883, context.getPort());
        assertEquals(4096, context.getMaxPayloadSize());
        assertEquals(3, context.getWorkerGroupThreadCount());
        assertEquals("client", context.getUserName());
        assertEquals("5ebe2294ecd0e0f08eab7690d2a6ee69", context.getPassword());
        assertEquals("ADVANCED", context.getLeakDetectorLevel());
    }

    @Test
    public void testEncryptionChangesEffectivePasswordOnlyWhenEnabledAndSupported() {
        MqttServerConfiguration current = new MqttServerConfiguration();
        MqttServerConfiguration update = new MqttServerConfiguration();
        update.setEncryptMode("MD5");
        assertTrue(current.hasSameRuntimeSettings(update));

        update.setEncryptPassword(true);
        assertFalse(current.hasSameRuntimeSettings(update));
        assertFalse(update.hasSameRuntimeSettings(current));

        update.setEncryptMode("unknown");
        assertTrue(current.hasSameRuntimeSettings(update));
    }

    @Test
    public void testCompareMissingLeakDetectorLevels() {
        MqttServerConfiguration current = new MqttServerConfiguration();
        MqttServerConfiguration update = new MqttServerConfiguration();
        assertFalse(current.hasSameRuntimeSettings(null));

        update.setLeakDetectorLevel(null);
        assertFalse(current.hasSameRuntimeSettings(update));
        assertFalse(update.hasSameRuntimeSettings(current));

        current.setLeakDetectorLevel(null);
        assertTrue(current.hasSameRuntimeSettings(update));
    }

    @Test
    public void testCompareUnsetCredentials() {
        MqttServerConfiguration current = new MqttServerConfiguration();
        MqttServerConfiguration update = new MqttServerConfiguration();
        current.setUserName(null);
        current.setPassword(null);
        update.setUserName(null);
        assertFalse(current.hasSameRuntimeSettings(update));

        update.setPassword(null);
        assertTrue(current.hasSameRuntimeSettings(update));

        update.setUserName("");
        assertFalse(current.hasSameRuntimeSettings(update));
    }
}
