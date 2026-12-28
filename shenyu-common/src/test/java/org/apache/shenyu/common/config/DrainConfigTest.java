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

package org.apache.shenyu.common.config;

import org.junit.jupiter.api.Test;

import java.time.Duration;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests for {@link ShenyuConfig.DrainConfig}.
 */
public final class DrainConfigTest {

    @Test
    public void testDefaults() {
        ShenyuConfig.DrainConfig config = new ShenyuConfig.DrainConfig();
        assertFalse(config.isEnabled());
        assertEquals(25_000L, config.getDeadlineMillis());
    }

    @Test
    public void testValidValues() {
        ShenyuConfig.DrainConfig config = new ShenyuConfig.DrainConfig();
        config.setEnabled(true);
        config.setDeadlineMillis(1_500L);
        assertTrue(config.isEnabled());
        assertEquals(1_500L, config.getDeadlineMillis());
    }

    @Test
    public void testInvalidDeadlinesRejected() {
        ShenyuConfig.DrainConfig config = new ShenyuConfig.DrainConfig();
        long maxMillis = Duration.ofNanos(Long.MAX_VALUE).toMillis();
        assertThrows(IllegalArgumentException.class, () -> config.setDeadlineMillis(0L));
        assertThrows(IllegalArgumentException.class, () -> config.setDeadlineMillis(-1L));
        assertThrows(IllegalArgumentException.class, () -> config.setDeadlineMillis(maxMillis + 1L));
    }
}
