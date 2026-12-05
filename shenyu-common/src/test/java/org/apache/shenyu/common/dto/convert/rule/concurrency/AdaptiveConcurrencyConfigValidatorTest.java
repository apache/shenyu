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

package org.apache.shenyu.common.dto.convert.rule.concurrency;

import com.google.gson.JsonElement;
import com.google.gson.JsonParser;
import org.apache.shenyu.common.utils.GsonUtils;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests for {@link AdaptiveConcurrencyConfig} and {@link AdaptiveConcurrencyConfigValidator}.
 */
public final class AdaptiveConcurrencyConfigValidatorTest {

    @Test
    void testNullAndJsonNullAreAccepted() {
        AdaptiveConcurrencyConfigValidator.validateJson(null);
        AdaptiveConcurrencyConfigValidator.validateJson(JsonParser.parseString("null"));
        AdaptiveConcurrencyConfigValidator.validate(null);
    }

    @Test
    void testValidObserveAndEnforceConfigurations() {
        String json = "{\"mode\":\"OBSERVE\",\"group\":\"orders-api\","
                + "\"minLimit\":5,\"maxLimit\":100,\"initialLimit\":25,\"samplingIntervalMillis\":500,"
                + "\"minSamples\":10,\"probeIntervalWindows\":0,\"alpha\":2,\"beta\":5,\"backoffRatio\":0.75,"
                + "\"dropRatioThreshold\":0.1,\"rejectStatusCode\":429}";
        AdaptiveConcurrencyConfig config = parseAndValidate(json);
        assertEquals(AdaptiveConcurrencyConfig.Mode.OBSERVE, config.resolveMode());
        assertEquals("orders-api", config.getGroup());
        assertEquals(5, config.getMinLimit());
        assertEquals(100, config.getMaxLimit());
        assertEquals(25, config.resolveInitialLimit());
        assertEquals(0, config.getProbeIntervalWindows());
        assertEquals(429, config.getRejectStatusCode());
        assertTrue(config.isUsable());
    }

    @Test
    void testDisabledConfigSkipsSemanticValidation() {
        AdaptiveConcurrencyConfig config = parseAndValidate("{\"mode\":\"DISABLED\",\"minLimit\":0,\"maxLimit\":0}");
        assertFalse(config.isUsable());
    }

    @Test
    void testRejectsInvalidJsonTypesBeforeCoercion() {
        assertThrows(IllegalArgumentException.class,
                () -> AdaptiveConcurrencyConfigValidator.validateJson(JsonParser.parseString("\"invalid\"")));
        assertThrows(IllegalArgumentException.class,
                () -> AdaptiveConcurrencyConfigValidator.validateJson(JsonParser.parseString("{\"minLimit\":\"10\"}")));
        assertThrows(IllegalArgumentException.class,
                () -> AdaptiveConcurrencyConfigValidator.validateJson(JsonParser.parseString("{\"minLimit\":1.5}")));
        assertThrows(IllegalArgumentException.class,
                () -> AdaptiveConcurrencyConfigValidator.validateJson(JsonParser.parseString("{\"probeIntervalWindows\":\"300\"}")));
        assertThrows(IllegalArgumentException.class,
                () -> AdaptiveConcurrencyConfigValidator.validateJson(JsonParser.parseString("{\"probeIntervalWindows\":300.5}")));
        assertThrows(IllegalArgumentException.class,
                () -> AdaptiveConcurrencyConfigValidator.validateJson(JsonParser.parseString("{\"backoffRatio\":\"0.8\"}")));
        assertThrows(IllegalArgumentException.class,
                () -> AdaptiveConcurrencyConfigValidator.validateJson(JsonParser.parseString("{\"mode\":123}")));
    }

    @Test
    void testRejectsInvalidSemanticValues() {
        assertThrows(IllegalArgumentException.class, () -> parseAndValidate("{\"mode\":\"INVALID\"}"));
        assertThrows(IllegalArgumentException.class, () -> parseAndValidate("{\"mode\":\"ENFORCE\",\"minLimit\":0}"));
        assertThrows(IllegalArgumentException.class,
                () -> parseAndValidate("{\"mode\":\"ENFORCE\",\"minLimit\":20,\"maxLimit\":10}"));
        assertThrows(IllegalArgumentException.class,
                () -> parseAndValidate("{\"mode\":\"ENFORCE\",\"minLimit\":10,\"maxLimit\":20,\"initialLimit\":25}"));
        assertThrows(IllegalArgumentException.class,
                () -> parseAndValidate("{\"mode\":\"ENFORCE\",\"samplingIntervalMillis\":50}"));
        assertThrows(IllegalArgumentException.class,
                () -> parseAndValidate("{\"mode\":\"ENFORCE\",\"probeIntervalWindows\":-1}"));
        assertThrows(IllegalArgumentException.class,
                () -> parseAndValidate("{\"mode\":\"ENFORCE\",\"probeIntervalWindows\":100001}"));
        assertThrows(IllegalArgumentException.class,
                () -> parseAndValidate("{\"mode\":\"ENFORCE\",\"alpha\":6,\"beta\":3}"));
        assertThrows(IllegalArgumentException.class,
                () -> parseAndValidate("{\"mode\":\"ENFORCE\",\"backoffRatio\":1.0}"));
        assertThrows(IllegalArgumentException.class,
                () -> parseAndValidate("{\"mode\":\"ENFORCE\",\"dropRatioThreshold\":0.0}"));
        assertThrows(IllegalArgumentException.class,
                () -> parseAndValidate("{\"mode\":\"ENFORCE\",\"rejectStatusCode\":500}"));
        assertThrows(IllegalArgumentException.class,
                () -> parseAndValidate("{\"mode\":\"ENFORCE\",\"group\":\"bad group!\"}"));
        assertThrows(IllegalArgumentException.class,
                () -> parseAndValidate("{\"mode\":\"ENFORCE\",\"group\":\"__overflow__\"}"));
    }

    private static AdaptiveConcurrencyConfig parseAndValidate(final String json) {
        JsonElement element = JsonParser.parseString(json);
        AdaptiveConcurrencyConfigValidator.validateJson(element);
        AdaptiveConcurrencyConfig config = GsonUtils.getInstance().fromJson(element, AdaptiveConcurrencyConfig.class);
        AdaptiveConcurrencyConfigValidator.validate(config);
        return config;
    }
}
