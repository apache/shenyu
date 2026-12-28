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

package org.apache.shenyu.plugin.base.support;

import org.junit.jupiter.api.Test;
import org.springframework.web.reactive.function.client.ExchangeStrategies;

import java.util.List;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests the body inserter context defaults.
 */
class BodyInserterContextTest {

    private final BodyInserterContext context = new BodyInserterContext();

    @Test
    void testProvidesDefaultMessageWriters() {
        List<Class<?>> expectedWriters = ExchangeStrategies.withDefaults().messageWriters().stream()
                .map(Object::getClass)
                .collect(Collectors.toList());
        List<Class<?>> actualWriters = context.messageWriters().stream()
                .map(Object::getClass)
                .collect(Collectors.toList());

        assertEquals(expectedWriters, actualWriters);
    }

    @Test
    void testHasNoServerRequest() {
        assertTrue(context.serverRequest().isEmpty());
    }

    @Test
    void testProvidesEmptyImmutableHints() {
        assertTrue(context.hints().isEmpty());
        assertThrows(UnsupportedOperationException.class, () -> context.hints().put("example.hint", "value"));
    }
}
