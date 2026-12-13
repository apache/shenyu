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

package org.apache.shenyu.client.core.register.matcher;

import org.apache.shenyu.client.core.register.ApiBean;
import org.junit.jupiter.api.Test;

import java.lang.reflect.Method;
import java.util.Collections;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link ApiDefinitionMatcher}.
 */
public final class ApiDefinitionMatcherTest {

    private static final String CLIENT_NAME = "http";

    @Test
    public void testMatch() throws NoSuchMethodException {
        ApiDefinitionMatcher matcher = toStringMatcher();
        assertTrue(matcher.match(newDefinition("toString")));
        assertFalse(matcher.match(newDefinition("hashCode")));
    }

    @Test
    public void testAnd() throws NoSuchMethodException {
        ApiDefinitionMatcher methodMatcher = toStringMatcher();
        ApiDefinitionMatcher clientMatcher = new ApiDefinitionMatcher() {
            @Override
            public boolean match(final ApiBean.ApiDefinition element) {
                return CLIENT_NAME.equals(element.getApiBean().getClientName());
            }
        };
        assertTrue(methodMatcher.and(clientMatcher).match(newDefinition("toString")));
        assertFalse(methodMatcher.and(clientMatcher).match(newDefinition("hashCode")));
    }

    @Test
    public void testOr() throws NoSuchMethodException {
        ApiDefinitionMatcher methodMatcher = toStringMatcher();
        ApiDefinitionMatcher clientMatcher = new ApiDefinitionMatcher() {
            @Override
            public boolean match(final ApiBean.ApiDefinition element) {
                return CLIENT_NAME.equals(element.getApiBean().getClientName());
            }
        };
        assertTrue(methodMatcher.or(clientMatcher).match(newDefinition(CLIENT_NAME, "hashCode")));
        assertTrue(methodMatcher.or(clientMatcher).match(newDefinition("dubbo", "toString")));
        assertFalse(methodMatcher.or(clientMatcher).match(newDefinition("dubbo", "hashCode")));
    }

    @Test
    public void testNegateAndNot() throws NoSuchMethodException {
        ApiDefinitionMatcher matcher = toStringMatcher();
        assertFalse(matcher.negate().match(newDefinition("toString")));
        assertTrue(matcher.negate().match(newDefinition("hashCode")));
        assertTrue(Matcher.not(matcher).match(newDefinition("hashCode")));
    }

    @Test
    public void testShortCircuitAndNullChecks() throws NoSuchMethodException {
        ApiDefinitionMatcher methodMatcher = toStringMatcher();
        AtomicBoolean invoked = new AtomicBoolean(false);
        ApiDefinitionMatcher probe = new ApiDefinitionMatcher() {
            @Override
            public boolean match(final ApiBean.ApiDefinition element) {
                invoked.set(true);
                return true;
            }
        };

        assertFalse(methodMatcher.and(probe).match(newDefinition("hashCode")));
        assertFalse(invoked.get());

        assertTrue(methodMatcher.or(probe).match(newDefinition("toString")));
        assertFalse(invoked.get());

        assertThrows(NullPointerException.class, () -> methodMatcher.and(null));
        assertThrows(NullPointerException.class, () -> methodMatcher.or(null));
        assertThrows(NullPointerException.class, () -> Matcher.not(null));
    }

    private static ApiDefinitionMatcher toStringMatcher() {
        return new ApiDefinitionMatcher() {
            @Override
            public boolean match(final ApiBean.ApiDefinition element) {
                return "toString".equals(element.getApiMethodName());
            }
        };
    }

    private static ApiBean.ApiDefinition newDefinition(final String methodName) throws NoSuchMethodException {
        return newDefinition(CLIENT_NAME, methodName);
    }

    private static ApiBean.ApiDefinition newDefinition(final String clientName, final String methodName) throws NoSuchMethodException {
        Method method = Object.class.getDeclaredMethod(methodName);
        ApiBean.ApiDefinition definition = new ApiBean.ApiDefinition(method);
        new ApiBean(clientName, "testBean", new Object(), Collections.singletonList(definition));
        return definition;
    }
}
