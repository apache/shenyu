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

import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link ApiBeanMatcher}.
 */
public final class ApiBeanMatcherTest {

    private static final String HTTP_CLIENT = "http";

    private static final String DUBBO_CLIENT = "dubbo";

    @Test
    public void testMatch() {
        ApiBeanMatcher matcher = httpClientMatcher();
        assertTrue(matcher.match(newApiBean(HTTP_CLIENT)));
        assertFalse(matcher.match(newApiBean(DUBBO_CLIENT)));
    }

    @Test
    public void testAnd() {
        ApiBeanMatcher httpMatcher = httpClientMatcher();
        ApiBeanMatcher beanNameMatcher = new ApiBeanMatcher() {
            @Override
            public boolean match(final ApiBean element) {
                return "testBean".equals(element.getBeanName());
            }
        };
        assertTrue(httpMatcher.and(beanNameMatcher).match(newApiBean(HTTP_CLIENT)));
        assertFalse(httpMatcher.and(beanNameMatcher).match(newApiBean(DUBBO_CLIENT)));
    }

    @Test
    public void testOr() {
        ApiBeanMatcher httpMatcher = httpClientMatcher();
        ApiBeanMatcher dubboMatcher = new ApiBeanMatcher() {
            @Override
            public boolean match(final ApiBean element) {
                return DUBBO_CLIENT.equals(element.getClientName());
            }
        };
        assertTrue(httpMatcher.or(dubboMatcher).match(newApiBean(HTTP_CLIENT)));
        assertTrue(httpMatcher.or(dubboMatcher).match(newApiBean(DUBBO_CLIENT)));
        assertFalse(httpMatcher.or(dubboMatcher).match(newApiBean("grpc")));
    }

    @Test
    public void testNegateAndNot() {
        ApiBeanMatcher matcher = httpClientMatcher();
        assertFalse(matcher.negate().match(newApiBean(HTTP_CLIENT)));
        assertTrue(matcher.negate().match(newApiBean(DUBBO_CLIENT)));
        assertTrue(Matcher.not(matcher).match(newApiBean(DUBBO_CLIENT)));
    }

    @Test
    public void testShortCircuitAndNullChecks() {
        ApiBeanMatcher httpMatcher = httpClientMatcher();
        AtomicBoolean invoked = new AtomicBoolean(false);
        ApiBeanMatcher probe = new ApiBeanMatcher() {
            @Override
            public boolean match(final ApiBean element) {
                invoked.set(true);
                return true;
            }
        };

        assertFalse(httpMatcher.and(probe).match(newApiBean(DUBBO_CLIENT)));
        assertFalse(invoked.get());

        assertTrue(httpMatcher.or(probe).match(newApiBean(HTTP_CLIENT)));
        assertFalse(invoked.get());

        assertThrows(NullPointerException.class, () -> httpMatcher.and(null));
        assertThrows(NullPointerException.class, () -> httpMatcher.or(null));
        assertThrows(NullPointerException.class, () -> Matcher.not(null));
    }

    private static ApiBeanMatcher httpClientMatcher() {
        return new ApiBeanMatcher() {
            @Override
            public boolean match(final ApiBean element) {
                return HTTP_CLIENT.equals(element.getClientName());
            }
        };
    }

    private static ApiBean newApiBean(final String clientName) {
        return new ApiBean(clientName, "testBean", new Object());
    }
}
