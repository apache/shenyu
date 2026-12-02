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

package org.apache.shenyu.admin.aspect.controller;

import org.apache.shenyu.admin.model.custom.UserInfo;
import org.apache.shenyu.admin.utils.SessionUtil;
import org.aspectj.lang.ProceedingJoinPoint;
import org.aspectj.lang.reflect.MethodSignature;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;

import java.util.Collections;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link RestControllerAspect}.
 */
public final class RestControllerAspectTest {

    private static final String STALE_VISITOR = "refused-user";

    @AfterEach
    public void tearDown() {
        SessionUtil.clean();
    }

    @Test
    public void testControllerDoesNotRunAsTheVisitorLeftOnTheThread() throws NoSuchMethodException {
        // a request refused by a permission annotation never reaches the aspect, and leaves its visitor on the thread
        SessionUtil.setLocalVisitor(UserInfo.builder().userId(STALE_VISITOR).userName(STALE_VISITOR).build());
        final ProceedingJoinPoint point = mock(ProceedingJoinPoint.class);
        final MethodSignature signature = mock(MethodSignature.class);
        when(point.getSignature()).thenReturn(signature);
        when(signature.getMethod()).thenReturn(Object.class.getMethod("toString"));
        final AtomicReference<String> visitorOfTheController = new AtomicReference<>();
        recordVisitorOnProceed(point, visitorOfTheController);

        new RestControllerAspect(Collections.emptyList()).logAround(point);

        assertNotEquals(STALE_VISITOR, visitorOfTheController.get());
    }

    private void recordVisitorOnProceed(final ProceedingJoinPoint point, final AtomicReference<String> visitor) {
        try {
            when(point.proceed()).thenAnswer(invocation -> {
                visitor.set(SessionUtil.visitorName());
                return null;
            });
        } catch (final Throwable throwable) {
            throw new IllegalStateException(throwable);
        }
    }
}
