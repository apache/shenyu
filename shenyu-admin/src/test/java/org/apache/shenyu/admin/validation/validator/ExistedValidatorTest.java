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

package org.apache.shenyu.admin.validation.validator;

import jakarta.validation.ConstraintValidatorContext;
import org.apache.shenyu.admin.spring.SpringBeanUtils;
import org.apache.shenyu.admin.validation.ExistProvider;
import org.apache.shenyu.admin.validation.annotation.Existed;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ConfigurableApplicationContext;

import java.io.Serializable;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Unit tests for {@link ExistedValidator}.
 */
public final class ExistedValidatorTest {

    private ConfigurableApplicationContext applicationContext;

    private ConstraintValidatorContext context;

    @BeforeEach
    public void setUp() {
        applicationContext = mock(ConfigurableApplicationContext.class);
        context = mock(ConstraintValidatorContext.class);
        SpringBeanUtils.getInstance().setApplicationContext(applicationContext);
    }

    @AfterEach
    public void tearDown() {
        SpringBeanUtils.getInstance().setApplicationContext(null);
    }

    @Test
    public void testNullOfIgnoreAllowsNullWithoutCallingProvider() {
        Existed annotation = mockAnnotation(TestExistProvider.class, true, false, Existed.EXISTED);
        TestExistProvider provider = mock(TestExistProvider.class);
        ExistedValidator validator = new ExistedValidator();
        validator.initialize(annotation);

        assertTrue(validator.isValid(null, context));
        verifyNoInteractions(provider, applicationContext);
    }

    @Test
    public void testDefaultExistedAndReverseBehavior() {
        TestExistProvider provider = mock(TestExistProvider.class);
        when(applicationContext.getBean(TestExistProvider.class)).thenReturn(provider);
        when(provider.existed("id-1")).thenReturn(Boolean.TRUE);
        when(provider.existed("id-2")).thenReturn(Boolean.FALSE);

        ExistedValidator validator = new ExistedValidator();
        validator.initialize(mockAnnotation(TestExistProvider.class, false, false, Existed.EXISTED));
        assertTrue(validator.isValid("id-1", context));
        assertFalse(validator.isValid("id-2", context));

        ExistedValidator reversedValidator = new ExistedValidator();
        reversedValidator.initialize(mockAnnotation(TestExistProvider.class, false, true, Existed.EXISTED));
        assertFalse(reversedValidator.isValid("id-1", context));
        assertTrue(reversedValidator.isValid("id-2", context));
    }

    @Test
    public void testCustomProviderMethodNameInvocation() {
        TestExistProvider provider = mock(TestExistProvider.class);
        when(applicationContext.getBean(TestExistProvider.class)).thenReturn(provider);
        when(provider.customExists("key-1")).thenReturn(Boolean.TRUE);

        ExistedValidator validator = new ExistedValidator();
        validator.initialize(mockAnnotation(TestExistProvider.class, false, false, "customExists"));

        assertTrue(validator.isValid("key-1", context));
        verify(provider).customExists("key-1");
    }

    @Test
    public void testNullProviderClassThrows() {
        Existed annotation = mockAnnotation(null, false, false, Existed.EXISTED);
        ExistedValidator validator = new ExistedValidator();
        validator.initialize(annotation);
        assertThrows(RuntimeException.class, () -> validator.isValid("id-1", context));
    }

    private Existed mockAnnotation(final Class<? extends ExistProvider> providerClass,
                                   final boolean nullOfIgnore,
                                   final boolean reverse,
                                   final String methodName) {
        Existed annotation = mock(Existed.class);
        when(annotation.provider()).thenAnswer(inv -> providerClass);
        when(annotation.nullOfIgnore()).thenReturn(nullOfIgnore);
        when(annotation.reverse()).thenReturn(reverse);
        when(annotation.providerMethodName()).thenReturn(methodName);
        return annotation;
    }

    public interface TestExistProvider extends ExistProvider {

        /**
         * Custom lookup method exercised via reflection.
         *
         * @param key lookup key
         * @return true when present
         */
        Boolean customExists(Serializable key);
    }
}
