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

package org.apache.shenyu.plugin.api.utils;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.support.GenericBeanDefinition;
import org.springframework.context.ApplicationContext;
import org.springframework.context.support.GenericApplicationContext;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests dynamic bean registration and removal through the plugin API.
 */
class SpringBeanUtilsTest {

    private final SpringBeanUtils beans = SpringBeanUtils.getInstance();

    private ApplicationContext previousContext;

    private GenericApplicationContext context;

    @BeforeEach
    void setUp() {
        previousContext = beans.getApplicationContext();
        context = new GenericApplicationContext();
        context.refresh();
        beans.setApplicationContext(context);
    }

    @AfterEach
    void tearDown() {
        beans.setApplicationContext(previousContext);
        context.close();
    }

    @Test
    void testDerivedNameSupportsTypeAndClassNameLookup() {
        String className = StringBuilder.class.getName();
        String name = beans.registerBean(definition(className), getClass().getClassLoader());

        assertEquals("stringBuilder", name);
        assertTrue(beans.existBean(className));
        assertSame(beans.getBean(StringBuilder.class), beans.getBeanByClassName(className));
        assertSame(beans.getBean(StringBuilder.class), beans.getBeanByName(name));
    }

    @Test
    void testDestroyByExactNameLeavesOtherBeansOfSameTypeAvailable() {
        String className = StringBuilder.class.getName();
        beans.registerBean("first", definition(className), getClass().getClassLoader());
        beans.registerBean("second", definition(className), getClass().getClassLoader());
        Object second = beans.getBeanByName("second");
        assertTrue(beans.existBeanByName("first"));
        assertNotSame(second, beans.getBeanByName("first"));

        beans.destroyBeanByName("first");

        assertFalse(beans.existBeanByName("first"));
        assertNull(beans.getBeanByName("first"));
        assertSame(second, beans.getBeanByName("second"));
    }

    @Test
    void testDestroyByClassNameRemovesTheDerivedRegistration() {
        String className = StringBuilder.class.getName();
        beans.registerBean(definition(className), getClass().getClassLoader());

        beans.destroyBean(className);
        beans.destroyBean(className);

        assertFalse(beans.existBean(className));
        assertNull(beans.getBeanByClassName(className));
    }

    @Test
    void testRejectsDefinitionWithoutAClassName() {
        assertThrows(NullPointerException.class, () -> beans.registerBean(new GenericBeanDefinition(), getClass().getClassLoader()));
    }

    @Test
    void testFailedClassLoadingLeavesNoRegistration() {
        IllegalArgumentException error = assertThrows(IllegalArgumentException.class,
                () -> beans.registerBean("missing", definition("org.example.MissingPluginBean"), getClass().getClassLoader()));

        assertEquals(ClassNotFoundException.class, error.getCause().getClass());
        assertFalse(beans.existBeanByName("missing"));
    }

    private static GenericBeanDefinition definition(final String className) {
        GenericBeanDefinition definition = new GenericBeanDefinition();
        definition.setBeanClassName(className);
        return definition;
    }
}
