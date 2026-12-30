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

import org.apache.shenyu.client.apidocs.annotations.ApiDoc;
import org.apache.shenyu.client.core.register.ApiBean;
import org.apache.shenyu.register.common.dto.ApiDocRegisterDTO;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.lang.reflect.Method;
import java.util.Collections;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link ApiDocProcessorImpl}.
 */
public final class ApiDocProcessorImplTest {

    private static final String DESC = "desc";

    private static final String TAGS = "tags";

    private ApiDocProcessorImpl processor;

    @BeforeEach
    public void setUp() {
        processor = new ApiDocProcessorImpl();
    }

    @Test
    public void testMatchAnnotation() {
        assertSame(ApiDoc.class, processor.matchAnnotation());
    }

    @Test
    public void testSupportedRegisterDataType() {
        List<Class<?>> supported = processor.supportedRegisterDataType();
        assertEquals(1, supported.size());
        assertTrue(supported.contains(ApiDocRegisterDTO.class));
    }

    @Test
    public void testProcessApiBeanWithAnnotation() {
        ApiBean apiBean = new ApiBean("http", "annotatedService", new AnnotatedService());
        ApiDoc annotation = AnnotatedService.class.getAnnotation(ApiDoc.class);

        processor.process(apiBean, annotation);

        assertEquals("bean desc", apiBean.getPropertiesValue(DESC));
        assertEquals("tag1,tag2", apiBean.getPropertiesValue(TAGS));
        assertEquals(ApiBean.Status.REGISTRABLE_API, apiBean.getStatus());
    }

    @Test
    public void testProcessDefinitionWithAnnotation() throws NoSuchMethodException {
        Method method = AnnotatedService.class.getDeclaredMethod("call");
        ApiBean.ApiDefinition definition = new ApiBean.ApiDefinition(method);
        ApiDoc annotation = method.getAnnotation(ApiDoc.class);

        processor.process(definition, annotation);

        assertEquals("method desc", definition.getPropertiesValue(DESC));
        assertEquals("tag3", definition.getPropertiesValue(TAGS));
        assertEquals(ApiBean.Status.REGISTRABLE, definition.getStatus());
    }

    @Test
    public void testProcessApiBeanAppliesBeanAndDefinitionAnnotations() throws NoSuchMethodException {
        Method method = AnnotatedService.class.getDeclaredMethod("call");
        ApiBean.ApiDefinition definition = new ApiBean.ApiDefinition(method);
        ApiBean apiBean = new ApiBean("http", "annotatedService", new AnnotatedService(), Collections.singletonList(definition));

        processor.process(apiBean);

        assertEquals(ApiBean.Status.REGISTRABLE_API, apiBean.getStatus());
        assertEquals(ApiBean.Status.REGISTRABLE, definition.getStatus());
        assertEquals("bean desc", apiBean.getPropertiesValue(DESC));
        assertEquals("method desc", definition.getPropertiesValue(DESC));
    }

    @Test
    public void testProcessApiBeanWithoutAnnotationKeepsInitialState() throws NoSuchMethodException {
        Method method = PlainService.class.getDeclaredMethod("call");
        ApiBean.ApiDefinition definition = new ApiBean.ApiDefinition(method);
        ApiBean apiBean = new ApiBean("http", "plainService", new PlainService(), Collections.singletonList(definition));

        processor.process(apiBean);

        assertEquals(ApiBean.Status.INIT, apiBean.getStatus());
        assertEquals(ApiBean.Status.INIT, definition.getStatus());
        assertNull(apiBean.getPropertiesValue(DESC));
        assertNull(definition.getPropertiesValue(DESC));
    }

    @ApiDoc(desc = "bean desc", tags = {"tag1", "tag2"})
    private static final class AnnotatedService {

        @ApiDoc(desc = "method desc", tags = {"tag3"})
        void call() {
        }
    }

    private static final class PlainService {

        void call() {
        }
    }
}
