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

package org.apache.shenyu.client.core.register.extractor;

import org.apache.shenyu.client.core.register.ApiBean;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationContext;

import java.lang.annotation.ElementType;
import java.lang.annotation.Retention;
import java.lang.annotation.RetentionPolicy;
import java.lang.annotation.Target;
import java.lang.reflect.Method;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link BaseAnnotationApiBeansExtractor}.
 */
public final class BaseAnnotationApiBeansExtractorTest {

    private static final String CLIENT_NAME = "http";

    private final ApplicationContext applicationContext = mock(ApplicationContext.class);

    @Test
    public void testSupportedAnnotationsAreEmptyByDefault() {
        TestAnnotationExtractor extractor = new TestAnnotationExtractor();
        assertTrue(extractor.supportedApiAnnotations().isEmpty());
        assertTrue(extractor.supportedApiDefinitionAnnotations().isEmpty());
    }

    @Test
    public void testAddSupportedAnnotations() {
        TestAnnotationExtractor extractor = new TestAnnotationExtractor();
        extractor.addSupportedApiAnnotations(Marker.class);
        extractor.addSupportedApiAnnotations(OtherMarker.class);
        extractor.addSupportedApiDefinitionAnnotations(MethodMarker.class);

        assertEquals(2, extractor.supportedApiAnnotations().size());
        assertTrue(extractor.supportedApiAnnotations().contains(Marker.class));
        assertTrue(extractor.supportedApiAnnotations().contains(OtherMarker.class));
        assertEquals(1, extractor.supportedApiDefinitionAnnotations().size());
        assertTrue(extractor.supportedApiDefinitionAnnotations().contains(MethodMarker.class));
    }

    @Test
    public void testExtractSupportBeansCollectsBeansOfEverySupportedAnnotation() {
        TestAnnotationExtractor extractor = new TestAnnotationExtractor();
        extractor.addSupportedApiAnnotations(Marker.class);
        extractor.addSupportedApiAnnotations(OtherMarker.class);
        AnnotatedService service = new AnnotatedService();
        Map<String, Object> markerBeans = Collections.singletonMap("service", service);
        Map<String, Object> otherBeans = Collections.singletonMap("otherService", new AnnotatedService());
        when(applicationContext.getBeansWithAnnotation(Marker.class)).thenReturn(markerBeans);
        when(applicationContext.getBeansWithAnnotation(OtherMarker.class)).thenReturn(otherBeans);

        Map<String, Object> supportBeans = extractor.extractSupportBeans(applicationContext);

        assertEquals(2, supportBeans.size());
        assertSame(service, supportBeans.get("service"));
        assertSame(otherBeans.get("otherService"), supportBeans.get("otherService"));
    }

    @Test
    public void testExtractSupportBeansDeduplicatesIdenticalEntries() {
        TestAnnotationExtractor extractor = new TestAnnotationExtractor();
        extractor.addSupportedApiAnnotations(Marker.class);
        extractor.addSupportedApiAnnotations(OtherMarker.class);
        AnnotatedService service = new AnnotatedService();
        Map<String, Object> beans = Collections.singletonMap("service", service);
        when(applicationContext.getBeansWithAnnotation(Marker.class)).thenReturn(beans);
        when(applicationContext.getBeansWithAnnotation(OtherMarker.class)).thenReturn(beans);

        Map<String, Object> supportBeans = extractor.extractSupportBeans(applicationContext);

        assertEquals(1, supportBeans.size());
        assertSame(service, supportBeans.get("service"));
    }

    @Test
    public void testExtractSupportMethodsKeepsOnlyAnnotatedMethods() {
        TestAnnotationExtractor extractor = new TestAnnotationExtractor();
        extractor.addSupportedApiDefinitionAnnotations(MethodMarker.class);

        List<Method> methods = extractor.extractSupportMethods(new AnnotatedService(), applicationContext);

        assertEquals(1, methods.size());
        assertEquals("annotated", methods.get(0).getName());
    }

    @Test
    public void testExtractSupportMethodsWithoutSupportedAnnotationReturnsNoMethod() {
        TestAnnotationExtractor extractor = new TestAnnotationExtractor();

        List<Method> methods = extractor.extractSupportMethods(new AnnotatedService(), applicationContext);

        assertTrue(methods.isEmpty());
    }

    @Test
    public void testExtractBuildsApiBeanWithAnnotatedDefinitionsOnly() {
        TestAnnotationExtractor extractor = new TestAnnotationExtractor();
        extractor.addSupportedApiAnnotations(Marker.class);
        extractor.addSupportedApiDefinitionAnnotations(MethodMarker.class);
        AnnotatedService service = new AnnotatedService();
        Map<String, Object> beans = new LinkedHashMap<>();
        beans.put("service", service);
        when(applicationContext.getBeansWithAnnotation(Marker.class)).thenReturn(beans);

        List<ApiBean> apiBeans = extractor.extract(applicationContext);

        assertEquals(1, apiBeans.size());
        ApiBean apiBean = apiBeans.get(0);
        assertEquals(CLIENT_NAME, apiBean.getClientName());
        assertEquals("service", apiBean.getBeanName());
        assertSame(service, apiBean.getBeanInstance());
        assertEquals(1, apiBean.getApiDefinitions().size());
        assertEquals("annotated", apiBean.getApiDefinitions().get(0).getApiMethodName());
    }

    @Test
    public void testExtractWithoutSupportedApiAnnotationsReturnsEmptyList() {
        TestAnnotationExtractor extractor = new TestAnnotationExtractor();

        assertTrue(extractor.extract(applicationContext).isEmpty());
    }

    private static final class TestAnnotationExtractor extends BaseAnnotationApiBeansExtractor {

        @Override
        public String clientName() {
            return CLIENT_NAME;
        }
    }

    @Retention(RetentionPolicy.RUNTIME)
    @Target(ElementType.TYPE)
    private @interface Marker {
    }

    @Retention(RetentionPolicy.RUNTIME)
    @Target(ElementType.TYPE)
    private @interface OtherMarker {
    }

    @Retention(RetentionPolicy.RUNTIME)
    @Target(ElementType.METHOD)
    private @interface MethodMarker {
    }

    private static final class AnnotatedService {

        @MethodMarker
        void annotated() {
        }

        void plain() {
        }
    }
}
