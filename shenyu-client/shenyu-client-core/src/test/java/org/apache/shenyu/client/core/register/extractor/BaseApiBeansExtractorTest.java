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
import org.apache.shenyu.client.core.register.matcher.ExtractorProcessor;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationContext;
import org.springframework.util.ReflectionUtils;

import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;

/**
 * Test cases for {@link BaseApiBeansExtractor}.
 */
public final class BaseApiBeansExtractorTest {

    private static final String CLIENT_NAME = "http";

    private static final String BEAN_NAME = "firstBean";

    private final ApplicationContext applicationContext = mock(ApplicationContext.class);

    @Test
    public void testExtractWithoutSupportBeansReturnsEmptyList() {
        BaseApiBeansExtractor extractor = new TestExtractor(CLIENT_NAME, null);
        assertTrue(extractor.extract(applicationContext).isEmpty());
    }

    @Test
    public void testExtractBuildsApiBeanForEverySupportBean() {
        FirstService firstService = new FirstService();
        SecondService secondService = new SecondService();
        Map<String, Object> supportBeans = new LinkedHashMap<>();
        supportBeans.put(BEAN_NAME, firstService);
        supportBeans.put("secondBean", secondService);

        List<ApiBean> apiBeans = new TestExtractor(CLIENT_NAME, supportBeans).extract(applicationContext);

        assertEquals(2, apiBeans.size());
        ApiBean first = apiBeans.get(0);
        assertEquals(CLIENT_NAME, first.getClientName());
        assertEquals(BEAN_NAME, first.getBeanName());
        assertSame(firstService, first.getBeanInstance());
        assertEquals(declaredMethodCount(FirstService.class), first.getApiDefinitions().size());
        assertEquals(declaredMethodCount(SecondService.class), apiBeans.get(1).getApiDefinitions().size());
    }

    @Test
    public void testExtractedDefinitionsAreBoundToApiBean() {
        Map<String, Object> supportBeans = Collections.singletonMap(BEAN_NAME, new FirstService());

        List<ApiBean> apiBeans = new TestExtractor(CLIENT_NAME, supportBeans).extract(applicationContext);

        ApiBean apiBean = apiBeans.get(0);
        List<String> methodNames = methodNames(apiBean);
        assertTrue(methodNames.contains("first"));
        assertTrue(methodNames.contains("second"));
        for (ApiBean.ApiDefinition definition : apiBean.getApiDefinitions()) {
            assertSame(apiBean, definition.getApiBean());
            assertEquals(definition.getApiMethodName(), definition.getMethodPath());
        }
    }

    @Test
    public void testBeanWithoutDefinitionsIsFilteredOut() {
        Map<String, Object> supportBeans = Collections.singletonMap(BEAN_NAME, new FirstService());

        List<ApiBean> apiBeans = new NoMethodExtractor(CLIENT_NAME, supportBeans).extract(applicationContext);

        assertTrue(apiBeans.isEmpty());
    }

    @Test
    public void testApiPostFilterCanRejectApiBean() {
        Map<String, Object> supportBeans = Collections.singletonMap(BEAN_NAME, new FirstService());

        List<ApiBean> apiBeans = new RejectingExtractor(CLIENT_NAME, supportBeans).extract(applicationContext);

        assertTrue(apiBeans.isEmpty());
    }

    @Test
    public void testNullDefinitionsAreFilteredOut() {
        Map<String, Object> supportBeans = Collections.singletonMap(BEAN_NAME, new FirstService());

        List<ApiBean> apiBeans = new NullDefinitionExtractor(CLIENT_NAME, supportBeans).extract(applicationContext);

        assertEquals(1, apiBeans.size());
        ApiBean apiBean = apiBeans.get(0);
        assertEquals(declaredMethodCount(FirstService.class) - 1, apiBean.getApiDefinitions().size());
        List<String> methodNames = methodNames(apiBean);
        assertFalse(methodNames.contains("first"));
        assertTrue(methodNames.contains("second"));
    }

    @Test
    public void testAddExtractorProcessorOnlyAppliesSupportedClients() {
        Map<String, Object> supportBeans = Collections.singletonMap(BEAN_NAME, new FirstService());
        TestExtractor extractor = new TestExtractor(CLIENT_NAME, supportBeans);
        RecordingProcessor supported = new RecordingProcessor(Collections.singletonList(CLIENT_NAME));
        RecordingProcessor otherClient = new RecordingProcessor(Collections.singletonList("dubbo"));
        RecordingProcessor noClient = new RecordingProcessor(Collections.emptyList());

        extractor.addExtractorProcessor(supported);
        extractor.addExtractorProcessor(otherClient);
        extractor.addExtractorProcessor(noClient);
        extractor.extract(applicationContext);

        assertEquals(1, supported.beans.size());
        assertEquals(declaredMethodCount(FirstService.class), supported.definitions.size());
        assertTrue(otherClient.beans.isEmpty());
        assertTrue(otherClient.definitions.isEmpty());
        assertTrue(noClient.beans.isEmpty());
        assertTrue(noClient.definitions.isEmpty());
    }

    @Test
    public void testExtractWithExplicitSupportBeans() {
        Map<String, Object> supportBeans = Collections.singletonMap(BEAN_NAME, new SecondService());

        List<ApiBean> apiBeans = new TestExtractor(CLIENT_NAME, null).extract(applicationContext, supportBeans);

        assertEquals(1, apiBeans.size());
        assertEquals(BEAN_NAME, apiBeans.get(0).getBeanName());
        assertEquals(declaredMethodCount(SecondService.class), apiBeans.get(0).getApiDefinitions().size());
        assertTrue(methodNames(apiBeans.get(0)).contains("only"));
    }

    @Test
    public void testDefaultFiltersAcceptOnlyNonNullValues() {
        TestExtractor extractor = new TestExtractor(CLIENT_NAME, null);

        assertTrue(extractor.apiPostFilter(new ApiBean(CLIENT_NAME, BEAN_NAME, new Object())));
        assertTrue(extractor.definitionPostFilter(new ApiBean.ApiDefinition(firstMethod())));
        assertNull(extractor.newApiDefinition(firstMethod(), applicationContext).getApiBean());
    }

    private static int declaredMethodCount(final Class<?> clazz) {
        return ReflectionUtils.getUniqueDeclaredMethods(clazz).length;
    }

    private static List<String> methodNames(final ApiBean apiBean) {
        return apiBean.getApiDefinitions().stream()
                .map(ApiBean.ApiDefinition::getApiMethodName)
                .collect(Collectors.toList());
    }

    private static Method firstMethod() {
        try {
            return FirstService.class.getDeclaredMethod("first");
        } catch (NoSuchMethodException e) {
            throw new IllegalStateException(e);
        }
    }

    private static class TestExtractor extends BaseApiBeansExtractor {

        private final String clientName;

        private final Map<String, Object> supportBeans;

        TestExtractor(final String clientName, final Map<String, Object> supportBeans) {
            this.clientName = clientName;
            this.supportBeans = supportBeans;
        }

        @Override
        protected Map<String, Object> extractSupportBeans(final ApplicationContext applicationContext) {
            return supportBeans;
        }

        @Override
        public String clientName() {
            return clientName;
        }
    }

    private static final class NoMethodExtractor extends TestExtractor {

        private NoMethodExtractor(final String clientName, final Map<String, Object> supportBeans) {
            super(clientName, supportBeans);
        }

        @Override
        protected List<Method> extractSupportMethods(final Object bean, final ApplicationContext applicationContext) {
            return Collections.emptyList();
        }
    }

    private static final class RejectingExtractor extends TestExtractor {

        private RejectingExtractor(final String clientName, final Map<String, Object> supportBeans) {
            super(clientName, supportBeans);
        }

        @Override
        protected boolean apiPostFilter(final ApiBean api) {
            return false;
        }
    }

    private static final class NullDefinitionExtractor extends TestExtractor {

        private NullDefinitionExtractor(final String clientName, final Map<String, Object> supportBeans) {
            super(clientName, supportBeans);
        }

        @Override
        protected ApiBean.ApiDefinition newApiDefinition(final Method method, final ApplicationContext applicationContext) {
            if (Objects.equals("first", method.getName())) {
                return null;
            }
            return super.newApiDefinition(method, applicationContext);
        }
    }

    private static final class RecordingProcessor implements ExtractorProcessor {

        private final List<String> supportedClient;

        private final List<ApiBean> beans = new ArrayList<>();

        private final List<ApiBean.ApiDefinition> definitions = new ArrayList<>();

        private RecordingProcessor(final List<String> supportedClient) {
            this.supportedClient = supportedClient;
        }

        @Override
        public List<String> supportedClient() {
            return supportedClient;
        }

        @Override
        public void process(final ApiBean apiBean) {
            beans.add(apiBean);
        }

        @Override
        public void process(final ApiBean.ApiDefinition apiDefinition) {
            definitions.add(apiDefinition);
        }
    }

    private static final class FirstService {

        void first() {
        }

        void second() {
        }
    }

    private static final class SecondService {

        void only() {
        }
    }
}
