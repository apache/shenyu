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

package org.apache.shenyu.client.springmvc.register;

import org.apache.shenyu.client.core.disruptor.ShenyuClientRegisterEventPublisher;
import org.apache.shenyu.client.core.register.ApiBean;
import org.apache.shenyu.client.core.register.ClientRegisterConfig;
import org.apache.shenyu.client.core.register.ClientRegisterConfigImpl;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.register.common.config.ShenyuClientConfig;
import org.apache.shenyu.client.springmvc.annotation.ShenyuGetMapping;
import org.apache.shenyu.client.springmvc.annotation.ShenyuRequestMapping;
import org.apache.shenyu.client.springmvc.annotation.ShenyuSpringMvcClient;
import org.apache.shenyu.client.springmvc.proceeor.register.ShenyuSpringMvcClientProcessorImpl;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.register.client.api.ShenyuClientRegisterRepository;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.apache.shenyu.register.common.type.DataTypeParent;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.NullSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.core.annotation.AnnotatedElementUtils;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

import java.util.HashMap;
import java.util.Map;
import java.util.List;
import java.util.ArrayList;
import java.util.stream.Collectors;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.equalTo;
import static org.hamcrest.Matchers.nullValue;

public class SpringMvcApiMetaRegisterTest {
    
    private TestShenyuClientRegisterEventPublisher testShenyuClientRegisterEventPublisher;
    
    private SpringMvcApiMetaRegister springMvcApiMetaRegister;
    
    private final SpringMvcApiBeansExtractor beansExtractor = SpringMvcApiBeansExtractor.buildDefaultSpringMvcApiBeansExtractor();
    
    @BeforeEach
    public void init() {
        
        testShenyuClientRegisterEventPublisher = new TestShenyuClientRegisterEventPublisher();
        
        springMvcApiMetaRegister = new SpringMvcApiMetaRegister(
                testShenyuClientRegisterEventPublisher, new TestClientRegisterConfig());
        
        beansExtractor.addSupportedApiAnnotations(ShenyuSpringMvcClient.class);
        beansExtractor.addSupportedApiDefinitionAnnotations(ShenyuSpringMvcClient.class);
    }
    
    @Test
    void composedPathsReachRegistration() throws Exception {
        ApiBean bean = createSimpleApiBean(ComposedController.class);
        new ShenyuSpringMvcClientProcessorImpl().process(bean);
        assertThat(bean.getBeanPath(), equalTo("/orders"));
        assertThat(bean.getPropertiesValue("value"), equalTo("/orders"));
        ApiBean.ApiDefinition method = bean.getApiDefinitions().get(0);
        assertThat(method.getMethodPath(), equalTo("/by-id"));
        assertThat(method.getPropertiesValue("value"), equalTo("/by-id"));
        springMvcApiMetaRegister.register(bean);
        assertThat(collectSortedPaths(), equalTo(List.of(
                "/testContext/orders/by-id", "/testContext/orders/by-name",
                "/testContext/purchases/by-id", "/testContext/purchases/by-name")));
    }

    @Test
    void standaloneClientDoesNotExposeRoutes() throws Exception {
        assertThat(AnnotatedElementUtils.findMergedAnnotation(ClientOnly.class, RequestMapping.class), nullValue());
        assertThat(AnnotatedElementUtils.findMergedAnnotation(ClientOnly.class.getMethod("hidden"), RequestMapping.class), nullValue());
    }

    @Test
    void testAnnotatedClass() throws Exception {
        
        ApiBean apiBean = createSimpleApiBean(TestApiBeanAnnotatedClass.class);
        
        springMvcApiMetaRegister.register(apiBean);
        
        assertThat(testShenyuClientRegisterEventPublisher.metaData.getPath(),
                equalTo("/testContext/testClass/testMethod"));
    }
    
    @Test
    void testAnnotatedMethod() throws Exception {
        
        ApiBean apiBean = createSimpleApiBean(TestApiBeanAnnotatedMethod.class);
        
        springMvcApiMetaRegister.register(apiBean);
        
        assertThat(testShenyuClientRegisterEventPublisher.metaData.getPath(),
                equalTo("/testContext/testClass/testMethod"));
    }
    
    @Test
    void testAnnotatedMethodAndClass() throws Exception {
        
        ApiBean apiBean = createSimpleApiBean(TestApiBeanAnnotatedMethodAndClass.class);
        
        springMvcApiMetaRegister.register(apiBean);
        
        assertThat(testShenyuClientRegisterEventPublisher.metaData.getPath(),
                equalTo("/testContext/testClass/testMethod"));
    }
    
    @Test
    void testApiBeanNoAnnotated() throws Exception {
        
        ApiBean apiBean = createSimpleApiBean(TestApiBeanNoAnnotated.class);
        
        springMvcApiMetaRegister.register(apiBean);
        
        assertThat(testShenyuClientRegisterEventPublisher.metaData, nullValue());
    }
    
    @Test
    void testPreApiBean() throws Exception {
        
        ApiBean apiBean = createSimpleApiBean(TestPreApiBean.class);
        
        springMvcApiMetaRegister.register(apiBean);
        
        assertThat(testShenyuClientRegisterEventPublisher.metaData.getPath(),
                equalTo("/testContext/testClass/**"));
        
    }
    
    @Test
    void testApiBeanDifferentPath() throws Exception {
        
        ApiBean apiBean = createSimpleApiBean(TestApiBeanDifferentPath.class);
        
        springMvcApiMetaRegister.register(apiBean);
        
        assertThat(testShenyuClientRegisterEventPublisher.metaData.getPath(),
                equalTo("/testContext/testClassPath/testMethodPath"));
        
    }
    
    private ApiBean createSimpleApiBean(final Class<?> beanClass) throws Exception {
        final Map<String, Object> objectHashMap = new HashMap<>();
        objectHashMap.put(beanClass.getName(), beanClass.getDeclaredConstructor().newInstance());
        return beansExtractor.extract(null, objectHashMap).get(0);
    }

    @Test
    void testNativeMultiPathRegistersAllCombinations() throws Exception {

        ApiBean apiBean = createSimpleApiBean(TestApiBeanNativeMultiPath.class);

        springMvcApiMetaRegister.register(apiBean);

        assertThat(collectSortedPaths(), equalTo(List.of(
                "/testContext/legacy/bar",
                "/testContext/legacy/foo",
                "/testContext/v1/bar",
                "/testContext/v1/foo")));
    }

    @Test
    void directClientAliasesPreserveExplicitGatewayPaths() throws Exception {
        ApiBean bean = createSimpleApiBean(TestApiBeanShenyuMultiPath.class);
        ShenyuSpringMvcClient client = bean.getAnnotation(ShenyuSpringMvcClient.class);
        assertThat(client.value(), equalTo(new String[]{"/v1", "/legacy"}));
        assertThat(client.path(), equalTo(client.value()));
        ApiBean.ApiDefinition method = bean.getApiDefinitions().get(0);
        ShenyuSpringMvcClient methodClient = method.getAnnotation(ShenyuSpringMvcClient.class);
        assertThat(methodClient.path(), equalTo(new String[]{"/foo", "/bar"}));
        assertThat(methodClient.value(), equalTo(methodClient.path()));
        new ShenyuSpringMvcClientProcessorImpl().process(bean);
        assertThat(bean.getBeanPath(), equalTo("/v1"));
        assertThat(method.getMethodPath(), equalTo("/foo"));
    }

    @Test
    void testShenyuMultiPathRegistersAllCombinations() throws Exception {

        ApiBean apiBean = createSimpleApiBean(TestApiBeanShenyuMultiPath.class);

        springMvcApiMetaRegister.register(apiBean);

        assertThat(collectSortedPaths(), equalTo(List.of(
                "/testContext/legacy/bar",
                "/testContext/legacy/foo",
                "/testContext/v1/bar",
                "/testContext/v1/foo")));
    }

    @Test
    void testDuplicateAliasesAreDeduplicated() throws Exception {

        ApiBean apiBean = createSimpleApiBean(TestApiBeanDuplicateAlias.class);

        springMvcApiMetaRegister.register(apiBean);

        assertThat(collectSortedPaths(), equalTo(List.of("/testContext/v1/foo")));
    }

    @Test
    void testWildcardMultiPathRegistersEveryAlias() throws Exception {

        ApiBean apiBean = createSimpleApiBean(TestApiBeanWildcardMultiPath.class);

        springMvcApiMetaRegister.register(apiBean);

        assertThat(collectSortedPaths(), equalTo(List.of("/testContext/a/**", "/testContext/b/**")));
    }

    private List<String> collectSortedPaths() {
        return testShenyuClientRegisterEventPublisher.events.stream()
                .map(MetaDataRegisterDTO::getPath)
                .sorted()
                .collect(Collectors.toList());
    }

    @ParameterizedTest
    @NullSource
    @ValueSource(strings = {"first;second", "", " "})
    void publishesEachNamespaceForMethodsAndWildcardBeans(final String namespace) throws Exception {
        final ShenyuClientConfig config = new ShenyuClientConfig();
        config.setNamespace(namespace);
        ShenyuClientConfig.ClientPropertiesConfig properties = new ShenyuClientConfig.ClientPropertiesConfig();
        properties.getProps().setProperty("port", "8080");
        properties.getProps().setProperty("host", "127.0.0.1");
        properties.getProps().setProperty("appName", "test");
        properties.getProps().setProperty("contextPath", "/testContext");
        config.getClient().put(RpcTypeEnum.HTTP.getName(), properties);
        for (Class<?> beanClass : List.of(TestPreApiBean.class, TestApiBeanAnnotatedMethodAndClass.class)) {
            TestShenyuClientRegisterEventPublisher publisher = new TestShenyuClientRegisterEventPublisher();
            SpringMvcApiMetaRegister registrar = new SpringMvcApiMetaRegister(publisher, new ClientRegisterConfigImpl(config, RpcTypeEnum.HTTP, null, null));
            registrar.register(createSimpleApiBean(beanClass));
            List<String> expected = "first;second".equals(namespace) ? List.of("first", "second") : List.of(Constants.SYS_DEFAULT_NAMESPACE_ID);
            assertThat(publisher.events.stream().map(MetaDataRegisterDTO::getNamespaceId).collect(Collectors.toList()), equalTo(expected));
            String path = beanClass == TestPreApiBean.class ? "/testContext/testClass/**" : "/testContext/testClass/testMethod";
            for (MetaDataRegisterDTO event : publisher.events) {
                assertThat(event.getPath(), equalTo(path));
            }
        }
    }
    
    @ShenyuSpringMvcClient
    @RestController
    @RequestMapping("/testClass")
    static class TestApiBeanAnnotatedClass {
        @RequestMapping("/testMethod")
        public String testMethod() {
            return "";
        }
    }
    
    @RestController
    @RequestMapping("/testClass")
    static class TestApiBeanAnnotatedMethod {
        
        @RequestMapping("/testMethod")
        @ShenyuSpringMvcClient("/testMethod")
        public String testMethod() {
            return "";
        }
    }
    
    @ShenyuSpringMvcClient
    @RestController
    @RequestMapping("/testClass")
    static class TestApiBeanAnnotatedMethodAndClass {
        
        @RequestMapping("/testMethod")
        @ShenyuSpringMvcClient("/testMethod")
        public String testMethod() {
            return "";
        }
    }
    
    @RestController
    @ShenyuSpringMvcClient("/testClass/**")
    @RequestMapping("/testClass")
    static class TestPreApiBean {
        
        @RequestMapping("/testMethod")
        @ShenyuSpringMvcClient
        public String testMethod() {
            return "";
        }
    }
    
    @RestController
    @RequestMapping("/testClass")
    static class TestApiBeanNoAnnotated {
        
        @RequestMapping("/testMethod")
        public String testMethod() {
            return "";
        }
    }
    
    @RestController
    @ShenyuSpringMvcClient("/testClassPath")
    @RequestMapping("/testClass")
    static class TestApiBeanDifferentPath {
        
        @RequestMapping("/testMethod")
        @ShenyuSpringMvcClient("/testMethodPath")
        public String testMethod() {
            return "";
        }
    }
    
    @RestController
    @ShenyuSpringMvcClient
    @RequestMapping({"/v1", "/legacy"})
    static class TestApiBeanNativeMultiPath {
        
        @RequestMapping({"/foo", "/bar"})
        public String testMethod() {
            return "";
        }
    }
    
    @RestController
    @ShenyuSpringMvcClient({"/v1", "/legacy"})
    @RequestMapping("/nativeClass")
    static class TestApiBeanShenyuMultiPath {
        
        @RequestMapping("/nativeMethod")
        @ShenyuSpringMvcClient(path = {"/foo", "/bar"})
        public String testMethod() {
            return "";
        }
    }
    
    @RestController
    @ShenyuSpringMvcClient({"/v1", "/v1"})
    @RequestMapping("/nativeClass")
    static class TestApiBeanDuplicateAlias {
        
        @RequestMapping("/nativeMethod")
        @ShenyuSpringMvcClient("/foo")
        public String testMethod() {
            return "";
        }
    }
    
    @RestController
    @ShenyuSpringMvcClient({"/a/**", "/b/**"})
    @RequestMapping("/nativeClass")
    static class TestApiBeanWildcardMultiPath {
        
        @RequestMapping("/testMethod")
        public String testMethod() {
            return "";
        }
    }
    
    static class TestShenyuClientRegisterEventPublisher extends ShenyuClientRegisterEventPublisher {
        
        private MetaDataRegisterDTO metaData;

        private final List<MetaDataRegisterDTO> events = new ArrayList<>();
        
        @Override
        public void start(final ShenyuClientRegisterRepository shenyuClientRegisterRepository) {
        }
        
        @Override
        public void publishEvent(final DataTypeParent data) {
            this.metaData = (MetaDataRegisterDTO) data;
            events.add(metaData);
        }
    }
    
    static class TestClientRegisterConfig implements ClientRegisterConfig {
        @Override
        public Integer getPort() {
            return -1;
        }
        
        @Override
        public String getHost() {
            return "127.0.0.1";
        }
        
        @Override
        public String getAppName() {
            return "test";
        }
        
        @Override
        public String getContextPath() {
            return "testContext";
        }
        
        @Override
        public String getIpAndPort() {
            return "127.0.0.1:80";
        }
        
        @Override
        public Boolean getAddPrefixed() {
            return false;
        }
        
        @Override
        public RpcTypeEnum getRpcTypeEnum() {
            return RpcTypeEnum.HTTP;
        }
    }

    @RestController
    @ShenyuRequestMapping({"/orders", "/purchases"})
    static class ComposedController {

        @ShenyuGetMapping(path = {"/by-id", "/by-name"})
        public String get() {
            return "";
        }
    }

    @ShenyuSpringMvcClient("/private")
    static class ClientOnly {

        @ShenyuSpringMvcClient("/hidden")
        public void hidden() {
        }
    }
}
