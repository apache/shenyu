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

package org.apache.shenyu.springboot.starter.client.springmvc;

import org.apache.shenyu.client.auto.config.ClientRegisterConfiguration;
import org.apache.shenyu.client.core.disruptor.ShenyuClientRegisterEventPublisher;
import org.apache.shenyu.client.core.register.ApiBean;
import org.apache.shenyu.client.core.register.ClientRegisterConfig;
import org.apache.shenyu.client.core.register.ShenyuClientRegisterRepositoryFactory;
import org.apache.shenyu.client.core.register.matcher.ExtractorProcessor;
import org.apache.shenyu.client.core.register.registrar.HttpApiDocRegistrar;
import org.apache.shenyu.client.springmvc.annotation.ShenyuSpringMvcClient;
import org.apache.shenyu.client.springmvc.proceeor.register.ShenyuSpringMvcClientProcessorImpl;
import org.apache.shenyu.client.springmvc.register.SpringMvcApiBeansExtractor;
import org.apache.shenyu.client.springmvc.register.SpringMvcApiMetaRegister;
import org.apache.shenyu.register.client.api.ShenyuClientRegisterRepository;
import org.apache.shenyu.springboot.starter.client.common.config.ShenyuClientCommonBeanConfiguration;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.autoconfigure.context.ConfigurationPropertiesAutoConfiguration;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.stereotype.Controller;
import org.springframework.web.bind.annotation.RequestMapping;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.verify;

class ShenyuSpringMvcClientInfoRegisterConfigurationTest {

    private final ApplicationContextRunner runner = new ApplicationContextRunner()
            .withConfiguration(AutoConfigurations.of(ShenyuSpringMvcClientInfoRegisterConfiguration.class));

    @Test
    void testMissingRegistrationConfiguration() {
        runner.run(context -> assertThat(context).doesNotHaveBean(SpringMvcApiBeansExtractor.class)
                .doesNotHaveBean(ShenyuSpringMvcClientProcessorImpl.class));
    }

    @Test
    void testMissingSpringMvcClientConfiguration() {
        runner.withInitializer(context -> {
            context.getBeanFactory().registerSingleton("clientRegisterConfiguration", new ClientRegisterConfiguration());
            context.getBeanFactory().registerSingleton("webSocketClientRegisterConfig", mock(ClientRegisterConfig.class));
        }).run(context -> assertThat(context).hasNotFailed()
                .doesNotHaveBean(SpringMvcApiBeansExtractor.class)
                .doesNotHaveBean(ShenyuSpringMvcClientProcessorImpl.class));
    }

    @Test
    void testActivatesWhenInfoRegisterLoadedBeforeMvcClientConfiguration() {
        try (MockedStatic<ShenyuClientRegisterRepositoryFactory> factory = mockStatic(ShenyuClientRegisterRepositoryFactory.class);
                MockedStatic<ShenyuClientRegisterEventPublisher> publisher = mockStatic(ShenyuClientRegisterEventPublisher.class)) {
            factory.when(() -> ShenyuClientRegisterRepositoryFactory.newInstance(any())).thenReturn(mock(ShenyuClientRegisterRepository.class));
            publisher.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(mock(ShenyuClientRegisterEventPublisher.class));
            new ApplicationContextRunner()
                    .withUserConfiguration(ClientRegisterConfiguration.class)
                    .withConfiguration(AutoConfigurations.of(ConfigurationPropertiesAutoConfiguration.class,
                            ShenyuSpringMvcClientInfoRegisterConfiguration.class, ShenyuSpringMvcClientConfiguration.class,
                            ShenyuClientCommonBeanConfiguration.class))
                    .withPropertyValues(
                            "spring.application.name=orders",
                            "shenyu.register.registerType=http",
                            "shenyu.register.serverLists=http://localhost:9095",
                            "shenyu.client.http.props[contextPath]=/orders",
                            "shenyu.client.http.props[port]=8080")
                    .run(context -> assertThat(context).hasNotFailed()
                            .hasSingleBean(SpringMvcApiBeansExtractor.class)
                            .hasSingleBean(ShenyuSpringMvcClientProcessorImpl.class));
        }
    }

    @Test
    void testExtractMappingWithShenyuMetadata() {
        ExtractorProcessor processor = mock(ExtractorProcessor.class, CALLS_REAL_METHODS);
        withRegistration().withBean(ExtractorProcessor.class, () -> processor).withBean(OrderController.class).run(context -> {
            assertThat(context).hasSingleBean(ShenyuSpringMvcClientProcessorImpl.class);
            SpringMvcApiBeansExtractor extractor = context.getBean(SpringMvcApiBeansExtractor.class);
            assertThat(extractor.extract(context)).singleElement().satisfies(bean -> {
                assertThat(bean.getBeanPath()).isEqualTo("/orders");
                verify(processor).process(bean);
                context.getBean(ShenyuSpringMvcClientProcessorImpl.class).process(bean);
                assertThat(bean.getApiDefinitions()).singleElement().satisfies(definition -> {
                    verify(processor).process(definition);
                    assertThat(definition.getPropertiesValue("rule")).isEqualTo("list-orders");
                    assertThat(definition.getStatus()).isEqualTo(ApiBean.Status.CAN_NO_BE_REGISTERED);
                });
            });
        });
    }

    @Test
    void testCustomExtractorTakesPrecedence() {
        SpringMvcApiBeansExtractor custom = new SpringMvcApiBeansExtractor();
        withRegistration().withBean(SpringMvcApiBeansExtractor.class, () -> custom).run(context -> {
            assertThat(context.getBean(SpringMvcApiBeansExtractor.class)).isSameAs(custom);
            assertThat(context).hasSingleBean(ShenyuSpringMvcClientProcessorImpl.class);
        });
    }

    @Test
    void testRegistrarFactories() {
        ShenyuSpringMvcClientInfoRegisterConfiguration configuration = new ShenyuSpringMvcClientInfoRegisterConfiguration();
        ShenyuClientRegisterEventPublisher publisher = mock(ShenyuClientRegisterEventPublisher.class);
        ClientRegisterConfig config = mock(ClientRegisterConfig.class);
        assertThat(configuration.buildApiMetaRegistrar(publisher, config)).isInstanceOf(SpringMvcApiMetaRegister.class);
        assertThat(configuration.buildApiDocRegistrar(publisher, config)).isInstanceOf(HttpApiDocRegistrar.class);
    }

    private ApplicationContextRunner withRegistration() {
        return runner.withInitializer(context -> {
            context.getBeanFactory().registerSingleton("clientRegisterConfiguration", new ClientRegisterConfiguration());
            context.getBeanFactory().registerSingleton("springMvcClientRegisterConfig", mock(ClientRegisterConfig.class));
        });
    }

    @Controller
    @RequestMapping("/orders")
    private static class OrderController {

        @RequestMapping("/list")
        @ShenyuSpringMvcClient(path = "/list", ruleName = "list-orders", registerMetaData = false)
        public void list() {
        }
    }
}
