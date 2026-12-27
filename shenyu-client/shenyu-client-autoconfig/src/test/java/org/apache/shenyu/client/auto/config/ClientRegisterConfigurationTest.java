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

package org.apache.shenyu.client.auto.config;

import org.apache.shenyu.client.core.disruptor.ShenyuClientRegisterEventPublisher;
import org.apache.shenyu.client.core.register.ClientApiRefreshedEventListener;
import org.apache.shenyu.client.core.register.ClientRegisterConfig;
import org.apache.shenyu.client.core.register.extractor.RpcApiBeansExtractor;
import org.apache.shenyu.client.core.register.matcher.ApiDocProcessorImpl;
import org.apache.shenyu.client.core.register.registrar.ApiRegistrar;
import org.apache.shenyu.register.client.api.ShenyuClientRegisterRepository;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;
import org.springframework.context.annotation.AnnotationConfigApplicationContext;
import org.springframework.mock.env.MockEnvironment;

import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.verify;

class ClientRegisterConfigurationTest {

    @Test
    void disabledRegistrationNeedsNoRepositoryOrClientConfiguration() {
        try (AnnotationConfigApplicationContext context = new AnnotationConfigApplicationContext()) {
            context.setEnvironment(new MockEnvironment().withProperty("shenyu.register.enabled", "false"));
            context.register(ClientRegisterConfiguration.class);
            context.refresh();

            assertTrue(context.getBeansOfType(ApiRegistrar.class).isEmpty());
            assertTrue(context.getBeansOfType(ClientApiRefreshedEventListener.class).isEmpty());
            assertTrue(context.getBeansOfType(ShenyuClientRegisterEventPublisher.class).isEmpty());
        }
    }

    @Test
    void startsPublisherWithSuppliedRepositoryAndKeepsCustomDocProcessor() {
        ShenyuClientRegisterEventPublisher publisher = mock(ShenyuClientRegisterEventPublisher.class);
        ShenyuClientRegisterRepository repository = mock(ShenyuClientRegisterRepository.class);
        ApiDocProcessorImpl processor = new ApiDocProcessorImpl();
        try (MockedStatic<ShenyuClientRegisterEventPublisher> factory = mockStatic(ShenyuClientRegisterEventPublisher.class);
                AnnotationConfigApplicationContext context = new AnnotationConfigApplicationContext()) {
            factory.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(publisher);
            context.setEnvironment(new MockEnvironment());
            context.registerBean(ClientRegisterConfig.class, () -> mock(ClientRegisterConfig.class));
            context.registerBean(RpcApiBeansExtractor.class, () -> mock(RpcApiBeansExtractor.class));
            context.registerBean(ShenyuClientRegisterRepository.class, () -> repository);
            context.registerBean("customProcessor", ApiDocProcessorImpl.class, () -> processor);
            context.register(ClientRegisterConfiguration.class);
            context.refresh();

            assertSame(processor, context.getBean(ApiDocProcessorImpl.class));
            assertSame(publisher, context.getBean(ShenyuClientRegisterEventPublisher.class));
            verify(publisher).start(repository);
        }
    }
}
