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
import org.apache.shenyu.client.core.register.registrar.MateDataApiRegistrarImpl;
import org.apache.shenyu.client.springmvc.annotation.ShenyuSpringMvcClient;
import org.apache.shenyu.client.springmvc.proceeor.register.ShenyuSpringMvcClientProcessorImpl;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.apache.shenyu.register.common.type.DataTypeParent;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

import java.lang.reflect.Field;
import java.util.HashMap;
import java.util.Map;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;

/**
 * Test cases for the {@code enabled} attribute of {@link ShenyuSpringMvcClient} on the published metadata.<br>
 * The cases run the annotation processor and the metadata registrar together, so they cover the property name
 * both sides share.
 */
public class ShenyuSpringMvcClientProcessorImplMetadataTest {

    private static final String CONTEXT_PATH = "/testContext";

    private final ShenyuClientRegisterEventPublisher publisher = mock(ShenyuClientRegisterEventPublisher.class);

    private final SpringMvcApiBeansExtractor beansExtractor = SpringMvcApiBeansExtractor.buildDefaultSpringMvcApiBeansExtractor();

    @BeforeEach
    public void init() {
        beansExtractor.addSupportedApiAnnotations(ShenyuSpringMvcClient.class);
        beansExtractor.addSupportedApiDefinitionAnnotations(ShenyuSpringMvcClient.class);
    }

    @Test
    void testEnabledAttributeOfMethodAnnotationIsPublishedWithClassAnnotation() throws Exception {
        Map<String, Boolean> enabledByPath = register(AnnotatedClassController.class);

        assertEquals(Boolean.TRUE, enabledByPath.get(CONTEXT_PATH + "/orders/open"));
        assertEquals(Boolean.FALSE, enabledByPath.get(CONTEXT_PATH + "/orders/closed"));
    }

    @Test
    void testEnabledAttributeOfMethodAnnotationIsPublishedWithoutClassAnnotation() throws Exception {
        Map<String, Boolean> enabledByPath = register(AnnotatedMethodController.class);

        assertEquals(Boolean.TRUE, enabledByPath.get(CONTEXT_PATH + "/orders/open"));
        assertEquals(Boolean.FALSE, enabledByPath.get(CONTEXT_PATH + "/orders/closed"));
    }

    private Map<String, Boolean> register(final Class<?> beanClass) throws Exception {
        MateDataApiRegistrarImpl registrar = new MateDataApiRegistrarImpl(new MetadataRegisterConfig());
        registrar.addApiProcessor(new ShenyuSpringMvcClientProcessorImpl());
        registrar.afterPropertiesSet();
        setPublisher(registrar);
        registrar.register(extractApiBean(beanClass));

        ArgumentCaptor<DataTypeParent> captor = ArgumentCaptor.forClass(DataTypeParent.class);
        verify(publisher, times(2)).publishEvent(captor.capture());
        return captor.getAllValues().stream()
                .map(MetaDataRegisterDTO.class::cast)
                .collect(Collectors.toMap(MetaDataRegisterDTO::getPath, MetaDataRegisterDTO::isEnabled));
    }

    private ApiBean extractApiBean(final Class<?> beanClass) throws Exception {
        final Map<String, Object> beans = new HashMap<>();
        beans.put(beanClass.getName(), beanClass.getDeclaredConstructor().newInstance());
        return beansExtractor.extract(null, beans).get(0);
    }

    private void setPublisher(final MateDataApiRegistrarImpl registrar) throws Exception {
        Field publisherField = MateDataApiRegistrarImpl.class.getDeclaredField("publisher");
        publisherField.setAccessible(true);
        publisherField.set(registrar, publisher);
    }

    @ShenyuSpringMvcClient(path = "/orders")
    @RestController
    static class AnnotatedClassController {

        @RequestMapping("/open")
        @ShenyuSpringMvcClient("/open")
        public String open() {
            return "";
        }

        @RequestMapping("/closed")
        @ShenyuSpringMvcClient(path = "/closed", enabled = false)
        public String closed() {
            return "";
        }
    }

    @RestController
    static class AnnotatedMethodController {

        @RequestMapping("/orders/open")
        @ShenyuSpringMvcClient("/orders/open")
        public String open() {
            return "";
        }

        @RequestMapping("/orders/closed")
        @ShenyuSpringMvcClient(path = "/orders/closed", enabled = false)
        public String closed() {
            return "";
        }
    }

    private static final class MetadataRegisterConfig implements ClientRegisterConfig {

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
            return CONTEXT_PATH;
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
}
