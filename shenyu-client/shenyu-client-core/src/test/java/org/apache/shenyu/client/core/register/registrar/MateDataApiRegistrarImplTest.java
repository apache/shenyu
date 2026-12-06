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

package org.apache.shenyu.client.core.register.registrar;

import org.apache.shenyu.client.core.disruptor.ShenyuClientRegisterEventPublisher;
import org.apache.shenyu.client.core.register.ApiBean;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.apache.shenyu.register.common.type.DataTypeParent;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.test.util.ReflectionTestUtils;

import java.lang.reflect.Method;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;

/**
 * Test cases for {@link MateDataApiRegistrarImpl}.
 */
class MateDataApiRegistrarImplTest {

    /**
     * Property name the annotation processors write the enabled flag under.
     */
    private static final String ENABLED_PROPERTY = "enabled";

    private final ShenyuClientRegisterEventPublisher publisher = mock(ShenyuClientRegisterEventPublisher.class);

    @Test
    void testDisabledApiDefinitionIsRegisteredDisabled() throws NoSuchMethodException {
        ApiBean bean = apiBean();
        bean.addApiDefinition(method(), "/api");
        bean.getApiDefinitions().get(0).addProperties(ENABLED_PROPERTY, "false");

        assertFalse(registerApi(bean).isEnabled());
    }

    @Test
    void testEnabledApiDefinitionIsRegisteredEnabled() throws NoSuchMethodException {
        ApiBean bean = apiBean();
        bean.addApiDefinition(method(), "/api");
        bean.getApiDefinitions().get(0).addProperties(ENABLED_PROPERTY, "true");

        assertTrue(registerApi(bean).isEnabled());
    }

    @Test
    void testApiDefinitionWithoutEnabledPropertyIsRegisteredEnabled() throws NoSuchMethodException {
        ApiBean bean = apiBean();
        bean.addApiDefinition(method(), "/api");

        assertTrue(registerApi(bean).isEnabled());
    }

    @Test
    void testDisabledBeanIsRegisteredDisabled() {
        ApiBean bean = apiBean();
        bean.addProperties(ENABLED_PROPERTY, "false");

        assertFalse(registerBean(bean).isEnabled());
    }

    @Test
    void testBeanWithoutEnabledPropertyIsRegisteredEnabled() {
        assertTrue(registerBean(apiBean()).isEnabled());
    }

    private MetaDataRegisterDTO registerApi(final ApiBean bean) {
        MateDataApiRegistrarImpl registrar = new MateDataApiRegistrarImpl(new TestClientRegisterConfig());
        ReflectionTestUtils.setField(registrar, "publisher", publisher);
        registrar.doRegisterApi(bean.getApiDefinitions().get(0));
        return capturedMetaData();
    }

    private MetaDataRegisterDTO registerBean(final ApiBean bean) {
        MateDataApiRegistrarImpl registrar = new MateDataApiRegistrarImpl(new TestClientRegisterConfig());
        ReflectionTestUtils.setField(registrar, "publisher", publisher);
        registrar.doRegisterBean(bean);
        return capturedMetaData();
    }

    private MetaDataRegisterDTO capturedMetaData() {
        ArgumentCaptor<DataTypeParent> captor = ArgumentCaptor.forClass(DataTypeParent.class);
        verify(publisher).publishEvent(captor.capture());
        return (MetaDataRegisterDTO) captor.getValue();
    }

    private ApiBean apiBean() {
        return new ApiBean(RpcTypeEnum.HTTP.getName(), "bean", new Object(), "/bean");
    }

    private Method method() throws NoSuchMethodException {
        return Object.class.getMethod("toString");
    }
}
