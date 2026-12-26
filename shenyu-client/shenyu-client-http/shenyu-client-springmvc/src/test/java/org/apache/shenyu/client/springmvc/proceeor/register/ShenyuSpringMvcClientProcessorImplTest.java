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

package org.apache.shenyu.client.springmvc.proceeor.register;

import org.apache.shenyu.client.core.register.ApiBean;
import org.apache.shenyu.client.springmvc.annotation.ShenyuSpringMvcClient;
import org.junit.jupiter.api.Test;

import java.lang.reflect.Method;

import static org.junit.jupiter.api.Assertions.assertEquals;

class ShenyuSpringMvcClientProcessorImplTest {

    private final ShenyuSpringMvcClientProcessorImpl processor = new ShenyuSpringMvcClientProcessorImpl();

    @Test
    void classOptOutAppliesToAllDefinitionsUntilMethodOptIn() throws NoSuchMethodException {
        ApiBean bean = new ApiBean("http", "catalog", new Catalog());
        Method find = Catalog.class.getDeclaredMethod("find");
        bean.addApiDefinition(find, "/find");
        bean.addApiDefinition(Catalog.class.getDeclaredMethod("list"), "/list");
        processor.process(bean, bean.getAnnotation(ShenyuSpringMvcClient.class));

        assertEquals(ApiBean.Status.CAN_NO_BE_REGISTERED, bean.getStatus());
        assertEquals("false", bean.getPropertiesValue("registerMetaData"));
        bean.getApiDefinitions().forEach(api -> assertEquals(ApiBean.Status.CAN_NO_BE_REGISTERED, api.getStatus()));

        ApiBean.ApiDefinition definition = bean.getApiDefinitions().get(0);
        processor.process(definition, definition.getAnnotation(ShenyuSpringMvcClient.class));
        assertEquals(ApiBean.Status.REGISTRABLE, definition.getStatus());
        assertEquals("true", definition.getPropertiesValue("registerMetaData"));
        assertEquals("search", definition.getPropertiesValue("rule"));
        assertEquals("/search", definition.getPropertiesValue("value"));
        assertEquals(ApiBean.Status.CAN_NO_BE_REGISTERED, bean.getApiDefinitions().get(1).getStatus());
    }

    @Test
    void methodOptOutOverridesRegistrableClass() throws NoSuchMethodException {
        ApiBean bean = new ApiBean("http", "orders", new Orders());
        Method method = Orders.class.getDeclaredMethod("internal");
        bean.addApiDefinition(method, "/internal");
        processor.process(bean);

        ApiBean.ApiDefinition definition = bean.getApiDefinitions().get(0);
        assertEquals(ApiBean.Status.CAN_NO_BE_REGISTERED, definition.getStatus());
        assertEquals("false", definition.getPropertiesValue("registerMetaData"));
        assertEquals(ApiBean.Status.REGISTRABLE_API, bean.getStatus());
    }

    @ShenyuSpringMvcClient(path = "/items", registerMetaData = false)
    static class Catalog {

        @ShenyuSpringMvcClient(path = "/search", ruleName = "search")
        void find() {
        }

        void list() {
        }
    }

    @ShenyuSpringMvcClient("/orders")
    static class Orders {

        @ShenyuSpringMvcClient(path = "/internal", registerMetaData = false)
        void internal() {
        }
    }
}
