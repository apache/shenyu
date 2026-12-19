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

package org.apache.shenyu.client.springmvc.proceeor.extractor;

import org.apache.shenyu.client.core.register.ApiBean;
import org.junit.jupiter.api.Test;
import org.springframework.web.bind.annotation.RequestMapping;

import java.lang.reflect.Method;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;

class RequestMappingProcessorTest {

    private final RequestMappingProcessor processor = new RequestMappingProcessor();

    @Test
    void keepsClassAndMethodMediaTypesSeparate() throws NoSuchMethodException {
        ApiBean bean = new ApiBean("http", "catalog", new Catalog());
        processor.process(bean, Catalog.class.getAnnotation(RequestMapping.class));
        Method method = Catalog.class.getDeclaredMethod("find");
        ApiBean.ApiDefinition definition = new ApiBean.ApiDefinition(bean, method);
        processor.process(definition, method.getAnnotation(RequestMapping.class));

        assertEquals("/items", bean.getBeanPath());
        assertEquals("application/json,text/plain", bean.getPropertiesValue("consumes"));
        assertEquals("application/json", bean.getPropertiesValue("produces"));
        assertEquals("", definition.getMethodPath());
        assertEquals("", definition.getPropertiesValue("value"));
        assertEquals("find", definition.getPropertiesValue("desc"));
        assertEquals("", definition.getPropertiesValue("rule"));
        assertEquals("", definition.getPropertiesValue("consumes"));
        assertEquals("text/plain,text/html", definition.getPropertiesValue("produces"));
    }

    @Test
    void allowsControllersWithoutClassMapping() {
        ApiBean bean = new ApiBean("http", "controller", new Object(), "/previous");
        processor.process(bean, null);
        assertEquals("", bean.getBeanPath());
        assertNull(bean.getPropertiesValue("consumes"));
        assertNull(bean.getPropertiesValue("produces"));
    }

    @RequestMapping(path = "/items", consumes = {"application/json", "text/plain"}, produces = "application/json")
    static class Catalog {

        @RequestMapping(produces = {"text/plain", "text/html"})
        void find() {
        }
    }
}
