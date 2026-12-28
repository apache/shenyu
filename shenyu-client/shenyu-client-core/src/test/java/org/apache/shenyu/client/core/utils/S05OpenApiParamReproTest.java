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

package org.apache.shenyu.client.core.utils;

import org.apache.shenyu.client.core.utils.OpenApiUtils.Parameter;
import org.junit.jupiter.api.Test;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RequestParam;
import org.springframework.web.bind.annotation.RequestPart;
import org.springframework.web.bind.annotation.RestController;

import java.lang.reflect.Method;
import java.util.List;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * Reproduction probe for S05: OpenApiUtils HTTP query parameter generation.
 */
public final class S05OpenApiParamReproTest {

    @Test
    public void requestParamNameAliasShouldBeUsed() throws Exception {
        Method method = Controller.class.getMethod("aliasQuery", String.class);
        List<Parameter> parameters = OpenApiUtils.generateRequestDocParameters("/test/alias", method);

        assertEquals(1, parameters.size(), "@RequestParam(name=\"userName\") -> " + describe(parameters));
        assertEquals("userName", parameters.get(0).getName(), "@RequestParam(name=\"userName\") -> " + describe(parameters));
    }

    @Test
    public void requestPartNameAliasShouldBeUsed() throws Exception {
        Method method = Controller.class.getMethod("aliasPart", String.class);
        List<Parameter> parameters = OpenApiUtils.generateRequestDocParameters("/test/part", method);

        assertEquals(1, parameters.size(), "@RequestPart(name=\"file\") -> " + describe(parameters));
        assertEquals("file", parameters.get(0).getName(), "@RequestPart(name=\"file\") -> " + describe(parameters));
    }

    @Test
    public void multiAnnotatedParameterShouldProduceSingleParameter() throws Exception {
        Method method = Controller.class.getMethod("multiAnnotated", String.class);
        List<Parameter> parameters = OpenApiUtils.generateRequestDocParameters("/test/multi", method);

        assertEquals(1, parameters.size(),
                "@RequestParam(\"name\") @Deprecated -> " + describe(parameters));
        assertEquals("name", parameters.get(0).getName(),
                "@RequestParam(\"name\") @Deprecated -> " + describe(parameters));
    }

    @Test
    public void queryAnnotationAfterOtherAnnotationsShouldProduceSingleQueryParameter() throws Exception {
        Method method = Controller.class.getMethod("queryAnnotationNotFirst", String.class, String.class);
        List<Parameter> parameters = OpenApiUtils.generateRequestDocParameters("/test/order", method);

        assertEquals(1, parameters.size(),
                "@Deprecated @RequestParam(\"name\") + non-query parameter -> " + describe(parameters));
        assertEquals("name", parameters.get(0).getName(),
                "@Deprecated @RequestParam(\"name\") + non-query parameter -> " + describe(parameters));
        assertEquals("query", parameters.get(0).getIn(),
                "@Deprecated @RequestParam(\"name\") + non-query parameter -> " + describe(parameters));
    }

    private String describe(final List<Parameter> parameters) {
        return parameters.stream()
                .map(parameter -> "name='" + parameter.getName() + "',in='" + parameter.getIn()
                        + "',required=" + parameter.isRequired())
                .collect(Collectors.joining(" | ", "[", "]"));
    }

    @RestController
    @RequestMapping("/test")
    public static class Controller {

        @RequestMapping("/alias")
        public String aliasQuery(@RequestParam(name = "userName") final String userName) {
            return "";
        }

        @RequestMapping("/part")
        public String aliasPart(@RequestPart(name = "file") final String file) {
            return "";
        }

        @RequestMapping("/multi")
        public String multiAnnotated(@RequestParam("name") @Deprecated final String name) {
            return "";
        }

        @RequestMapping("/order")
        public String queryAnnotationNotFirst(@Deprecated @RequestParam("name") final String name,
                                              final String ignored) {
            return "";
        }
    }
}
