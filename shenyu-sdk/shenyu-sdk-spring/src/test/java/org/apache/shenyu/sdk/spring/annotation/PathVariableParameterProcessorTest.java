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

package org.apache.shenyu.sdk.spring.annotation;

import com.google.common.collect.Maps;
import java.io.File;
import java.lang.reflect.Method;
import java.math.BigDecimal;
import java.time.LocalDate;
import java.util.Date;
import java.util.List;
import java.util.Map;
import java.util.UUID;
import java.util.stream.Stream;
import org.apache.shenyu.sdk.core.ShenyuRequest;
import org.apache.shenyu.sdk.core.common.RequestTemplate;
import org.apache.shenyu.sdk.spring.factory.AnnotatedParameterProcessor;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.NullSource;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.when;
import org.springframework.web.bind.annotation.PathVariable;

/**
 * {@link PathVariable} process test.
 */
public class PathVariableParameterProcessorTest {

    private ShenyuRequest request;

    private AnnotatedParameterProcessor processor;

    @BeforeEach
    public void init() {
        this.processor = new PathVariableParameterProcessor();
    }

    @Test
    public void processArgumentNameOnlyTest() {
        RequestTemplate template = new RequestTemplate();
        template.setUrl("/url/a/b");
        template.setPath("/id/{id}");
        this.request = ShenyuRequest.create(ShenyuRequest.HttpMethod.POST, template.getUrl() + template.getPath(), Maps.newHashMap(), "", "test", template);
        final PathVariable path = spy(PathVariable.class);
        when(path.value()).thenReturn("");
        when(path.name()).thenReturn("id");

        processor.processArgument(request, path, "one");

        assertTrue(request.getUrl().contains("/one"), "path name alias resolve fail");
    }

    @ParameterizedTest
    @MethodSource("org.apache.shenyu.sdk.spring.annotation.PathVariableParameterProcessorTest#templateStream")
    public void processArgumentNullTest(final RequestTemplate template) {
        this.request = ShenyuRequest.create(ShenyuRequest.HttpMethod.POST, template.getUrl() + template.getPath(), Maps.newHashMap(), "", "test", template);
        final PathVariable path = spy(PathVariable.class);
        when(path.value()).thenReturn("");

        final Method method = mock(Method.class);
        when(method.getName()).thenReturn("controllerMethod");
        template.setMethod(method);

        assertThrows(IllegalStateException.class, () -> processor.processArgument(request, path, ""));
    }

    @ParameterizedTest
    @MethodSource("org.apache.shenyu.sdk.spring.annotation.PathVariableParameterProcessorTest#templateStream")
    public void processArgumentStringTest(final RequestTemplate template) {
        this.request = ShenyuRequest.create(ShenyuRequest.HttpMethod.POST, template.getUrl() + template.getPath(), Maps.newHashMap(), "", "test", template);
        final PathVariable path = spy(PathVariable.class);
        when(path.value()).thenReturn("id");

        processor.processArgument(request, path, "one");

        assertTrue(request.getUrl().contains("/one"), "path value resolve fail");
    }

    @ParameterizedTest
    @MethodSource("org.apache.shenyu.sdk.spring.annotation.PathVariableParameterProcessorTest#templateStream")
    public void processArgumentMapTest(final RequestTemplate template) {
        this.request = ShenyuRequest.create(ShenyuRequest.HttpMethod.POST, template.getUrl() + template.getPath(), Maps.newHashMap(), "", "test", template);
        Map<String, String> pathParam = Maps.newHashMap();
        pathParam.put("id", "idValue");
        pathParam.put("name", "nameValue");
        pathParam.put("type", "typeValue");

        final PathVariable path = spy(PathVariable.class);
        when(path.value()).thenReturn("");
        processor.processArgument(request, path, pathParam);

        assertTrue(request.getUrl().contains("/idValue"), "path value resolve fail");
        assertTrue(request.getUrl().equals("/url/a/b/id/idValue") || request.getUrl().contains("nameValue") || request.getUrl().contains("typeValue"), "path value resolve error");
    }

    @ParameterizedTest
    @MethodSource("org.apache.shenyu.sdk.spring.annotation.PathVariableParameterProcessorTest#templateStream")
    public void processArgumentStringWithRegexReplacementSyntaxTest(final RequestTemplate template) {
        this.request = ShenyuRequest.create(ShenyuRequest.HttpMethod.POST, template.getUrl() + template.getPath(), Maps.newHashMap(), "", "test", template);
        final PathVariable path = spy(PathVariable.class);
        when(path.value()).thenReturn("id");

        // "$1" and backslashes in a replacement string are regex syntax unless quoted
        processor.processArgument(request, path, "$1");
        assertTrue(request.getUrl().contains("/$1"), "dollar sign value must be treated literally");

        final RequestTemplate backslashTemplate = RequestTemplate.from(template);
        this.request = ShenyuRequest.create(ShenyuRequest.HttpMethod.POST, backslashTemplate.getUrl() + backslashTemplate.getPath(), Maps.newHashMap(), "", "test", backslashTemplate);
        processor.processArgument(request, path, "a\\b");
        assertTrue(request.getUrl().contains("/a%5Cb"), "backslash value must be percent-encoded");
    }

    @ParameterizedTest
    @CsvSource({
        "a b?c#d%e, a%20b%3Fc%23d%25e",
        "a b?c#d, a%20b%3Fc%23d",
        "中, %E4%B8%AD",
        "x/y, x/y",
        "a%20b, a%20b",
        "a%2Fb, a%2Fb",
        "a%2fb/c, a%2fb/c",
        "a+b;c=d, a+b;c=d",
        "100%, 100%25",
        "%zz, %25zz",
        "a b, a%20b",
        "a b%20c, a%20b%20c",
        "a%2Fb c, a%2Fb%20c",
        "100% a%20b, 100%25%20a%20b"
    })
    public void processArgumentEncodesValueOnceTest(final String value, final String expected) {
        assertPathVariableEncodedAs(value, expected);
    }

    @ParameterizedTest
    @MethodSource("scalars")
    public void processArgumentConvertsScalarsTest(final Object value, final String expected) {
        assertPathVariableEncodedAs(value, expected);
    }

    private static Stream<Arguments> scalars() {
        return Stream.of(Arguments.of(42L, "42"), Arguments.of(7, "7"), Arguments.of(new BigDecimal("1.50"), "1.50"),
                Arguments.of(true, "true"), Arguments.of('/', "/"), Arguments.of(Status.ACTIVE, "ACTIVE"),
                Arguments.of(new StringBuilder("a b"), "a%20b"), Arguments.of(new UUID(1, 2), "00000000-0000-0001-0000-000000000002"));
    }

    @ParameterizedTest
    @NullSource
    @MethodSource("unsupportedValues")
    public void processArgumentRejectsOtherTypesTest(final Object value) {
        final PathVariable path = spy(PathVariable.class);
        when(path.value()).thenReturn("id");
        this.request = newIdRequest();

        assertThrows(IllegalStateException.class, () -> processor.processArgument(request, path, value));
    }

    @ParameterizedTest
    @NullSource
    @MethodSource("unsupportedValues")
    public void processArgumentSkipsOtherTypesInMapTest(final Object value) {
        final PathVariable path = spy(PathVariable.class);
        when(path.value()).thenReturn("");
        this.request = newIdRequest();
        final Map<String, Object> pathParam = Maps.newHashMap();
        pathParam.put("id", value);

        processor.processArgument(request, path, pathParam);

        assertEquals("/url/a/b/id/{id}", request.getUrl());
    }

    private static Stream<Object> unsupportedValues() {
        return Stream.of(List.of(1, 2), new File("app.conf"), LocalDate.of(2026, 1, 2), new Date(0));
    }

    /**
     * Pins the documented contract: a valid escape is sent as written, so literal percent data before two hex digits
     * is read as an escape by the server ({@code 50%20off} arrives as {@code 50 off}); {@code %25} sends it literally.
     */
    @ParameterizedTest
    @CsvSource({
        "50%20off, 50%20off",
        "100%41, 100%41",
        "50%2520off, 50%2520off"
    })
    public void processArgumentPassesPercentEscapesThroughTest(final String value, final String expected) {
        assertPathVariableEncodedAs(value, expected);
    }

    private void assertPathVariableEncodedAs(final Object value, final String expected) {
        final PathVariable path = spy(PathVariable.class);
        when(path.value()).thenReturn("id");

        this.request = newIdRequest();
        processor.processArgument(request, path, value);
        assertEquals("/url/a/b/id/" + expected, request.getUrl(), "scalar form");

        when(path.value()).thenReturn("");
        this.request = newIdRequest();
        Map<String, Object> pathParam = Maps.newHashMap();
        pathParam.put("id", value);
        processor.processArgument(request, path, pathParam);
        assertEquals("/url/a/b/id/" + expected, request.getUrl(), "Map form");
    }

    private static ShenyuRequest newIdRequest() {
        final RequestTemplate template = new RequestTemplate();
        template.setUrl("/url/a/b");
        template.setPath("/id/{id}");
        return ShenyuRequest.create(ShenyuRequest.HttpMethod.POST, template.getUrl() + template.getPath(), Maps.newHashMap(), "", "test", template);
    }

    @ParameterizedTest
    @MethodSource("org.apache.shenyu.sdk.spring.annotation.PathVariableParameterProcessorTest#templateStream")
    public void processArgumentMapWithRegexReplacementSyntaxTest(final RequestTemplate template) {
        this.request = ShenyuRequest.create(ShenyuRequest.HttpMethod.POST, template.getUrl() + template.getPath(), Maps.newHashMap(), "", "test", template);
        Map<String, String> pathParam = Maps.newHashMap();
        pathParam.put("id", "$1");

        final PathVariable path = spy(PathVariable.class);
        when(path.value()).thenReturn("");
        processor.processArgument(request, path, pathParam);

        assertTrue(request.getUrl().contains("/$1"), "dollar sign map value must be treated literally");
    }

    /**
     * template argument source.
     * @return Stream&lt;RequestTemplate&gt;
     */
    public static Stream<RequestTemplate> templateStream() {
        RequestTemplate template = new RequestTemplate();
        template.setUrl("/url/a/b");
        template.setPath("/id/{id}");
        final RequestTemplate template1 = RequestTemplate.from(template);
        template1.setPath("/id/{id}/name/{name}");
        final RequestTemplate template2 = RequestTemplate.from(template);
        template1.setPath("/id/{id}/type/{type}");
        return Stream.of(template, template1, template2);
    }

    private enum Status {

        ACTIVE;

        @Override
        public String toString() {
            return "active-label";
        }
    }
}
