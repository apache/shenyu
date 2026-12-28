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

import com.google.common.collect.Lists;
import com.google.common.collect.Maps;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.Collections;
import java.util.HashMap;
import java.util.Map;
import org.apache.shenyu.sdk.core.ShenyuRequest;
import org.apache.shenyu.sdk.core.common.RequestTemplate;
import org.apache.shenyu.sdk.spring.factory.AnnotatedParameterProcessor;
import org.junit.jupiter.api.AfterEach;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.when;
import org.springframework.http.HttpHeaders;
import org.springframework.web.bind.annotation.CookieValue;
import org.springframework.web.bind.annotation.ValueConstants;

/**
 * {@link CookieValue} process test.
 */
public class CookieValueParameterProcessorTest {

    private ShenyuRequest request;

    private final Map<String, Collection<String>> headers = new HashMap<>();

    private AnnotatedParameterProcessor processor;

    @BeforeEach
    public void init() {
        this.processor = new CookieValueParameterProcessor();
        this.headers.clear();
        final ShenyuRequest req = mock(ShenyuRequest.class);
        final RequestTemplate template = mock(RequestTemplate.class);
        when(req.getRequestTemplate()).thenReturn(template);
        when(template.getHeaders()).thenReturn(Maps.newHashMap());
        when(req.getHeaders()).thenReturn(headers);
        this.request = req;
    }

    @Test
    public void processArgumentNameOnlyTest() {
        final CookieValue cookie = spy(CookieValue.class);
        when(cookie.value()).thenReturn("");
        when(cookie.name()).thenReturn("name2");
        processor.processArgument(request, cookie, "two");

        assertTrue(request.getHeaders().get(HttpHeaders.COOKIE).contains("name2=two"), "cookie name alias resolve error");
    }

    @Test
    public void processArgumentNullTest() {
        final CookieValue cookie = spy(CookieValue.class);
        when(cookie.value()).thenReturn("");
        assertThrows(IllegalStateException.class, () -> processor.processArgument(request, cookie, ""));
    }

    @Test
    public void processArgumentOmitsAbsentOptionalCookieTest() {
        final CookieValue cookie = localeCookie(false, ValueConstants.DEFAULT_NONE);

        assertTrue(processor.processArgument(request, cookie, null));
        assertTrue(headers.isEmpty());

        headers.put(HttpHeaders.COOKIE, Collections.singletonList("session=one"));
        assertTrue(processor.processArgument(request, cookie, null));
        assertEquals(Collections.singletonList("session=one"), headers.get(HttpHeaders.COOKIE));
    }

    @ParameterizedTest
    @ValueSource(strings = {"null", "", "en"})
    public void processArgumentPreservesExplicitOptionalCookieValuesTest(final String value) {
        final CookieValue cookie = localeCookie(false, ValueConstants.DEFAULT_NONE);

        processor.processArgument(request, cookie, value);
        assertEquals(Collections.singletonList("locale=" + value), headers.get(HttpHeaders.COOKIE));
    }

    @Test
    public void processArgumentOmitsAbsentCookieWithDefaultValueTest() {
        final CookieValue cookie = localeCookie(true, "en");

        assertTrue(processor.processArgument(request, cookie, null));
        assertTrue(headers.isEmpty());
    }

    @Test
    public void processArgumentNullForRequiredCookieWithoutDefaultTest() {
        final CookieValue cookie = localeCookie(true, ValueConstants.DEFAULT_NONE);

        processor.processArgument(request, cookie, null);
        // This documents legacy SDK behavior for required cookies, outside the scope of #9448 item 10.
        assertEquals(Collections.singletonList("locale=null"), headers.get(HttpHeaders.COOKIE));
    }

    @Test
    public void processArgumentOneTest() {
        final CookieValue cookie = spy(CookieValue.class);
        when(cookie.value()).thenReturn("name");
        processor.processArgument(request, cookie, "one");

        assertTrue(request.getHeaders().containsKey(HttpHeaders.COOKIE), "cookie value resolve fail");
        assertTrue(request.getHeaders().get(HttpHeaders.COOKIE).contains("name=one"), "cookie value resolve error");
    }

    @Test
    public void processArgumentTwoTest() {
        headers.put(HttpHeaders.COOKIE, Lists.newArrayList("one=one"));
        final CookieValue cookie = spy(CookieValue.class);
        when(cookie.value()).thenReturn("two");
        processor.processArgument(request, cookie, "twoValue");

        assertTrue(request.getHeaders().containsKey(HttpHeaders.COOKIE), "cookie value resolve fail");
        assertTrue(request.getHeaders().get(HttpHeaders.COOKIE).contains("two=twoValue"), "cookie value resolve error");
    }

    @Test
    public void processArgumentTemplateTest() {
        RequestTemplate template = new RequestTemplate();
        final Map<String, Collection<String>> headers = Maps.newHashMap();
        headers.put(HttpHeaders.COOKIE, Lists.newArrayList("one=one"));
        template.setHeaders(headers);
        when(request.getRequestTemplate()).thenReturn(template);

        final CookieValue cookie = spy(CookieValue.class);
        when(cookie.value()).thenReturn("two");
        processor.processArgument(request, cookie, "twoValue");

        assertTrue(request.getHeaders().containsKey(HttpHeaders.COOKIE), "cookie value resolve fail");
        assertTrue(request.getHeaders().get(HttpHeaders.COOKIE).contains("two=twoValue"), "cookie value resolve error");
    }

    @Test
    public void processArgumentDoesNotAccumulateAcrossCalls() {
        final RequestTemplate template = new RequestTemplate();
        template.setHttpMethod(ShenyuRequest.HttpMethod.GET);
        template.getHeaders().put(HttpHeaders.COOKIE, Collections.singletonList("static=static"));

        final CookieValue cookie = spy(CookieValue.class);
        when(cookie.value()).thenReturn("session");

        final ShenyuRequest first = RequestTemplate.from(template).request();
        processor.processArgument(first, cookie, "one");
        assertEquals(Arrays.asList("static=static", "session=one"), new ArrayList<>(first.getHeaders().get(HttpHeaders.COOKIE)));

        final ShenyuRequest second = RequestTemplate.from(template).request();
        processor.processArgument(second, cookie, "two");
        assertEquals(Arrays.asList("static=static", "session=two"), new ArrayList<>(second.getHeaders().get(HttpHeaders.COOKIE)));

        // the shared template was never touched
        assertEquals(Collections.singletonList("static=static"), template.getHeaders().get(HttpHeaders.COOKIE));
    }

    private CookieValue localeCookie(final boolean required, final String defaultValue) {
        final CookieValue cookie = mock(CookieValue.class);
        when(cookie.value()).thenReturn("locale");
        when(cookie.required()).thenReturn(required);
        when(cookie.defaultValue()).thenReturn(defaultValue);
        return cookie;
    }

    @AfterEach
    public void clear() {
        headers.clear();
    }

}
