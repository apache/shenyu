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

package org.apache.shenyu.sdk.spring.proxy;

import java.io.IOException;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import org.apache.shenyu.sdk.core.ShenyuRequest;
import org.apache.shenyu.sdk.core.ShenyuResponse;
import org.apache.shenyu.sdk.core.common.RequestTemplate;
import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.DisabledForJreRange;
import org.junit.jupiter.api.condition.JRE;
import org.springframework.http.HttpStatus;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.web.client.HttpClientErrorException;

/**
 * {@link ShenyuClientMethodHandler} test.
 */
public class ShenyuClientMethodHandlerTest extends AbstractProxyTest {

    private static final char BYTE_ORDER_MARK = 0xFEFF;

    @Test
    @DisabledForJreRange(min = JRE.JAVA_16)
    public void handlerTest() throws IOException, IllegalAccessException {
        init();

        assertAll(getMap().values().stream().map(handler -> () -> {
            final RequestTemplate requestTemplate = (RequestTemplate) REQUEST_TEMPLATE.get(handler);
            if (!Arrays.asList(ShenyuRequest.HttpMethod.values()).contains(requestTemplate.getHttpMethod())) {
                throw new IllegalStateException("shenyu client path transform to request error");
            }
        }));
    }

    @Test
    public void handlerResponseAcceptsAllSuccessfulStatuses() {
        assertEquals(42, handlerResponse(200, "42", Integer.class));
        assertEquals(42, handlerResponse(201, "42", Integer.class));
        assertEquals(42, handlerResponse(202, "42", Integer.class));
        assertNull(handlerResponse(204, "", Integer.class));
    }

    @Test
    public void handlerResponseThrowsForNonSuccessfulStatusesOnTypedMethods() {
        assertThrows(HttpClientErrorException.class, () -> handlerResponse(400, "bad request", Integer.class));
        assertThrows(HttpClientErrorException.class, () -> handlerResponse(500, "server error", Integer.class));
    }

    @Test
    public void handlerResponseValidatesVoidMethods() {
        assertThrows(HttpClientErrorException.class, () -> handlerResponse(500, "", void.class));
        assertNull(handlerResponse(204, "", void.class));
    }

    @Test
    public void handlerResponseReturnsRawResponseRegardlessOfStatus() {
        final ShenyuResponse response = response(500, "server error");
        final ShenyuClientMethodHandler handler = newHandler();
        assertSame(response, ReflectionTestUtils.invokeMethod(handler, "handlerResponse", response, ShenyuResponse.class));
    }

    @Test
    public void handlerResponseReturnsABodyThatIsNotAJsonStringAsItIs() {
        for (String body : Arrays.asList("<p>hello</p>", "{\"id\":1}", " [1, 2]\n", "42 apples", "\"hi\" there", "\"not closed", BYTE_ORDER_MARK + "<p>hello</p>")) {
            assertEquals(body, handlerResponse(200, body, String.class));
        }
    }

    @Test
    public void handlerResponseDecodesAJsonString() {
        for (String body : Arrays.asList("\"hi\"", " \"hi\"\n", "'hi'", "/*c*/\"hi\"", BYTE_ORDER_MARK + "\"hi\"")) {
            assertEquals("hi", handlerResponse(200, body, String.class), body);
        }
        assertEquals("", handlerResponse(200, "\"\"", String.class));
    }

    @Test
    public void handlerResponseReturnsNullForJsonNull() {
        for (String body : Arrays.asList("null", " null\n", "/*c*/null", BYTE_ORDER_MARK + "null")) {
            assertNull(handlerResponse(200, body, String.class), body);
        }
    }

    @Test
    public void handlerResponseKeepsTheTextOfJsonNumbersAndBooleans() {
        assertEquals("42", handlerResponse(200, "42\n", String.class));
        assertEquals("1.10", handlerResponse(200, "/*c*/1.10", String.class));
        assertEquals("true", handlerResponse(200, " true", String.class));
    }

    @Test
    public void invokesTypedMethodForUnlistedSuccessfulStatus() throws IOException {
        assertEquals(42, invokeWithStatus(299, Integer.class));
    }

    @Test
    public void preservesUnlistedFailureStatusForTypedAndVoidMethods() {
        for (Class<?> returnType : Arrays.asList(Integer.class, void.class)) {
            final HttpClientErrorException exception = assertThrows(HttpClientErrorException.class, () -> invokeWithStatus(524, returnType));
            assertEquals(524, exception.getStatusCode().value());
        }
    }

    private Object invokeWithStatus(final int status, final Class<?> returnType) throws IOException {
        final RequestTemplate template = new RequestTemplate();
        template.setHttpMethod(ShenyuRequest.HttpMethod.GET);
        template.setUrl("http://localhost/test");
        template.setParamMetadataList(Collections.emptyList());
        template.setReturnType(returnType);
        final ShenyuClientMethodHandler handler = new ShenyuClientMethodHandler(null, template,
                request -> new ShenyuResponse(status, "", Collections.emptyMap(), "42", request), Collections.emptyMap());
        return handler.invoke(new Object[0]);
    }

    private Object handlerResponse(final int status, final String body, final Class<?> returnType) {
        return ReflectionTestUtils.invokeMethod(newHandler(), "handlerResponse", response(status, body), returnType);
    }

    private ShenyuClientMethodHandler newHandler() {
        return new ShenyuClientMethodHandler(null, new RequestTemplate(), null, Collections.emptyMap());
    }

    private ShenyuResponse response(final int status, final String body) {
        final ShenyuRequest request = ShenyuRequest.create(ShenyuRequest.HttpMethod.GET, "http://localhost/test",
                new HashMap<>(), "", "test", new RequestTemplate());
        return new ShenyuResponse(status, HttpStatus.valueOf(status).getReasonPhrase(), Collections.emptyMap(), body, request);
    }

}
