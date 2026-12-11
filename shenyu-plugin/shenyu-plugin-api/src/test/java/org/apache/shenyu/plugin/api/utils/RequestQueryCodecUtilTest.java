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

package org.apache.shenyu.plugin.api.utils;

import org.junit.jupiter.api.Test;
import org.springframework.http.HttpMethod;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;

import java.net.URI;

import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * Tests encoding of parsed query parameter names and values.
 */
class RequestQueryCodecUtilTest {

    @Test
    void testNoQueryProducesAnEmptyString() {
        assertEquals("", encode("/items"));
    }

    @Test
    void testDistinguishesValuelessParametersFromEmptyValues() {
        assertEquals("flag&flag=on&empty=", encode("/items?flag&empty=&flag=on"));
    }

    @Test
    void testKeepsRepeatedValuesInEncounterOrder() {
        assertEquals("tag=second&tag=first&tag=second&sort=asc", encode("/items?tag=second&sort=asc&tag=first&tag=second"));
    }

    @Test
    void testEncodesNamesAndValuesUsingUtf8() {
        assertEquals("filter%5Bname%5D=%E9%9B%AA%20%2B%26%3D&percent=%25",
                encode("/items?filter%5Bname%5D=%E9%9B%AA%20%2B%26%3D&percent=%25"));
    }

    @Test
    void testDistinguishesFormSpacesFromEscapedPlus() {
        assertEquals("a%20b=x%20y&a%2Bb=x%2By", encode("/items?a+b=x+y&a%2Bb=x%2By"));
    }

    private static String encode(final String uri) {
        MockServerHttpRequest request = MockServerHttpRequest.method(HttpMethod.GET, URI.create(uri)).build();
        return RequestQueryCodecUtil.getCodecQuery(MockServerWebExchange.from(request));
    }
}
