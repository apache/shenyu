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

package org.apache.shenyu.common.utils;

import org.junit.jupiter.api.Test;

import java.net.URI;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNotEquals;

/**
 * Test cases for UriUtils.
 */
public final class UriUtilsTest {

    @Test
    void createUri() {
        URI uri = UriUtils.createUri("https://example.com");
        assertEquals("https://example.com", uri.toString());

        uri = UriUtils.createUri(null);
        assertNull(uri);

        uri = UriUtils.createUri("");
        assertNull(uri);

        uri = UriUtils.createUri("https", "example.com", "/http");
        assertEquals("https://example.com/http", uri.toString());
    }

    @Test
    void repairData() {
        String ret = UriUtils.repairData("http");
        assertEquals("/http", ret);

        ret = UriUtils.repairData("/http");
        assertEquals("/http", ret);
    }

    @Test
    void removePrefix() {
        String ret = UriUtils.removePrefix("http");
        assertEquals("http", ret);

        ret = UriUtils.removePrefix("/http");
        assertEquals("http", ret);
    }

    @Test
    void getPathWithParams() {
        URI uri = UriUtils.createUri("https://example.com");
        assertNotNull(uri);
        String ret = UriUtils.getPathWithParams(uri);
        assertEquals("", ret);

        uri = UriUtils.createUri("https://example.com/path");
        assertNotNull(uri);
        ret = UriUtils.getPathWithParams(uri);
        assertEquals("/path", ret);

        uri = UriUtils.createUri("https://example.com/path?key=val");
        assertNotNull(uri);
        ret = UriUtils.getPathWithParams(uri);
        assertEquals("/path?key=val", ret);

        uri = UriUtils.createUri("/path?key=val");
        assertNotNull(uri);
        ret = UriUtils.getPathWithParams(uri);
        assertEquals("/path?key=val", ret);

        uri = UriUtils.createUri("https://example.com/path?key=a%26b");
        ret = UriUtils.getPathWithParams(uri);
        assertEquals("/path?key=a%26b", ret);

        uri = UriUtils.createUri("https://example.com/path?");
        ret = UriUtils.getPathWithParams(uri);
        assertEquals("/path", ret);
    }

    @Test
    void appendScheme() {
        String uri = UriUtils.appendScheme("example.com", "http");
        assertEquals("http://example.com", uri);

        uri = UriUtils.appendScheme("example.com", "https");
        assertEquals("https://example.com", uri);

        uri = UriUtils.appendScheme("https://example.com", "http");
        assertEquals("https://example.com", uri);
        assertNotEquals("http://example.com", uri);

        uri = UriUtils.appendScheme("http://example.com", "https");
        assertEquals("http://example.com", uri);
        assertNotEquals("https://example.com", uri);

        assertEquals("HTTPS://example.com", UriUtils.appendScheme("HTTPS://example.com", "http"));
        assertEquals("HTTP://example.com", UriUtils.appendScheme("HTTP://example.com", "https"));
        assertEquals("ws://example.com", UriUtils.appendScheme("ws://example.com", "ws"));
        assertEquals("WS://example.com", UriUtils.appendScheme("WS://example.com", "ws"));
        assertEquals("wss://example.com", UriUtils.appendScheme("wss://example.com", "wss"));
        assertNull(UriUtils.appendScheme(null, "http"));
        assertEquals("", UriUtils.appendScheme("", "http"));
        assertEquals("example.com", UriUtils.appendScheme("example.com", null));
    }

    @Test
    void getActualPort() {
        assertEquals(8080, UriUtils.getActualPort("http", 8080));
        assertEquals(0, UriUtils.getActualPort("http", 0));

        assertEquals(80, UriUtils.getActualPort("http", -1));
        assertEquals(80, UriUtils.getActualPort("HTTP", -1));
        assertEquals(80, UriUtils.getActualPort("ws", null));
        assertEquals(80, UriUtils.getActualPort("WS", null));

        assertEquals(443, UriUtils.getActualPort("https", -1));
        assertEquals(443, UriUtils.getActualPort("HTTPS", -1));
        assertEquals(443, UriUtils.getActualPort("wss", null));
        assertEquals(443, UriUtils.getActualPort("WSS", null));

        assertEquals(-1, UriUtils.getActualPort("grpc", -1));
        assertEquals(-1, UriUtils.getActualPort("grpc", null));
        assertEquals(-1, UriUtils.getActualPort(null, null));
    }
}
