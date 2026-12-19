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
import org.junit.jupiter.api.parallel.ResourceLock;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import java.io.IOException;
import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.net.ProxySelector;
import java.net.ServerSocket;
import java.net.Socket;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verifyNoInteractions;

/**
 * Test cases for UpstreamCheckUtils.
 */
public final class UpstreamCheckUtilsTest {

    @Test
    public void testBlank() {
        assertFalse(UpstreamCheckUtils.checkUrl(""));
        assertFalse(UpstreamCheckUtils.checkUrl(null));
    }

    @Test
    public void testParseHostPortIpv4AndIpv6() {
        assertEquals(new UpstreamCheckUtils.HostPort("127.0.0.1", 8080),
                UpstreamCheckUtils.parseHostPort("127.0.0.1:8080"));
        assertEquals(new UpstreamCheckUtils.HostPort("127.0.0.1", 8080),
                UpstreamCheckUtils.parseHostPort("http://127.0.0.1:8080/health"));
        assertEquals(new UpstreamCheckUtils.HostPort("shenyu.apache.org", 443),
                UpstreamCheckUtils.parseHostPort("https://shenyu.apache.org"));
        assertEquals(new UpstreamCheckUtils.HostPort("2001:db8::1", 8080),
                UpstreamCheckUtils.parseHostPort("[2001:db8::1]:8080"));
        assertEquals(new UpstreamCheckUtils.HostPort("2001:db8::1", 8080),
                UpstreamCheckUtils.parseHostPort("http://[2001:db8::1]:8080/api"));
        assertEquals(new UpstreamCheckUtils.HostPort("2001:db8::1", 443),
                UpstreamCheckUtils.parseHostPort("https://[2001:db8::1]"));
        assertEquals(new UpstreamCheckUtils.HostPort("::1", 80),
                UpstreamCheckUtils.parseHostPort("::1"));
        assertEquals(new UpstreamCheckUtils.HostPort("fd00::1:8080", 80),
                UpstreamCheckUtils.parseHostPort("fd00::1:8080"));
        assertEquals(new UpstreamCheckUtils.HostPort("host", 80),
                UpstreamCheckUtils.parseHostPort("http://host?x=1"));
        assertEquals(new UpstreamCheckUtils.HostPort("host", 443),
                UpstreamCheckUtils.parseHostPort("https://host#frag"));
        assertEquals(new UpstreamCheckUtils.HostPort("127.0.0.1", 8080),
                UpstreamCheckUtils.parseHostPort("127.0.0.1:8080?redirect=http://other:9090"));
        assertNull(UpstreamCheckUtils.parseHostPort("[127.0.0.1]:8080"));
        assertNull(UpstreamCheckUtils.parseHostPort("http://[127.0.0.1]:8080"));
        assertNull(UpstreamCheckUtils.parseHostPort("[localhost]:8080"));
        assertNull(UpstreamCheckUtils.parseHostPort("éhttp://127.0.0.1:8080"));
        assertNull(UpstreamCheckUtils.parseHostPort("[2001:db8::1"));
        assertNull(UpstreamCheckUtils.parseHostPort("[2001:db8::1]:notaport"));
        assertNull(UpstreamCheckUtils.parseHostPort("127.0.0.1:70000"));
        assertFalse(UpstreamCheckUtils.checkUrl("[2001:db8::1]:notaport"));
    }

    @Test
    public void testProbeRejectsPortWithoutListener() throws IOException {
        try (Socket reservedPort = new Socket()) {
            // Keep the port reserved without listening so another process cannot claim it.
            reservedPort.bind(new InetSocketAddress("127.0.0.1", 0));
            assertFalse(UpstreamCheckUtils.checkUrl("127.0.0.1:" + reservedPort.getLocalPort()));
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"", "http://", "https://"})
    public void testProbeConnectsWithoutSendingApplicationData(final String scheme) throws IOException {
        try (ServerSocket listener = new ServerSocket(0, 1, InetAddress.getByName("127.0.0.1"))) {
            listener.setSoTimeout(5000);
            assertTrue(UpstreamCheckUtils.checkUrl(scheme + "127.0.0.1:" + listener.getLocalPort()));
            try (Socket connection = assertDoesNotThrow(listener::accept, "The TCP probe did not connect to the loopback listener")) {
                connection.setSoTimeout(3000);
                assertEquals(-1, connection.getInputStream().read());
            }
        }
    }

    @Test
    @ResourceLock("java.net.ProxySelector")
    public void testSocketConnectIgnoresDefaultProxy() throws IOException {
        ProxySelector original = ProxySelector.getDefault();
        ProxySelector proxySelector = mock(ProxySelector.class);
        try {
            ProxySelector.setDefault(proxySelector);
            String upstream;
            try (ServerSocket server = new ServerSocket(0, 0, InetAddress.getByName("127.0.0.1"))) {
                upstream = "127.0.0.1:" + server.getLocalPort();
                assertTrue(UpstreamCheckUtils.checkUrl(upstream));
                assertTrue(UpstreamCheckUtils.checkUrl("http://" + upstream));
                assertTrue(UpstreamCheckUtils.checkUrl("https://" + upstream));
            }
            assertFalse(UpstreamCheckUtils.checkUrl(upstream));
            verifyNoInteractions(proxySelector);
        } finally {
            ProxySelector.setDefault(original);
        }
    }
}
