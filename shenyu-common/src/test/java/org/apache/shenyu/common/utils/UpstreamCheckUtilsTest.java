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
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import java.io.IOException;
import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.net.ServerSocket;
import java.net.Socket;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for UpstreamCheckUtils.
 */
public final class UpstreamCheckUtilsTest {
    
    @Test
    public void testBlank() {
        assertFalse(UpstreamCheckUtils.checkUrl(""));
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
}
