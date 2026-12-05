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

package org.apache.shenyu.loadbalancer.cache;

import org.apache.shenyu.common.dto.convert.rule.impl.ReadinessProbePolicy;

import java.io.BufferedInputStream;
import java.io.IOException;
import java.net.InetSocketAddress;
import java.net.Proxy;
import java.net.Socket;
import java.net.SocketTimeoutException;
import java.nio.charset.StandardCharsets;
import java.util.Objects;
import java.util.concurrent.TimeUnit;

/** A single direct, cancellable check against one previously authorized literal endpoint. */
final class ReadinessCheck implements AutoCloseable {

    private static final int MAX_HEADERS = 8192;

    private static final int MAX_STATUS_LINE = 256;

    private final Socket socket = new Socket(Proxy.NO_PROXY);

    boolean execute(final InetSocketAddress target, final ReadinessProbePolicy policy) {
        long deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(policy.timeoutMillis());
        try (socket) {
            socket.connect(target, policy.timeoutMillis());
            if ("TCP".equals(policy.probe())) {
                return true;
            }
            String[] parts = policy.probe().split(" ");
            String host = target.getAddress().getHostAddress();
            String authority = host.contains(":") ? "[" + host + "]" : host;
            String headers = parts[0] + " " + parts[1] + " HTTP/1.1\r\nHost: " + authority + ":" + target.getPort() + "\r\nConnection: close\r\n\r\n";
            socket.getOutputStream().write(headers.getBytes(StandardCharsets.US_ASCII));
            return readStatus(parts[2], deadline);
        } catch (IOException ex) {
            return false;
        }
    }

    private boolean readStatus(final String expected, final long deadline) throws IOException {
        BufferedInputStream input = new BufferedInputStream(socket.getInputStream());
        String status = line(input, deadline, MAX_STATUS_LINE);
        if (Objects.isNull(status) || !status.matches("HTTP/1\\.[01] " + expected + "(?: [^\\r\\n]*)?")) {
            return false;
        }
        int remaining = MAX_HEADERS - status.length() - 2;
        while (remaining > 0) {
            String field = line(input, deadline, remaining);
            if (Objects.isNull(field)) {
                return false;
            }
            if (field.isEmpty()) {
                return true;
            }
            if (field.indexOf(':') <= 0) {
                return false;
            }
            remaining -= field.length() + 2;
        }
        return false;
    }

    private String line(final BufferedInputStream input, final long deadline, final int limit) throws IOException {
        StringBuilder value = new StringBuilder();
        for (int index = 0; index < limit; index++) {
            long remaining = deadline - System.nanoTime();
            if (remaining <= 0) {
                throw new SocketTimeoutException();
            }
            if (input.available() == 0) {
                socket.setSoTimeout(Math.toIntExact(Math.max(1L, TimeUnit.NANOSECONDS.toMillis(remaining))));
            }
            int next = input.read();
            if (next < 0) {
                return null;
            }
            if (next == '\n') {
                int last = value.length() - 1;
                return last >= 0 && value.charAt(last) == '\r' ? value.substring(0, last) : null;
            }
            value.append((char) next);
        }
        return null;
    }

    @Override
    public void close() {
        try {
            socket.close();
        } catch (IOException ignored) {
            // A concurrent cancellation can already have closed this attempt.
        }
    }
}
