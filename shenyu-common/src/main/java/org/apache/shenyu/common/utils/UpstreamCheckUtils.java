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

import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.net.InetSocketAddress;
import java.net.Proxy;
import java.net.Socket;
import java.util.Locale;
import java.util.Objects;

/**
 * The type Upstream check utils.
 */
public class UpstreamCheckUtils {

    private static final String HTTPS = "https://";

    private static final String WSS = "wss://";

    private static final String SCHEME_SEPARATOR = "://";

    private static final int DEFAULT_TIMEOUT = 3000;

    private static final int DEFAULT_HTTP_PORT = 80;

    private static final int DEFAULT_HTTPS_PORT = 443;

    private static final int MAX_PORT = 65535;

    /**
     * logger.
     */
    private static final Logger LOG = LoggerFactory.getLogger(UpstreamCheckUtils.class);

    /**
     * Check url boolean.
     *
     * @param url the url
     * @return the boolean
     */
    public static boolean checkUrl(final String url) {
        return checkUrl(url, DEFAULT_TIMEOUT);
    }

    /**
     * Check url boolean.
     *
     * @param url     the url
     * @param timeout timeout
     * @return the boolean
     */
    public static boolean checkUrl(final String url, final int timeout) {
        HostPort hostPort = parseHostPort(url);
        if (Objects.isNull(hostPort)) {
            return false;
        }
        return isHostConnector(hostPort.host(), hostPort.port(), timeout);
    }

    static HostPort parseHostPort(final String url) {
        if (StringUtils.isBlank(url)) {
            return null;
        }
        String trimmed = url.trim();
        String lower = trimmed.toLowerCase(Locale.ROOT);
        int defaultPort = (lower.startsWith(HTTPS) || lower.startsWith(WSS)) ? DEFAULT_HTTPS_PORT : DEFAULT_HTTP_PORT;
        String authority = stripSchemeAndPath(trimmed);
        if (StringUtils.isBlank(authority)) {
            return null;
        }
        if (authority.startsWith("[")) {
            return parseBracketedIpv6(authority, defaultPort);
        }
        return parseHostOrIpv4(authority, defaultPort);
    }

    private static String stripSchemeAndPath(final String trimmed) {
        int schemeEnd = trimmed.indexOf(SCHEME_SEPARATOR);
        String remainder = schemeEnd >= 0 ? trimmed.substring(schemeEnd + SCHEME_SEPARATOR.length()) : trimmed;
        int pathStart = remainder.indexOf('/');
        return (pathStart >= 0 ? remainder.substring(0, pathStart) : remainder).trim();
    }

    private static HostPort parseBracketedIpv6(final String authority, final int defaultPort) {
        int closingBracket = authority.indexOf(']');
        if (closingBracket <= 1) {
            return null;
        }
        String host = authority.substring(1, closingBracket).trim();
        if (StringUtils.isBlank(host)) {
            return null;
        }
        String rest = authority.substring(closingBracket + 1).trim();
        if (rest.isEmpty()) {
            return new HostPort(host, defaultPort);
        }
        if (!rest.startsWith(":")) {
            return null;
        }
        Integer port = parsePort(rest.substring(1).trim());
        return Objects.nonNull(port) ? new HostPort(host, port) : null;
    }

    private static HostPort parseHostOrIpv4(final String authority, final int defaultPort) {
        int firstColon = authority.indexOf(':');
        int lastColon = authority.lastIndexOf(':');
        if (firstColon < 0) {
            return new HostPort(authority, defaultPort);
        }
        // Unbracketed IPv6 literal (multiple colons): treat entire authority as host with default port.
        if (firstColon != lastColon) {
            return new HostPort(authority, defaultPort);
        }
        String host = authority.substring(0, firstColon).trim();
        Integer port = parsePort(authority.substring(firstColon + 1).trim());
        if (StringUtils.isBlank(host) || Objects.isNull(port)) {
            return null;
        }
        return new HostPort(host, port);
    }

    private static Integer parsePort(final String rawPort) {
        if (StringUtils.isBlank(rawPort)) {
            return null;
        }
        try {
            int port = Integer.parseInt(rawPort);
            return (port >= 1 && port <= MAX_PORT) ? port : null;
        } catch (NumberFormatException ex) {
            return null;
        }
    }

    private static boolean isHostConnector(final String host, final int port, final int timeout) {
        // Measure direct reachability from the node that runs the health probe.
        try (Socket socket = new Socket(Proxy.NO_PROXY)) {
            socket.connect(new InetSocketAddress(host, port), timeout);
        } catch (Exception e) {
            LOG.error("socket connect is error. host:{} port:{} timeout:{}", host, port, timeout, e);
            return false;
        }
        return true;
    }

    record HostPort(String host, int port) {
    }
}
