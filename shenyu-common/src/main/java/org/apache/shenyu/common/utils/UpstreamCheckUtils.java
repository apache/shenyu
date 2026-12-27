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
import java.net.URI;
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
     * <p>Malformed or unparsable URLs return {@code false} rather than throwing.
     * Scheme-without-port inputs default to port {@code 80} ({@code http}) or {@code 443}
     * ({@code https}/{@code wss}), and unbracketed IPv6 literals are treated as hosts with
     * the default port (use {@code [ipv6]:port} to specify an explicit port).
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
     * <p>Malformed or unparsable URLs return {@code false} rather than throwing.
     * Scheme-without-port inputs default to port {@code 80} ({@code http}) or {@code 443}
     * ({@code https}/{@code wss}), and unbracketed IPv6 literals are treated as hosts with
     * the default port (use {@code [ipv6]:port} to specify an explicit port).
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

    /**
     * Parse an upstream authority and port from {@code url}.
     *
     * <p>Unbracketed multi-colon authorities are interpreted as IPv6 host literals with the
     * default port (for example {@code fd00::1:8080} resolves to host {@code fd00::1:8080}
     * and port {@code 80}); producers supplying an explicit port for IPv6 must wrap the address
     * in square brackets ({@code [fd00::1]:8080}).
     *
     * @param url upstream URL or authority
     * @return parsed host and port, or {@code null} when malformed
     */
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
        int firstDelimiter = findAuthorityEnd(trimmed);
        boolean beforeDelimiter = firstDelimiter < 0 || schemeEnd < firstDelimiter;
        boolean hasLeadingScheme = schemeEnd > 0 && beforeDelimiter && isValidScheme(trimmed, schemeEnd);
        String remainder = hasLeadingScheme ? trimmed.substring(schemeEnd + SCHEME_SEPARATOR.length()) : trimmed;
        int authorityEnd = findAuthorityEnd(remainder);
        return (authorityEnd >= 0 ? remainder.substring(0, authorityEnd) : remainder).trim();
    }

    private static boolean isValidScheme(final String text, final int end) {
        if (!isAsciiLetter(text.charAt(0))) {
            return false;
        }
        for (int i = 1; i < end; i++) {
            if (!isSchemeChar(text.charAt(i))) {
                return false;
            }
        }
        return true;
    }

    private static boolean isAsciiLetter(final char ch) {
        return (ch >= 'a' && ch <= 'z') || (ch >= 'A' && ch <= 'Z');
    }

    private static boolean isAsciiDigit(final char ch) {
        return ch >= '0' && ch <= '9';
    }

    private static boolean isSchemeChar(final char ch) {
        return isAsciiLetter(ch) || isAsciiDigit(ch) || "+-.".indexOf(ch) >= 0;
    }

    private static int findAuthorityEnd(final String remainder) {
        for (int i = 0; i < remainder.length(); i++) {
            char ch = remainder.charAt(i);
            if (ch == '/' || ch == '?' || ch == '#') {
                return i;
            }
        }
        return -1;
    }

    private static HostPort parseBracketedIpv6(final String authority, final int defaultPort) {
        int closingBracket = authority.indexOf(']');
        if (closingBracket <= 1) {
            return null;
        }
        String host = authority.substring(1, closingBracket).trim();
        if (!isValidBracketedIpv6Host(host)) {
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

    private static boolean isValidBracketedIpv6Host(final String host) {
        if (StringUtils.isBlank(host) || host.indexOf(':') < 0) {
            return false;
        }
        try {
            URI uri = URI.create("http://[" + host + "]");
            return Objects.nonNull(uri.getHost());
        } catch (IllegalArgumentException ex) {
            return false;
        }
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
