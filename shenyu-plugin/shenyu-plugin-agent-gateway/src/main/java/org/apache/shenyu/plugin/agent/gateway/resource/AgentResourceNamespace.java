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

package org.apache.shenyu.plugin.agent.gateway.resource;

import org.springframework.web.util.UriUtils;

import java.io.ByteArrayOutputStream;
import java.nio.ByteBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.CodingErrorAction;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Reversible resource namespace; identifiers are never network destinations.
 * URI templates support only simple named variables, as local providers do.
 */
public final class AgentResourceNamespace {

    private static final Pattern VARIABLE = Pattern.compile("\\{([A-Za-z_][A-Za-z0-9_]*)\\}");

    private AgentResourceNamespace() {
    }

    /**
     * Prefix a complete upstream identifier or simple template.
     * @param server fixed configured server name
     * @param original upstream identifier
     * @param template whether simple variables must remain expandable
     * @return namespaced identifier
     */
    public static String expose(final String server, final String original, final boolean template) {
        if (Objects.isNull(server) || !server.matches("[A-Za-z0-9_-]{1,48}") || Objects.isNull(original) || original.length() > 4096) {
            throw new IllegalArgumentException("Invalid resource namespace");
        }
        StringBuilder result = new StringBuilder("mcp-resource://").append(server).append('/');
        Matcher variables = VARIABLE.matcher(original);
        int offset = 0;
        while (template && variables.find()) {
            result.append(UriUtils.encode(original.substring(offset, variables.start()), StandardCharsets.UTF_8));
            result.append(variables.group());
            offset = variables.end();
        }
        result.append(UriUtils.encode(original.substring(offset), StandardCharsets.UTF_8));
        return result.toString();
    }

    /**
     * Recover an already authorized identifier for the same configured server.
     * @param server fixed target name
     * @param exposed matched namespaced identifier
     * @return canonical upstream identifier
     */
    public static String original(final String server, final String exposed) {
        String prefix = "mcp-resource://" + server + "/";
        if (!exposed.startsWith(prefix)) {
            throw new IllegalArgumentException("Resource target mismatch");
        }
        String original = UriUtils.decode(exposed.substring(prefix.length()), StandardCharsets.UTF_8);
        AgentResourceContent.text(original, null, "");
        if (!expose(server, original, false).equals(exposed)) {
            throw new IllegalArgumentException("Noncanonical resource identifier");
        }
        return original;
    }

    /**
     * Recover an authorized identifier expanded once from an upstream simple URI template.
     * Static template segments must match their canonical namespace encoding, while variable
     * captures preserve the client's single-encoded representation without extra decoding.
     * @param server fixed target name
     * @param exposed matched namespaced identifier
     * @param originalTemplate canonical upstream URI template
     * @return upstream identifier with variable encodings preserved
     */
    public static String original(final String server, final String exposed, final String originalTemplate) {
        String prefix = "mcp-resource://" + server + "/";
        if (Objects.isNull(server) || Objects.isNull(exposed) || Objects.isNull(originalTemplate) || !exposed.startsWith(prefix)) {
            throw new IllegalArgumentException("Resource target mismatch");
        }
        if (!VARIABLE.matcher(originalTemplate).find()) {
            return original(server, exposed);
        }
        Map<String, String> values = match(expose(server, originalTemplate, true), exposed)
                .orElseThrow(() -> new IllegalArgumentException("Invalid or ambiguous resource identifier"));
        values.values().forEach(AgentResourceNamespace::validateEncodedVariable);
        String original = VARIABLE.matcher(originalTemplate).replaceAll(variable -> Matcher.quoteReplacement(values.get(variable.group(1))));
        AgentResourceContent.text(original, null, "");
        return original;
    }

    static Set<String> validateTemplate(final String template, final String mimeType) {
        Set<String> names = VARIABLE.matcher(template).results().map(match -> match.group(1)).collect(java.util.stream.Collectors.toUnmodifiableSet());
        if (names.isEmpty()) {
            throw new IllegalArgumentException("Only simple URI template variables are supported");
        }
        // URI validation rejects leftover braces from unsupported template expressions.
        AgentResourceContent.text(VARIABLE.matcher(template).replaceAll("probe"), mimeType, "");
        return names;
    }

    static Optional<Map<String, String>> match(final String template, final String requested) {
        Matcher matcher = VARIABLE.matcher(template);
        List<String> segments = new ArrayList<>();
        List<String> names = new ArrayList<>();
        int offset = 0;
        while (matcher.find()) {
            segments.add(template.substring(offset, matcher.start()));
            names.add(matcher.group(1));
            offset = matcher.end();
        }
        String tail = template.substring(offset);
        if (names.isEmpty() || !requested.startsWith(segments.get(0)) || !requested.endsWith(tail)) {
            return Optional.empty();
        }
        return capture(requested, names, segments, requested.length() - tail.length());
    }

    private static Optional<Map<String, String>> capture(final String requested, final List<String> names, final List<String> segments, final int tailStart) {
        int[] ends = boundaries(requested, segments, tailStart);
        Map<String, String> captured = new LinkedHashMap<>();
        int start = segments.get(0).length();
        for (int i = 0; i < names.size(); i++) {
            if (ends[i] < start) {
                return Optional.empty();
            }
            String value = requested.substring(start, ends[i]);
            String previous = captured.putIfAbsent(names.get(i), value);
            if (value.contains("/") || Objects.nonNull(previous) && !previous.equals(value)) {
                return Optional.empty();
            }
            if (i + 1 < names.size()) {
                start = ends[i] + segments.get(i + 1).length();
            }
        }
        return Optional.of(Map.copyOf(captured));
    }

    // A separator such as %2F can also occur inside a variable. The earliest and latest
    // possible placements must agree, otherwise the advertised URI cannot identify one resource.
    private static int[] boundaries(final String requested, final List<String> segments, final int tailStart) {
        int[] ends = new int[segments.size()];
        ends[ends.length - 1] = tailStart;
        int start = segments.get(0).length();
        for (int i = 1; i < segments.size(); i++) {
            String separator = segments.get(i);
            int end = requested.indexOf(separator, start);
            ends[i - 1] = end;
            if (end < 0) {
                return ends;
            }
            start = end + separator.length();
        }
        for (int i = segments.size() - 1; i > 0; i--) {
            String separator = segments.get(i);
            if (requested.lastIndexOf(separator, ends[i] - separator.length()) != ends[i - 1]) {
                ends[i - 1] = -1;
                break;
            }
        }
        return ends;
    }

    private static void validateEncodedVariable(final String value) {
        ByteArrayOutputStream octets = new ByteArrayOutputStream();
        int index = 0;
        while (index < value.length()) {
            char ch = value.charAt(index);
            if (ch == '%') {
                if (index + 2 >= value.length() || !isHexDigit(value.charAt(index + 1)) || !isHexDigit(value.charAt(index + 2))) {
                    throw new IllegalArgumentException("Invalid percent encoding in template variable");
                }
                int octet = (Character.digit(value.charAt(index + 1), 16) << 4) + Character.digit(value.charAt(index + 2), 16);
                octets.write(octet);
                index += 3;
            } else if (isUnreserved(ch)) {
                flushUtf8(octets);
                index++;
            } else {
                throw new IllegalArgumentException("Unencoded character in template variable");
            }
        }
        flushUtf8(octets);
    }

    private static boolean isUnreserved(final char ch) {
        return (ch >= 'A' && ch <= 'Z') || (ch >= 'a' && ch <= 'z') || (ch >= '0' && ch <= '9')
                || ch == '-' || ch == '.' || ch == '_' || ch == '~';
    }

    private static void flushUtf8(final ByteArrayOutputStream octets) {
        if (octets.size() == 0) {
            return;
        }
        try {
            StandardCharsets.UTF_8.newDecoder()
                    .onMalformedInput(CodingErrorAction.REPORT)
                    .onUnmappableCharacter(CodingErrorAction.REPORT)
                    .decode(ByteBuffer.wrap(octets.toByteArray()));
            octets.reset();
        } catch (CharacterCodingException error) {
            throw new IllegalArgumentException("Invalid UTF-8 percent encoding in template variable", error);
        }
    }

    private static boolean isHexDigit(final char ch) {
        return (ch >= '0' && ch <= '9') || (ch >= 'a' && ch <= 'f') || (ch >= 'A' && ch <= 'F');
    }
}
