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
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Reversible resource namespace; identifiers are never network destinations.
 * URI templates support only simple named variables, as local providers do.
 */
public final class AgentResourceNamespace {

    private static final Pattern VARIABLE = Pattern.compile("\\{[A-Za-z_][A-Za-z0-9_]*\\}");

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
        StringBuilder regex = new StringBuilder();
        List<String> segments = new ArrayList<>();
        List<String> variables = new ArrayList<>();
        Matcher matcher = VARIABLE.matcher(originalTemplate);
        int offset = 0;
        while (matcher.find()) {
            String literal = originalTemplate.substring(offset, matcher.start());
            segments.add(literal);
            regex.append(Pattern.quote(UriUtils.encode(literal, StandardCharsets.UTF_8)));
            String token = matcher.group();
            variables.add(token.substring(1, token.length() - 1));
            regex.append("([^/]*)");
            offset = matcher.end();
        }
        String tail = originalTemplate.substring(offset);
        segments.add(tail);
        regex.append(Pattern.quote(UriUtils.encode(tail, StandardCharsets.UTF_8)));
        if (variables.isEmpty()) {
            return original(server, exposed);
        }
        Matcher matched = Pattern.compile(regex.toString()).matcher(exposed.substring(prefix.length()));
        if (!matched.matches()) {
            throw new IllegalArgumentException("Noncanonical resource identifier");
        }
        Map<String, String> captured = new LinkedHashMap<>();
        StringBuilder reconstructed = new StringBuilder();
        for (int i = 0; i < variables.size(); i++) {
            String name = variables.get(i);
            String value = matched.group(i + 1);
            validateEncodedVariable(value);
            String previous = captured.putIfAbsent(name, value);
            if (Objects.nonNull(previous) && !previous.equals(value)) {
                throw new IllegalArgumentException("Inconsistent template variable value");
            }
            reconstructed.append(segments.get(i)).append(value);
        }
        reconstructed.append(tail);
        String original = reconstructed.toString();
        AgentResourceContent.text(original, null, "");
        return original;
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
