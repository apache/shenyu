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

package org.apache.shenyu.plugin.base.credential;

import com.fasterxml.jackson.core.JsonParser;
import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import org.apache.shenyu.plugin.api.credential.OutboundCredentialProvider;
import org.apache.shenyu.plugin.api.credential.OutboundCredentialTarget;
import org.apache.shenyu.plugin.api.credential.OutboundCredentialTarget.Capability;
import org.apache.shenyu.plugin.api.credential.PreparedOutboundCredential;

import java.io.IOException;
import java.io.InputStream;
import java.net.URI;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashSet;
import java.util.Objects;
import java.util.Set;

/** A bounded, independently target-bound credential document mounted by the gateway operator. */
public final class MountedOutboundCredentialProvider implements OutboundCredentialProvider {

    private static final int MAX_FILE_BYTES = 4096;

    private static final String VERSION = "credentialVersion";

    private static final String REFERENCE = "credentialRef";

    private static final String ENDPOINT = "endpoint";

    private static final String NAME = "name";

    private static final String NAMESPACE = "namespaceId";

    private static final String PROVIDER = "provider";

    private static final String BEARER = "bearerToken";

    private static final String API_KEY = "apiKey";

    private static final ObjectMapper JSON = new ObjectMapper().enable(JsonParser.Feature.STRICT_DUPLICATE_DETECTION)
            .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS);

    private static final Set<String> MCP_FIELDS = Set.of(NAME, ENDPOINT, REFERENCE, VERSION, BEARER);

    private static final Set<String> AI_FIELDS = Set.of(NAME, ENDPOINT, REFERENCE, VERSION, NAMESPACE, PROVIDER, API_KEY);

    private final Path directory;

    /**
     * Open a deployment-owned credential directory.
     * @param directory trusted mount
     */
    public MountedOutboundCredentialProvider(final Path directory) {
        try {
            this.directory = directory.toRealPath();
            if (!Files.isDirectory(this.directory)) {
                throw new IOException();
            }
        } catch (IOException | RuntimeException e) {
            throw new IllegalArgumentException("Cannot access credential directory");
        }
    }

    @Override
    public PreparedOutboundCredential prepare(final OutboundCredentialTarget target) {
        try {
            JsonNode document = read(target);
            boolean mcp = target.capability() == Capability.MCP_BEARER;
            validateFields(document, mcp ? MCP_FIELDS : AI_FIELDS);
            OutboundCredentialTarget binding = new OutboundCredentialTarget(target.capability(), mcp ? "" : document.get(NAMESPACE).textValue(),
                    document.get(NAME).textValue(), URI.create(document.get(ENDPOINT).textValue()),
                    document.get(REFERENCE).textValue(), document.get(VERSION).textValue());
            if (!target.equals(binding) || !mcp && !providerName(target).equals(document.get(PROVIDER).textValue())) {
                throw new IllegalArgumentException();
            }
            return new PreparedOutboundCredential(binding, document.get(mcp ? BEARER : API_KEY).textValue());
        } catch (IOException | RuntimeException e) {
            // Filesystem paths, parsed source fragments and provider exceptions can all include a credential.
            throw new SecurityException("Service credential resolution failed");
        }
    }

    private static String providerName(final OutboundCredentialTarget target) {
        return switch (target.capability()) {
            case AI_OPENAI -> "openai";
            case AI_DEEPSEEK -> "deepseek";
            case MCP_BEARER -> throw new IllegalArgumentException("Unexpected AI credential capability");
        };
    }

    private JsonNode read(final OutboundCredentialTarget target) throws IOException {
        Path file = directory.resolve(target.reference()).resolve(target.version() + ".json").normalize();
        if (!file.startsWith(directory) || !file.toRealPath().startsWith(directory)) {
            throw new IOException();
        }
        try (InputStream input = Files.newInputStream(file)) {
            byte[] bytes = input.readNBytes(MAX_FILE_BYTES + 1);
            if (bytes.length > MAX_FILE_BYTES) {
                throw new IOException();
            }
            return JSON.readTree(bytes);
        }
    }

    private static void validateFields(final JsonNode document, final Set<String> expected) {
        if (Objects.isNull(document) || !document.isObject()) {
            throw new IllegalArgumentException();
        }
        Set<String> fields = new HashSet<>();
        document.fieldNames().forEachRemaining(fields::add);
        if (!expected.equals(fields) || fields.stream().anyMatch(field -> !document.get(field).isTextual())) {
            throw new IllegalArgumentException();
        }
    }
}
