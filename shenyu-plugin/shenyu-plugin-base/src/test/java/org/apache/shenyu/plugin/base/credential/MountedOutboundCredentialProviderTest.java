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

import com.fasterxml.jackson.databind.ObjectMapper;
import org.apache.shenyu.plugin.api.credential.OutboundCredentialTarget;
import org.apache.shenyu.plugin.api.credential.OutboundCredentialTarget.Capability;
import org.apache.shenyu.plugin.api.credential.PreparedOutboundCredential;
import org.apache.shenyu.plugin.api.credential.PreparedOutboundCredential.Lease;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;

import java.io.IOException;
import java.net.URI;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.Map;
import java.util.function.Function;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Tests loading and independently checking mounted credential documents.
 */
class MountedOutboundCredentialProviderTest {

    private static final ObjectMapper JSON = new ObjectMapper();

    private static final URI ENDPOINT = URI.create("https://backend.test:8443/v1");

    private static final String OWNER = "selector-1";

    private static final String NAMESPACE = "tenant-1";

    private static final String REFERENCE = "accounts/one";

    private static final String FIRST_VERSION = "v1";

    private static final String MATERIAL = "sample-credential";

    private static final int MAX_DOCUMENT_BYTES = 4096;

    @Test
    void testPreparesOnlyTheRequestedVersion(final @TempDir Path mount) throws IOException {
        writeDocument(mount, FIRST_VERSION, aiDocument(FIRST_VERSION, MATERIAL));
        writeDocument(mount, "v2", aiDocument("v2", "sample-replacement"));
        MountedOutboundCredentialProvider provider = new MountedOutboundCredentialProvider(mount);

        assertPreparedMaterial(MATERIAL, provider, aiTarget(FIRST_VERSION));
        assertPreparedMaterial("sample-replacement", provider, aiTarget("v2"));
        assertUnavailable(provider, aiTarget("v3"));
    }

    @Test
    void testLoadsLegacyMcpDocumentWithoutOpenAiFields(final @TempDir Path mount) throws IOException {
        OutboundCredentialTarget target = new OutboundCredentialTarget(Capability.MCP_BEARER, "", OWNER, ENDPOINT, REFERENCE, FIRST_VERSION);
        writeDocument(mount, FIRST_VERSION, Map.of(
                "name", OWNER,
                "endpoint", ENDPOINT.toString(),
                "credentialRef", REFERENCE,
                "credentialVersion", FIRST_VERSION,
                "bearerToken", MATERIAL));

        assertPreparedMaterial(MATERIAL, new MountedOutboundCredentialProvider(mount), target);
    }

    @ParameterizedTest
    @CsvSource({
        "name,selector-2",
        "namespaceId,tenant-2",
        "provider,other",
        "endpoint,https://backend.test:9443/v1",
        "credentialRef,accounts/two",
        "credentialVersion,v2"
    })
    void testRejectsDocumentBoundToADifferentTarget(final String field, final String value, final @TempDir Path mount) throws IOException {
        Map<String, Object> document = aiDocument(FIRST_VERSION, MATERIAL);
        document.put(field, value);
        writeDocument(mount, FIRST_VERSION, document);

        assertUnavailable(new MountedOutboundCredentialProvider(mount), aiTarget(FIRST_VERSION));
    }

    @ParameterizedTest
    @ValueSource(strings = {"apiKey", "namespaceId"})
    void testRejectsMissingRequiredFields(final String field, final @TempDir Path mount) throws IOException {
        Map<String, Object> document = aiDocument(FIRST_VERSION, MATERIAL);
        document.remove(field);
        writeDocument(mount, FIRST_VERSION, document);

        assertUnavailable(new MountedOutboundCredentialProvider(mount), aiTarget(FIRST_VERSION));
    }

    @Test
    void testRejectsDocumentsWithUnexpectedFields(final @TempDir Path mount) throws IOException {
        Map<String, Object> document = aiDocument(FIRST_VERSION, MATERIAL);
        document.put("extra", "value");
        writeDocument(mount, FIRST_VERSION, document);

        assertUnavailable(new MountedOutboundCredentialProvider(mount), aiTarget(FIRST_VERSION));
    }

    @Test
    void testRejectsNonTextCredentialMaterial(final @TempDir Path mount) throws IOException {
        Map<String, Object> document = aiDocument(FIRST_VERSION, MATERIAL);
        document.put("apiKey", 123);
        writeDocument(mount, FIRST_VERSION, document);

        assertUnavailable(new MountedOutboundCredentialProvider(mount), aiTarget(FIRST_VERSION));
    }

    @Test
    void testRejectsTrailingDataAfterAValidDocument(final @TempDir Path mount) throws IOException {
        Path file = writeDocument(mount, FIRST_VERSION, aiDocument(FIRST_VERSION, MATERIAL));
        Files.writeString(file, Files.readString(file) + " {}");

        assertUnavailable(new MountedOutboundCredentialProvider(mount), aiTarget(FIRST_VERSION));
    }

    @Test
    void testEnforcesTheDocumentByteLimit(final @TempDir Path mount) throws IOException {
        Path file = writeDocument(mount, FIRST_VERSION, aiDocument(FIRST_VERSION, MATERIAL));
        String document = Files.readString(file);
        String atLimit = document + " ".repeat(MAX_DOCUMENT_BYTES - document.length());
        Files.writeString(file, atLimit);
        MountedOutboundCredentialProvider provider = new MountedOutboundCredentialProvider(mount);
        OutboundCredentialTarget target = aiTarget(FIRST_VERSION);

        assertPreparedMaterial(MATERIAL, provider, target);

        Files.writeString(file, atLimit + " ");
        assertUnavailable(provider, target);
    }

    @Test
    void testMountMustBeAnExistingDirectory(final @TempDir Path mount) throws IOException {
        Path regularFile = Files.createFile(mount.resolve("not-a-directory"));
        Path missing = mount.resolve("missing");

        assertThrows(IllegalArgumentException.class, () -> new MountedOutboundCredentialProvider(regularFile));
        assertThrows(IllegalArgumentException.class, () -> new MountedOutboundCredentialProvider(missing));
    }

    private static void assertPreparedMaterial(final String material, final MountedOutboundCredentialProvider provider, final OutboundCredentialTarget target) {
        try (PreparedOutboundCredential prepared = provider.prepare(target);
                Lease lease = prepared.acquire(target)) {
            assertEquals(material, lease.apply(Function.identity()));
        }
    }

    private static void assertUnavailable(final MountedOutboundCredentialProvider provider, final OutboundCredentialTarget target) {
        SecurityException failure = assertThrows(SecurityException.class, () -> provider.prepare(target));

        assertEquals("Service credential resolution failed", failure.getMessage());
        assertNull(failure.getCause());
    }

    private static OutboundCredentialTarget aiTarget(final String version) {
        return new OutboundCredentialTarget(Capability.AI_OPENAI, NAMESPACE, OWNER, ENDPOINT, REFERENCE, version);
    }

    private static Map<String, Object> aiDocument(final String version, final String material) {
        return new HashMap<>(Map.of(
                "name", OWNER,
                "namespaceId", NAMESPACE,
                "provider", "openai",
                "endpoint", ENDPOINT.toString(),
                "credentialRef", REFERENCE,
                "credentialVersion", version,
                "apiKey", material));
    }

    private static Path writeDocument(final Path mount, final String version, final Map<String, ?> document) throws IOException {
        Path directory = Files.createDirectories(mount.resolve(REFERENCE));
        return Files.writeString(directory.resolve(version + ".json"), JSON.writeValueAsString(document));
    }
}
