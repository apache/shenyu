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

package org.apache.shenyu.register.common.protocol;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ObjectNode;
import com.fasterxml.jackson.dataformat.yaml.YAMLMapper;
import com.networknt.schema.OutputFormat;
import com.networknt.schema.Schema;
import com.networknt.schema.SchemaRegistry;
import com.networknt.schema.SpecificationVersion;
import io.swagger.v3.parser.OpenAPIV3Parser;
import io.swagger.v3.parser.core.models.ParseOptions;
import io.swagger.v3.parser.core.models.SwaggerParseResult;
import org.apache.shenyu.register.common.enums.EventType;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

class RegistrationOpenApiTest {

    private static final ObjectMapper JSON = new ObjectMapper();

    private static final SchemaRegistry REGISTRY = SchemaRegistry.withDefaultDialect(SpecificationVersion.DRAFT_2020_12);

    private static final String RESOURCE_ROOT = "/registration/v1/";

    private static JsonNode contract;

    @BeforeAll
    static void readContract() throws IOException {
        final String source = read("openapi.yaml");
        final SwaggerParseResult parsed = new OpenAPIV3Parser().readContents(source, null, new ParseOptions());
        assertNotNull(parsed.getOpenAPI(), parsed.getMessages().toString());
        assertTrue(parsed.getMessages().isEmpty(), parsed.getMessages().toString());
        assertEquals("3.1.0", parsed.getOpenAPI().getOpenapi());
        contract = new YAMLMapper().readTree(source);
    }

    @Test
    void coversPublishedOperationsAndNegotiation() {
        final Set<String> published = new HashSet<>();
        contract.path("paths").fieldNames().forEachRemaining(published::add);
        assertEquals(Set.of(RegistrationProtocol.LOGIN_PATH, RegistrationProtocol.META_PATH, RegistrationProtocol.URI_PATH,
                RegistrationProtocol.API_DOC_PATH, RegistrationProtocol.DISCOVERY_CONFIG_PATH, RegistrationProtocol.MCP_TOOLS_PATH,
                RegistrationProtocol.OFFLINE_PATH, RegistrationProtocol.BEAT_URI_PATH, RegistrationFencingProtocol.TARGETS_PATH,
                RegistrationFencingProtocol.DISABLE_PATH, RegistrationFencingProtocol.REPLACE_PATH, RegistrationFencingProtocol.ACQUIRE_PATH,
                RegistrationFencingProtocol.MUTATE_PATH), published);
        assertTrue(contract.path("paths").path(RegistrationProtocol.LOGIN_PATH).path("get").path("deprecated").asBoolean());
        final JsonNode components = contract.path("components");
        final JsonNode legacy = components.path("parameters").path("LegacyVersion");
        assertEquals(RegistrationProtocol.VERSION_HEADER, legacy.path("name").textValue());
        assertFalse(legacy.path("required").booleanValue());
        assertTrue(components.path("parameters").path("FencingVersion").path("required").booleanValue());
        final JsonNode headers = components.path("responses").path("Accepted").path("headers");
        assertEquals(RegistrationProtocol.V1, headers.path(RegistrationProtocol.VERSION_HEADER).path("schema").path("const").textValue());
        assertEquals(RegistrationProtocol.V1_CAPABILITIES, headers.path(RegistrationProtocol.CAPABILITIES_HEADER).path("schema").path("example").textValue());
        final JsonNode events = components.at("/schemas/Uri/properties/eventType/enum");
        final Set<String> defined = new HashSet<>();
        events.forEach(value -> {
            if (value.isTextual()) {
                defined.add(value.textValue());
            }
        });
        assertEquals(Set.copyOf(Arrays.stream(EventType.values()).map(Enum::name).toList()), defined);
    }

    @Test
    void allLegacyFixturesMatchTheirEndpointSchemas() throws IOException {
        final Set<String> examples = new HashSet<>();
        for (JsonNode path : contract.path("paths")) {
            final JsonNode media = path.at("/post/requestBody/content/application~1json");
            for (JsonNode example : media.path("examples")) {
                final String file = example.path("externalValue").textValue();
                assertTrue(examples.add(file), file);
                final JsonNode value = JSON.readTree(read(file));
                final Schema schema = schema(media.path("schema").path("$ref").textValue());
                assertTrue(schema.validate(value, OutputFormat.BOOLEAN), file);
            }
        }
        assertEquals(Set.of("metadata.json", "uri.json", "uri-heartbeat.json", "offline.json", "api-doc.json",
                "discovery-config.json", "mcp.json", "heartbeat.json"), examples);
    }

    @Test
    void advertisesOnlySupportedReadinessCapabilitiesAtTheRegisteredOrigin() throws IOException {
        final Schema uri = schema("#/components/schemas/Uri");
        final ObjectNode instance = (ObjectNode) JSON.readTree(read("uri.json"));
        instance.putNull("eventType").putNull("readinessProbe");
        assertTrue(uri.validate(instance, OutputFormat.BOOLEAN));
        final ObjectNode probe = instance.putObject("readinessProbe").put("type", "TCP");
        assertTrue(uri.validate(instance, OutputFormat.BOOLEAN));
        probe.put("host", "another-host");
        assertFalse(uri.validate(instance, OutputFormat.BOOLEAN));
        probe.remove("host");
        probe.put("type", "HTTP").put("method", "HEAD").put("path", "/ready").put("expectedStatus", "204");
        assertTrue(uri.validate(instance, OutputFormat.BOOLEAN));
        probe.put("path", "/ready?query");
        assertFalse(uri.validate(instance, OutputFormat.BOOLEAN));
        probe.put("path", "/ready").put("credentialRef", "secret");
        assertFalse(uri.validate(instance, OutputFormat.BOOLEAN));
    }

    @Test
    void rejectsIncompatiblePayloadsAndRetainsV1Additions() throws IOException {
        final Schema uri = schema("#/components/schemas/Uri");
        final ObjectNode instance = (ObjectNode) JSON.readTree(read("uri.json"));
        instance.put("unknownFutureField", true);
        assertTrue(uri.validate(instance, OutputFormat.BOOLEAN));
        instance.put("port", "18080");
        assertFalse(uri.validate(instance, OutputFormat.BOOLEAN));
        instance.put("port", 18080).put("eventType", "SOME_FUTURE_EVENT");
        assertFalse(uri.validate(instance, OutputFormat.BOOLEAN));
        instance.remove(List.of("appName", "contextPath", "eventType"));
        assertFalse(uri.validate(instance, OutputFormat.BOOLEAN));
        final ObjectNode beat = (ObjectNode) JSON.readTree(read("heartbeat.json"));
        beat.put("instancePort", 19195);
        assertFalse(schema("#/components/schemas/GatewayBeat").validate(beat, OutputFormat.BOOLEAN));
        final ObjectNode acquire = JSON.createObjectNode().put("domainId", "example").put("targetId", "target")
                .put("startupId", "c4dacae8-57aa-4369-a782-be4ef572c5c8").put("expectedGeneration", "0");
        final Schema session = schema("#/components/schemas/Acquire");
        assertTrue(session.validate(acquire, OutputFormat.BOOLEAN));
        assertFalse(session.validate(acquire.put("expectedGeneration", 0), OutputFormat.BOOLEAN));
    }

    private static Schema schema(final String reference) {
        final ObjectNode root = JSON.createObjectNode();
        root.put("$ref", reference);
        root.set("components", contract.path("components"));
        return REGISTRY.getSchema(root);
    }

    private static String read(final String file) throws IOException {
        try (InputStream input = RegistrationOpenApiTest.class.getResourceAsStream(RESOURCE_ROOT + file)) {
            assertNotNull(input, file);
            return new String(input.readAllBytes(), StandardCharsets.UTF_8);
        }
    }
}
