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

package org.apache.shenyu.admin.service.manager.impl;

import com.google.gson.JsonArray;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import org.apache.shenyu.admin.model.bean.DocInfo;
import org.apache.shenyu.admin.model.bean.DocItem;
import org.apache.shenyu.admin.model.bean.DocParameter;
import org.apache.shenyu.common.enums.SwaggerVersion;
import org.apache.shenyu.common.utils.GsonUtils;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.InjectMocks;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;

@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public class SwaggerDocParserTest {

    public static final String DOC_INFO_JSON = "{\n"
            + "  \"openapi\": \"3.0.1\",\n"
            + "  \"info\": {\n"
            + "    \"title\": \"shenyu-examples-http-swagger3 API\",\n"
            + "    \"description\": \"shenyu-examples-http-swagger3 API\",\n"
            + "    \"version\": \"3.0.1\",\n"
            + "    \"contact\": {\n"
            + "      \"name\": \"ShenYu\",\n"
            + "      \"url\": \"https://github.com/apache/shenyu\",\n"
            + "      \"email\": \"dev@shenyu.apache.org\"\n"
            + "    }\n"
            + "  },\n"
            + "  \"servers\": [\n"
            + "    {\n"
            + "      \"url\": \"http://127.0.0.1:8190\",\n"
            + "      \"description\": \"Local server\"\n"
            + "    }\n"
            + "  ],\n"
            + "  \"tags\": [\n"
            + "    {\n"
            + "      \"name\": \"Order API\",\n"
            + "      \"description\": \"Order Controller\"\n"
            + "    }\n"
            + "  ],\n"
            + "  \"paths\": {\n"
            + "    \"/order/path/{id}/{name}\": {\n"
            + "      \"get\": {\n"
            + "        \"tags\": [\"Order API\"],\n"
            + "        \"summary\": \"Get path variable\",\n"
            + "        \"parameters\": [\n"
            + "          {\n"
            + "            \"name\": \"id\",\n"
            + "            \"in\": \"path\",\n"
            + "            \"required\": true,\n"
            + "            \"schema\": {\n"
            + "              \"type\": \"string\"\n"
            + "            }\n"
            + "          },\n"
            + "          {\n"
            + "            \"name\": \"name\",\n"
            + "            \"in\": \"path\",\n"
            + "            \"required\": true,\n"
            + "            \"schema\": {\n"
            + "              \"type\": \"string\"\n"
            + "            }\n"
            + "          }\n"
            + "        ],\n"
            + "        \"responses\": {\n"
            + "          \"200\": {\n"
            + "            \"description\": \"Successful response\",\n"
            + "            \"content\": {\n"
            + "              \"application/json\": {\n"
            + "                \"schema\": {\n"
            + "                  \"$ref\": \"#/components/schemas/OrderDTO\"\n"
            + "                }\n"
            + "              }\n"
            + "            }\n"
            + "          }\n"
            + "        }\n"
            + "      }\n"
            + "    }\n"
            + "  },\n"
            + "  \"components\": {\n"
            + "    \"schemas\": {\n"
            + "      \"OrderDTO\": {\n"
            + "        \"type\": \"object\",\n"
            + "        \"required\": [\"id\", \"name\"],\n"
            + "        \"properties\": {\n"
            + "          \"id\": {\n"
            + "            \"type\": \"string\",\n"
            + "            \"example\": \"100000\"\n"
            + "          },\n"
            + "          \"name\": {\n"
            + "            \"type\": \"string\",\n"
            + "            \"example\": \"jack\"\n"
            + "          }\n"
            + "        }\n"
            + "      }\n"
            + "    }\n"
            + "  }\n"
            + "}\n";

    @InjectMocks
    private SwaggerDocParser swaggerDocParser;

    @Test
    public void testParseJson() {
        JsonObject docRoot = GsonUtils.getInstance().fromJson(DOC_INFO_JSON, JsonObject.class);
        docRoot.addProperty("basePath", "/" + "testClusterName");
        DocInfo docInfo = swaggerDocParser.parseJson(docRoot);
        assert docInfo.getDocModuleList().get(0).getModule().equals("Order API");
    }

    @ParameterizedTest
    @CsvSource({"post, false", "get, false", "post, true"})
    public void testParsePathWithSharedParameters(final String method, final boolean swagger2) {
        String documentVersion = swagger2 ? "\"swagger\": \"2.0\", \"basePath\": \"/v1/\""
                : "\"openapi\": \"3.0.3\", \"servers\": [{\"url\": \"/v1/\"}]";
        String parameterType = swagger2 ? "\"type\": \"integer\"" : "\"schema\": {\"type\": \"integer\"}";
        JsonObject docRoot = GsonUtils.getInstance().fromJson("""
                {
                  %s,
                  "info": {"title": "Widgets API", "version": "1.0"},
                  "paths": {
                    "/widgets": {
                      "parameters": [{"name": "limit", "in": "query", %s}],
                      "%s": {"summary": "Widgets", "responses": {"200": {"description": "OK"}}}
                    }
                  }
                }
                """.formatted(documentVersion, parameterType, method), JsonObject.class);

        DocInfo docInfo = swaggerDocParser.parseJson(docRoot);

        DocItem item = docInfo.getDocModuleList().get(0).getDocItems().get(0);
        assertEquals("/v1/widgets", item.getName());
        assertEquals(List.of(method), item.getHttpMethodList());
    }

    @Test
    public void testParsePathKeepsOperationOrder() {
        JsonObject docRoot = GsonUtils.getInstance().fromJson("""
                {
                  "openapi": "3.0.3",
                  "info": {"title": "Widgets API", "version": "1.0"},
                  "paths": {
                    "/widgets": {
                      "trace": {"summary": "Trace widgets", "responses": {"200": {"description": "OK"}}},
                      "get": {"summary": "Get widgets", "responses": {"200": {"description": "OK"}}}
                    }
                  }
                }
                """, JsonObject.class);

        DocInfo docInfo = swaggerDocParser.parseJson(docRoot);

        DocItem item = docInfo.getDocModuleList().get(0).getDocItems().get(0);
        assertEquals(List.of("get", "trace"), item.getHttpMethodList());
        assertEquals("Get widgets", item.getSummary());
    }

    @ParameterizedTest
    @CsvSource({
            "http://localhost:8190, /orders",
            "/, /orders",
            "/v1, /v1/orders",
            "http://localhost:8190/v1/, /v1/orders",
            "/services//v1/, /services//v1/orders"
    })
    public void testOpenApiOperationPath(final String serverUrl, final String expectedPath) {
        JsonObject docRoot = new JsonObject();
        docRoot.addProperty("openapi", "3.0.3");
        JsonObject server = new JsonObject();
        server.addProperty("url", serverUrl);
        JsonArray servers = new JsonArray();
        servers.add(server);
        docRoot.add("servers", servers);
        assertOperationPath(docRoot, "/orders", expectedPath);
    }

    @ParameterizedTest
    @CsvSource({
            "/, /orders, /orders",
            "/v2, /orders, /v2/orders",
            "/v2/, /orders, /v2/orders",
            "/v2/, /, /v2/",
            "/v2/, /orders//today, /v2/orders//today"
    })
    public void testSwaggerOperationPath(final String basePath, final String operationPath, final String expectedPath) {
        JsonObject docRoot = new JsonObject();
        docRoot.addProperty("swagger", "2.0");
        docRoot.addProperty("basePath", basePath);
        assertOperationPath(docRoot, operationPath, expectedPath);
    }

    @ParameterizedTest
    @CsvSource({
            "false, false, false, 201, createdId",
            "true, false, false, 201, createdId",
            "false, true, false, 201, createdId",
            "false, true, true, 201, okId",
            "false, false, false, 400, ''"
    })
    public void testImportsSchemaFromSuccessfulResponse(final boolean swagger, final boolean includeOk, final boolean okHasSchema,
                                                        final String status, final String expectedField) {
        JsonObject docRoot = new JsonObject();
        docRoot.addProperty(swagger ? "swagger" : "openapi", swagger ? "2.0" : "3.0.3");
        JsonObject schemas = new JsonObject();
        schemas.add("Created", responseModel("createdId"));
        schemas.add("Ok", responseModel("okId"));
        if (swagger) {
            docRoot.add("definitions", schemas);
        } else {
            JsonObject components = new JsonObject();
            components.add("schemas", schemas);
            docRoot.add("components", components);
        }
        JsonObject responses = new JsonObject();
        responses.add(status, responseWithSchema(swagger, "Created"));
        if (includeOk) {
            responses.add("200", okHasSchema ? responseWithSchema(swagger, "Ok") : new JsonObject());
        }
        assertResponseFields(docRoot, responses, expectedField.isEmpty() ? List.of() : List.of(expectedField));
    }

    @ParameterizedTest
    @ValueSource(strings = {"{\"type\":\"array\"}", "{\"type\":\"array\",\"items\":true}", "{\"type\":\"array\",\"items\":{}}",
            "false", "{\"type\":\"array\",\"items\":{\"$ref\":\"\"}}",
            "{\"$ref\":\"./shared.yaml#/components/schemas/Accepted\"}", "{\"$ref\":\"#/components/schemas/Missing\"}"})
    public void testOpenApi31SkipsUnusableResponseSchema(final String schema) {
        JsonObject docRoot = GsonUtils.getInstance().fromJson("""
                {"openapi":"3.1.0","components":{"schemas":{}}}
                """, JsonObject.class);
        docRoot.getAsJsonObject("components").getAsJsonObject("schemas").add("Created", responseModel("createdId"));
        JsonObject responses = new JsonObject();
        JsonObject response = responseWithSchema(false, "Created");
        response.getAsJsonObject("content").getAsJsonObject("application/json")
                .add("schema", GsonUtils.getInstance().fromJson(schema, JsonElement.class));
        responses.add("201", response);
        assertResponseFields(docRoot, responses, List.of());

        responses.add("202", responseWithSchema(false, "Created"));
        assertResponseFields(docRoot, responses, List.of("createdId"));
    }

    @Test
    public void testOpenApi31ImportsReferencedArrayItems() {
        JsonObject docRoot = GsonUtils.getInstance().fromJson("""
                {"openapi":"3.1.0","components":{"schemas":{}}}
                """, JsonObject.class);
        docRoot.getAsJsonObject("components").getAsJsonObject("schemas").add("Created", responseModel("createdId"));
        JsonObject responses = GsonUtils.getInstance().fromJson("""
                {"201":{"description":"Created","content":{"application/json":{"schema":{
                  "type":"array","items":{"$ref":"#/components/schemas/Created"}
                }}}}}
                """, JsonObject.class);
        List<DocParameter> fields = responseFields(docRoot, responses);
        assertEquals(1, fields.size());
        assertEquals("items", fields.get(0).getName());
        assertEquals(List.of("createdId"), fields.get(0).getRefs().stream().map(DocParameter::getName).toList());
    }

    private void assertResponseFields(final JsonObject docRoot, final JsonObject responses, final List<String> expectedFields) {
        assertEquals(expectedFields, responseFields(docRoot, responses).stream().map(DocParameter::getName).toList());
    }

    private List<DocParameter> responseFields(final JsonObject docRoot, final JsonObject responses) {
        JsonObject operation = new JsonObject();
        operation.add("responses", responses);
        JsonObject pathItem = new JsonObject();
        pathItem.add("post", operation);
        JsonObject paths = new JsonObject();
        paths.add("/orders", pathItem);
        docRoot.add("paths", paths);

        DocInfo result = swaggerDocParser.parseJson(docRoot);
        return result.getDocModuleList().get(0).getDocItems().get(0).getResponseParameters();
    }

    private JsonObject responseModel(final String fieldName) {
        JsonObject field = new JsonObject();
        field.addProperty("type", "string");
        JsonObject properties = new JsonObject();
        properties.add(fieldName, field);
        JsonObject model = new JsonObject();
        model.addProperty("type", "object");
        model.add("properties", properties);
        return model;
    }

    private JsonObject responseWithSchema(final boolean swagger, final String name) {
        JsonObject schema = new JsonObject();
        schema.addProperty("$ref", (swagger ? "#/definitions/" : "#/components/schemas/") + name);
        JsonObject response = new JsonObject();
        response.addProperty("description", "Response");
        if (swagger) {
            response.add("schema", schema);
        } else {
            JsonObject mediaType = new JsonObject();
            mediaType.add("schema", schema);
            JsonObject content = new JsonObject();
            content.add("application/json", mediaType);
            response.add("content", content);
        }
        return response;
    }

    private void assertOperationPath(final JsonObject docRoot, final String operationPath, final String expectedPath) {
        JsonObject pathItem = new JsonObject();
        pathItem.add("get", new JsonObject());
        JsonObject paths = new JsonObject();
        paths.add(operationPath, pathItem);
        docRoot.add("paths", paths);
        DocInfo result = swaggerDocParser.parseJson(docRoot);
        assertEquals(expectedPath, result.getDocModuleList().get(0).getDocItems().get(0).getName());
    }

    @ParameterizedTest
    @ValueSource(strings = {"put", "post"})
    void testSwagger2UploadPreservesDeclaredMethod(final String method) {
        JsonObject root = GsonUtils.getInstance().fromJson("""
                {
                  "swagger": "2.0",
                  "info": {"title": "Uploads", "version": "1"},
                  "paths": {"/files": {"%s": {
                    "consumes": ["multipart/form-data"],
                    "parameters": [{"name": "file", "in": "formData", "type": "file", "required": true}],
                    "responses": {"200": {"description": "OK"}}
                  }}}
                }
                """.formatted(method), JsonObject.class);
        DocItem item = swaggerDocParser.parseJson(root).getDocModuleList().get(0).getDocItems().get(0);
        assertTrue(item.isUploadRequest());
        assertEquals(List.of(method), List.copyOf(item.getHttpMethodList()));
    }

    @Test
    void testOpenApiInlineOperationParameters() {
        JsonObject root = GsonUtils.getInstance().fromJson("""
                {
                  "openapi": "3.0.3",
                  "info": {"title": "Orders", "version": "1"},
                  "paths": {"/orders/{id}": {
                    "parameters": [{"name": "id", "in": "path", "required": true, "schema": {"type": "integer"}}],
                    "get": {
                    "parameters": [
                      {"name": "id", "in": "path", "required": true, "schema": {"type": "integer"}},
                      {"name": "limit", "in": "query", "schema": {"type": "integer"}},
                      {"name": "X-Region", "in": "header", "required": true,
                       "description": "Region code", "schema": {"type": "string", "maxLength": 8}}
                    ],
                    "responses": {"200": {"description": "OK"}}
                  }}}
                }
                """, JsonObject.class);
        DocItem item = swaggerDocParser.parseJson(root).getDocModuleList().get(0).getDocItems().get(0);
        assertEquals(List.of("get"), item.getHttpMethodList());
        assertEquals(List.of("id", "limit"), item.getRequestParameters().stream().map(DocParameter::getName).toList());
        assertEquals(List.of("integer", "integer"), item.getRequestParameters().stream().map(DocParameter::getType).toList());
        assertTrue(item.getRequestParameters().get(0).isRequired());
        assertEquals(1, item.getRequestHeaders().size());
        DocParameter header = item.getRequestHeaders().get(0);
        assertEquals("X-Region", header.getName());
        assertEquals("string", header.getType());
        assertEquals("8", header.getMaxLength());
        assertEquals("Region code", header.getDescription());
        assertTrue(header.isRequired());
    }

    @Test
    void resolvesSwagger2OperationParameters() {
        JsonObject root = GsonUtils.getInstance().fromJson("""
                {
                  "swagger": "2.0",
                  "info": {"title": "Orders", "version": "1"},
                  "paths": {"/orders": {"get": {
                    "parameters": [
                      {"$ref": "#/parameters/PageSize"},
                      {"$ref": "#/parameters/Region"}
                    ],
                    "responses": {"200": {"description": "OK"}}
                  }}},
                  "parameters": {
                    "PageSize": {"name": "limit", "in": "query", "type": "integer"},
                    "Region": {"name": "X-Region", "in": "header", "required": true, "type": "string"}
                  }
                }
                """, JsonObject.class);
        DocItem item = swaggerDocParser.parseJson(root).getDocModuleList().get(0).getDocItems().get(0);
        assertEquals(List.of("limit"), item.getRequestParameters().stream().map(DocParameter::getName).toList());
        assertEquals("integer", item.getRequestParameters().get(0).getType());
        assertEquals("X-Region", item.getRequestHeaders().get(0).getName());
        assertTrue(item.getRequestHeaders().get(0).isRequired());
    }

    @Test
    void testOpenApiSchemaReferenceWithScalarSibling() {
        JsonObject root = GsonUtils.getInstance().fromJson("""
                {
                  "openapi": "3.1.0",
                  "info": {"title": "Orders", "version": "1"},
                  "paths": {"/orders": {"get": {
                    "parameters": [
                      {"name": "limit", "in": "query",
                       "schema": {"$ref": "#/components/schemas/Limit", "type": "number"}}
                    ],
                    "responses": {"200": {"description": "OK"}}
                  }}},
                  "components": {"schemas": {"Limit": {"type": "integer", "maximum": 100}}}
                }
                """, JsonObject.class);
        SwaggerDocParser parser = spy(new SwaggerDocParser());
        DocItem item = parser.parseJson(root).getDocModuleList().get(0).getDocItems().get(0);
        verify(parser).buildDocParameters("Limit", root, true, SwaggerVersion.V3);
        assertTrue(item.getRequestParameters().isEmpty());
    }

    @Test
    void testSwaggerBodyReferenceAndDirectHeader() {
        JsonObject root = GsonUtils.getInstance().fromJson("""
                {
                  "swagger": "2.0",
                  "info": {"title": "Orders", "version": "1"},
                  "paths": {"/orders": {"post": {
                    "parameters": [
                      {"name": "order", "in": "body", "schema": {"$ref": "#/definitions/Order"}},
                      {"name": "X-Region", "in": "header", "type": "string", "maxLength": 8}
                    ],
                    "responses": {"200": {"description": "OK"}}
                  }}},
                  "definitions": {"Order": {"type": "object", "properties": {"id": {"type": "integer"}}}}
                }
                """, JsonObject.class);
        DocItem item = swaggerDocParser.parseJson(root).getDocModuleList().get(0).getDocItems().get(0);
        assertEquals(List.of("id"), item.getRequestParameters().stream().map(DocParameter::getName).toList());
        assertEquals(1, item.getRequestHeaders().size());
        DocParameter header = item.getRequestHeaders().get(0);
        assertEquals("X-Region", header.getName());
        assertEquals("8", header.getMaxLength());
    }

    @Test
    void testMutuallyRecursiveOpenApiRefsTerminate() {
        JsonObject root = GsonUtils.getInstance().fromJson("""
                {
                  "openapi": "3.0.3",
                  "info": {"title": "Orders", "version": "1"},
                  "paths": {"/orders": {"get": {
                    "responses": {"200": {"description": "OK",
                      "content": {"application/json": {"schema": {"$ref": "#/components/schemas/Order"}}}}}
                  }}},
                  "components": {"schemas": {
                    "Order": {"type": "object", "properties": {
                      "customer": {"$ref": "#/components/schemas/Customer"}}},
                    "Customer": {"type": "object", "properties": {
                      "lastOrder": {"$ref": "#/components/schemas/Order"},
                      "name": {"type": "string"}}}
                  }}
                }
                """, JsonObject.class);

        DocItem item = swaggerDocParser.parseJson(root).getDocModuleList().get(0).getDocItems().get(0);

        List<DocParameter> response = item.getResponseParameters();
        assertEquals(List.of("customer"), names(response));
        List<DocParameter> customer = response.get(0).getRefs();
        assertEquals(List.of("lastOrder", "name"), names(customer));
        // The repeated Order is listed once more, but its references are not expanded again.
        assertEquals(List.of("customer"), names(customer.get(0).getRefs()));
        assertNull(customer.get(0).getRefs().get(0).getRefs());
    }

    @Test
    void testMutuallyRecursiveSwagger2RefsTerminate() {
        JsonObject root = GsonUtils.getInstance().fromJson("""
                {
                  "swagger": "2.0",
                  "info": {"title": "Nodes", "version": "1"},
                  "paths": {"/nodes": {"get": {
                    "parameters": [{"name": "node", "in": "body", "schema": {"$ref": "#/definitions/Node"}}],
                    "responses": {"200": {"description": "OK", "schema": {"$ref": "#/definitions/Node"}}}
                  }}},
                  "definitions": {
                    "Node": {"type": "object", "properties": {"edge": {"$ref": "#/definitions/Edge"}}},
                    "Edge": {"type": "object", "properties": {"node": {"$ref": "#/definitions/Node"}}}
                  }
                }
                """, JsonObject.class);

        DocItem item = swaggerDocParser.parseJson(root).getDocModuleList().get(0).getDocItems().get(0);

        assertEquals(List.of("edge"), names(item.getRequestParameters()));
        assertEquals(List.of("node"), names(item.getRequestParameters().get(0).getRefs()));
        assertEquals(List.of("edge"), names(item.getResponseParameters()));
        assertEquals(List.of("node"), names(item.getResponseParameters().get(0).getRefs()));
    }

    @Test
    void testSchemaSharedByTwoBranchesIsExpandedInBoth() {
        JsonObject root = GsonUtils.getInstance().fromJson("""
                {
                  "openapi": "3.0.3",
                  "info": {"title": "Shared", "version": "1"},
                  "paths": {"/shared": {"get": {
                    "responses": {"200": {"description": "OK",
                      "content": {"application/json": {"schema": {"$ref": "#/components/schemas/Root"}}}}}
                  }}},
                  "components": {"schemas": {
                    "Root": {"type": "object", "properties": {
                      "left": {"$ref": "#/components/schemas/Left"},
                      "right": {"$ref": "#/components/schemas/Right"}}},
                    "Left": {"type": "object", "properties": {"shared": {"$ref": "#/components/schemas/Shared"}}},
                    "Right": {"type": "object", "properties": {"shared": {"$ref": "#/components/schemas/Shared"}}},
                    "Shared": {"type": "object", "properties": {"value": {"type": "integer"}}}
                  }}
                }
                """, JsonObject.class);

        List<DocParameter> response = swaggerDocParser.parseJson(root).getDocModuleList().get(0)
                .getDocItems().get(0).getResponseParameters();

        assertEquals(List.of("left", "right"), names(response));
        for (DocParameter branch : response) {
            List<DocParameter> shared = branch.getRefs().get(0).getRefs();
            assertEquals(List.of("value"), names(shared));
        }
    }

    private static List<String> names(final List<DocParameter> parameters) {
        return parameters.stream().map(DocParameter::getName).toList();
    }

    @Test
    void preservesLiteralDottedScalarWithoutChangingModelExpansion() {
        JsonObject root = GsonUtils.getInstance().fromJson("""
                {
                  "openapi":"3.0.3",
                  "info":{"title":"Orders","version":"1"},
                  "paths":{"/orders":{"get":{
                    "parameters":[
                      {"name":"filter.status","in":"query","required":true,"schema":{"type":"string"}},
                      {"name":"filters","in":"query","schema":{"$ref":"#/components/schemas/Filters"}}
                    ],
                    "responses":{"200":{"description":"OK"}}
                  }}},
                  "components":{"schemas":{"Filters":{"type":"object","properties":{
                    "filter.page":{"type":"integer"}
                  }}}}
                }
                """, JsonObject.class);

        DocItem item = swaggerDocParser.parseJson(root).getDocModuleList().get(0).getDocItems().get(0);
        List<DocParameter> parameters = item.getRequestParameters();
        assertEquals(List.of("filter.status", "filter"), parameters.stream().map(DocParameter::getName).toList());
        assertEquals("string", parameters.get(0).getType());
        assertTrue(parameters.get(0).isRequired());
        assertEquals("object", parameters.get(1).getType());
        assertEquals(List.of("page"), parameters.get(1).getRefs().stream().map(DocParameter::getName).toList());
        assertEquals("integer", parameters.get(1).getRefs().get(0).getType());
    }

    @Test
    void skipsUnresolvableResponseReferenceAndFallsBackToNextSuccessResponse() {
        JsonObject root = GsonUtils.getInstance().fromJson("""
                {
                  "openapi": "3.1.0",
                  "info": {"title": "Orders", "version": "1"},
                  "paths": {"/orders": {"post": {
                    "responses": {
                      "201": {"content": {"application/json": {
                        "schema": {"$ref": "./shared.yaml#/components/schemas/Accepted"}
                      }}},
                      "202": {"content": {"application/json": {
                        "schema": {"$ref": "#/components/schemas/Created"}
                      }}}
                    }
                  }}},
                  "components": {"schemas": {"Created": {"type": "object", "properties": {
                    "createdId": {"type": "integer"}
                  }}}}
                }
                """, JsonObject.class);

        DocItem item = swaggerDocParser.parseJson(root).getDocModuleList().get(0).getDocItems().get(0);
        assertEquals(List.of("createdId"), item.getResponseParameters().stream()
                .map(DocParameter::getName).toList());
    }

    @Test
    void skipsArrayResponseWithoutObjectItems() {
        JsonObject root = GsonUtils.getInstance().fromJson("""
                {
                  "openapi": "3.0.3",
                  "info": {"title": "Orders", "version": "1"},
                  "paths": {"/orders": {"get": {
                    "responses": {
                      "200": {"content": {"application/json": {"schema": {"type": "array"}}}},
                      "202": {"content": {"application/json": {
                        "schema": {"$ref": "#/components/schemas/Created"}
                      }}}
                    }
                  }}},
                  "components": {"schemas": {"Created": {"type": "object", "properties": {
                    "createdId": {"type": "integer"}
                  }}}}
                }
                """, JsonObject.class);

        DocItem item = swaggerDocParser.parseJson(root).getDocModuleList().get(0).getDocItems().get(0);
        assertEquals(List.of("createdId"), item.getResponseParameters().stream()
                .map(DocParameter::getName).toList());
    }

    @Test
    void skipsResponseReferenceToBooleanSchemaAndFallsBackToNextSuccessResponse() {
        JsonObject root = GsonUtils.getInstance().fromJson("""
                {
                  "openapi": "3.1.0",
                  "info": {"title": "Orders", "version": "1"},
                  "paths": {"/orders": {"post": {
                    "responses": {
                      "201": {"content": {"application/json": {
                        "schema": {"$ref": "#/components/schemas/Anything"}
                      }}},
                      "202": {"content": {"application/json": {
                        "schema": {"$ref": "#/components/schemas/Created"}
                      }}}
                    }
                  }}},
                  "components": {"schemas": {
                    "Anything": true,
                    "Created": {"type": "object", "properties": {
                      "createdId": {"type": "integer"}
                    }}
                  }}
                }
                """, JsonObject.class);

        DocItem item = swaggerDocParser.parseJson(root).getDocModuleList().get(0).getDocItems().get(0);
        assertEquals(List.of("createdId"), item.getResponseParameters().stream()
                .map(DocParameter::getName).toList());
    }

    @Test
    void skipsBooleanPropertyInsideReferencedResponseModel() {
        JsonObject root = GsonUtils.getInstance().fromJson("""
                {
                  "openapi": "3.1.0",
                  "info": {"title": "Orders", "version": "1"},
                  "paths": {"/orders": {"post": {
                    "responses": {
                      "201": {"content": {"application/json": {
                        "schema": {"$ref": "#/components/schemas/Created"}
                      }}}
                    }
                  }}},
                  "components": {"schemas": {
                    "Created": {"type": "object", "properties": {
                      "free": true,
                      "id": {"type": "integer"}
                    }}
                  }}
                }
                """, JsonObject.class);

        DocItem item = swaggerDocParser.parseJson(root).getDocModuleList().get(0).getDocItems().get(0);
        assertEquals(List.of("id"), item.getResponseParameters().stream()
                .map(DocParameter::getName).toList());
    }

    @Test
    void keepsSupportedSiblingsWhenAPropertyCarriesAnOpenApi31UnionType() {
        JsonObject root = GsonUtils.getInstance().fromJson("""
                {
                  "openapi": "3.1.0",
                  "info": {"title": "Orders", "version": "1"},
                  "paths": {"/orders": {"post": {
                    "responses": {
                      "201": {"content": {"application/json": {
                        "schema": {"$ref": "#/components/schemas/Created"}
                      }}}
                    }
                  }}},
                  "components": {"schemas": {
                    "Created": {"type": "object", "properties": {
                      "id": {"type": "integer"},
                      "extra": {"type": ["string", "null"]}
                    }}
                  }}
                }
                """, JsonObject.class);

        DocItem item = swaggerDocParser.parseJson(root).getDocModuleList().get(0).getDocItems().get(0);
        assertEquals(List.of("extra", "id"), item.getResponseParameters().stream()
                .map(DocParameter::getName).sorted().toList());
    }

    @Test
    void keepsSupportedSiblingsWhenAPropertyCarriesANestedRequiredArray() {
        JsonObject root = GsonUtils.getInstance().fromJson("""
                {
                  "openapi": "3.1.0",
                  "info": {"title": "Orders", "version": "1"},
                  "paths": {"/orders": {"post": {
                    "responses": {
                      "201": {"content": {"application/json": {
                        "schema": {"$ref": "#/components/schemas/Created"}
                      }}}
                    }
                  }}},
                  "components": {"schemas": {
                    "Created": {"type": "object", "properties": {
                      "id": {"type": "integer"},
                      "extra": {"type": "object", "properties": {
                        "a": {"type": "string"},
                        "b": {"type": "string"}
                      }, "required": ["a", "b"]}
                    }}
                  }}
                }
                """, JsonObject.class);

        DocItem item = swaggerDocParser.parseJson(root).getDocModuleList().get(0).getDocItems().get(0);
        // the nested required array is kept out of the scalar DocParameter
        // fields; the object property itself is imported as a supported field
        assertEquals(List.of("extra", "id"), item.getResponseParameters().stream()
                .map(DocParameter::getName).sorted().toList());
    }
}
