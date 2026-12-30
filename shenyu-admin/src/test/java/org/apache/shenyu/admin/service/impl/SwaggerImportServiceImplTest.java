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

package org.apache.shenyu.admin.service.impl;

import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import okhttp3.MediaType;
import okhttp3.Dns;
import okhttp3.Protocol;
import okhttp3.Request;
import okhttp3.Response;
import okhttp3.ResponseBody;
import okio.Buffer;
import okio.BufferedSource;
import org.apache.shenyu.admin.config.properties.SwaggerImportProperties;
import org.apache.shenyu.admin.model.bean.DocInfo;
import org.apache.shenyu.admin.model.bean.UpstreamInstance;
import org.apache.shenyu.admin.model.dto.SwaggerImportRequest;
import org.apache.shenyu.admin.service.manager.DocManager;
import org.apache.shenyu.admin.service.register.ShenyuClientRegisterMcpServiceImpl;
import org.apache.shenyu.admin.utils.HttpUtils;
import org.apache.shenyu.register.common.dto.McpToolsRegisterDTO;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.api.parallel.ResourceLock;
import org.junit.jupiter.api.parallel.Resources;
import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.Operation;
import io.swagger.v3.oas.models.PathItem;
import io.swagger.v3.oas.models.Paths;
import org.apache.shenyu.register.mcp.common.dto.ShenyuMcpTool;
import org.springframework.test.util.ReflectionTestUtils;

import java.io.IOException;
import java.net.InetAddress;
import java.util.Collections;
import java.util.HashSet;
import java.util.Locale;
import java.util.Set;
import java.nio.charset.Charset;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.Map;
import java.util.function.Consumer;

import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;

/**
 * Test for {@link SwaggerImportServiceImpl}.
 */
@ExtendWith(MockitoExtension.class)
public class SwaggerImportServiceImplTest {

    private static final String SWAGGER_URL = "https://8.8.8.8/swagger.json";

    private static final String SWAGGER_JSON = "{\"swagger\":\"2.0\",\"info\":{\"title\":\"test\",\"version\":\"1.0\"},\"paths\":{}}";

    private static final String MCP_SWAGGER_JSON = "{\"openapi\":\"3.0.0\",\"info\":{\"title\":\"test\",\"version\":\"1.0\"},"
            + "\"servers\":[{\"url\":\"http://localhost:8080\"}],\"paths\":{\"/pets\":{\"get\":{"
            + "\"operationId\":\"listPets\",\"parameters\":[],\"responses\":{\"200\":{\"description\":\"ok\"}}}}}}";

    private static final String MCP_MULTI_OPERATION_JSON = """
            {"openapi":"3.0.3","info":{"title":"Catalog","version":"1"},
             "servers":[{"url":"http://localhost:8080"}],"paths":{
              "/catalog/items":{"get":{"operationId":"listItems","description":"List items",
                "parameters":[{"name":"page","in":"query","schema":{"type":"integer"}}],
                "responses":{"200":{"description":"OK"}}}},
              "/catalog/items/{itemId}":{
                "get":{"operationId":"getItem","description":"Read item",
                  "parameters":[{"name":"itemId","in":"path","required":true,"schema":{"type":"string"}}],
                  "responses":{"200":{"description":"OK"}}},
                "delete":{"operationId":"deleteItem","description":"Delete item",
                  "parameters":[{"name":"itemId","in":"path","required":true,"schema":{"type":"string"}}],
                  "responses":{"204":{"description":"OK"}}}}
             }}
            """;

    private static final MediaType JSON_UTF_8 = MediaType.parse("application/json; charset=utf-8");

    private static final long DEFAULT_MAX_SWAGGER_BODY_SIZE = 10L * 1024 * 1024;

    private RecordingDocManager docManager;

    private StubHttpUtils httpUtils;

    private SwaggerImportServiceImpl service;

    private SwaggerImportProperties properties;

    @Mock
    private ShenyuClientRegisterMcpServiceImpl mcpService;

    @BeforeEach
    public void setUp() {
        docManager = new RecordingDocManager();
        httpUtils = new StubHttpUtils();
        properties = new SwaggerImportProperties();
        service = new SwaggerImportServiceImpl(docManager, httpUtils, properties);
        ReflectionTestUtils.setField(service, "maxSwaggerBodySize", DEFAULT_MAX_SWAGGER_BODY_SIZE);
        ReflectionTestUtils.setField(service, "shenyuClientRegisterMcpService", mcpService);
    }

    @Test
    public void importSwaggerShouldReadSmallSwaggerBody() throws IOException {
        httpUtils.setResponse(response(responseBody(
                SWAGGER_JSON, SWAGGER_JSON.getBytes(StandardCharsets.UTF_8).length, JSON_UTF_8)));

        String result = service.importSwagger(request());

        assertEquals("Import successful, supports Swagger 2.0 and OpenAPI 3.0 formats", result);
        assertEquals(SWAGGER_JSON, docManager.getDocJson());
        assertEquals("https", docManager.instance.getScheme());
        assertEquals(443, docManager.instance.getPort());
    }

    @Test
    public void importSwaggerShouldPrefixProjectNameWithSlash() throws IOException {
        httpUtils.setResponse(response(responseBody(
                SWAGGER_JSON, SWAGGER_JSON.getBytes(StandardCharsets.UTF_8).length, JSON_UTF_8)));
        SwaggerImportRequest request = request();
        request.setProjectName("inventory");

        service.importSwagger(request);

        assertEquals("/inventory", docManager.instance.getContextPath());
    }

    @Test
    public void importSwaggerShouldKeepTheLeadingSlashOfProjectName() throws IOException {
        httpUtils.setResponse(response(responseBody(
                SWAGGER_JSON, SWAGGER_JSON.getBytes(StandardCharsets.UTF_8).length, JSON_UTF_8)));
        SwaggerImportRequest request = request();
        request.setProjectName("/inventory");

        service.importSwagger(request);

        assertEquals("/inventory", docManager.instance.getContextPath());
    }

    @Test
    public void importSwaggerShouldRejectKnownContentLengthGreaterThanLimit() throws IOException {
        ReflectionTestUtils.setField(service, "maxSwaggerBodySize", 10L);
        httpUtils.setResponse(response(responseBody("small", 11L, JSON_UTF_8)));

        assertThrows(IllegalArgumentException.class, () -> service.importSwagger(request()));
    }

    @Test
    public void importSwaggerShouldRejectUnknownContentLengthWhenActualBodyExceedsLimit() throws IOException {
        ReflectionTestUtils.setField(service, "maxSwaggerBodySize", 10L);
        httpUtils.setResponse(response(responseBody("01234567890", -1L, JSON_UTF_8)));

        assertThrows(IllegalArgumentException.class, () -> service.importSwagger(request()));
    }

    @Test
    public void importMcpConfigRegistersSwaggerTwoOperation() throws IOException {
        String document = "{\"swagger\":\"2.0\",\"info\":{\"title\":\"Warehouse\",\"version\":\"1.0\"},"
                + "\"host\":\"warehouse.example:8080\",\"basePath\":\"/\",\"schemes\":[\"http\"],"
                + "\"paths\":{\"/items\":{\"get\":{\"operationId\":\"listItems\","
                + "\"responses\":{\"200\":{\"description\":\"OK\"}}}}}}";
        httpUtils.setResponse(response(responseBody(document, -1, JSON_UTF_8)));

        String result = service.importMcpConfig(request());

        assertTrue(result.contains("successful"));
        ArgumentCaptor<McpToolsRegisterDTO> captor = ArgumentCaptor.forClass(McpToolsRegisterDTO.class);
        verify(mcpService).registerMcpTools(captor.capture());
        assertEquals("listItems", captor.getValue().getMetaDataRegisterDTO().getMethodName());
        assertEquals("warehouse.example", captor.getValue().getMetaDataRegisterDTO().getHost());
        assertEquals(8080, captor.getValue().getMetaDataRegisterDTO().getPort());
        JsonObject mcpConfig = JsonParser.parseString(captor.getValue().getMcpConfig()).getAsJsonObject();
        assertEquals(0, mcpConfig.getAsJsonArray("parameters").size());
    }

    @Test
    public void importMcpConfigShouldRejectNonObjectDocument() throws IOException {
        httpUtils.setResponse(response(responseBody("[]", -1, JSON_UTF_8)));

        assertThrows(IllegalArgumentException.class, () -> service.importMcpConfig(request()));
    }

    @Test
    public void importMcpConfigShouldRejectNullSwaggerVersion() throws IOException {
        String document = "{\"swagger\":null,\"paths\":{}}";
        httpUtils.setResponse(response(responseBody(document, -1, JSON_UTF_8)));

        assertThrows(IllegalArgumentException.class, () -> service.importMcpConfig(request()));
    }

    @Test
    public void importMcpConfigShouldRejectMalformedJson() throws IOException {
        httpUtils.setResponse(response(responseBody("{\"paths\":", -1, JSON_UTF_8)));

        assertThrows(IllegalArgumentException.class, () -> service.importMcpConfig(request()));
    }

    @Test
    public void importMcpConfigShouldTolerateNullParametersMember() throws IOException {
        String document = "{\"openapi\":\"3.0.0\",\"info\":{\"title\":\"test\",\"version\":\"1.0\"},"
                + "\"servers\":[{\"url\":\"http://localhost:8080\"}],\"paths\":{\"/pets\":{\"get\":{"
                + "\"operationId\":\"listPets\",\"parameters\":null,\"responses\":{\"200\":{\"description\":\"ok\"}}}}}}";
        httpUtils.setResponse(response(responseBody(document, -1, JSON_UTF_8)));

        String result = service.importMcpConfig(request());

        assertTrue(result.contains("successful"));
        ArgumentCaptor<McpToolsRegisterDTO> captor = ArgumentCaptor.forClass(McpToolsRegisterDTO.class);
        verify(mcpService).registerMcpTools(captor.capture());
        JsonObject mcpConfig = JsonParser.parseString(captor.getValue().getMcpConfig()).getAsJsonObject();
        assertEquals(0, mcpConfig.getAsJsonArray("parameters").size());
    }

    @Test
    public void importMcpConfigShouldSkipRefParameters() throws IOException {
        String document = "{\"openapi\":\"3.0.0\",\"info\":{\"title\":\"test\",\"version\":\"1.0\"},"
                + "\"servers\":[{\"url\":\"http://localhost:8080\"}],\"paths\":{\"/pets\":{\"get\":{"
                + "\"operationId\":\"listPets\",\"parameters\":[{\"$ref\":\"#/components/parameters/Limit\"},"
                + "{\"name\":\"q\",\"in\":\"query\",\"schema\":{\"type\":\"string\"}}],"
                + "\"responses\":{\"200\":{\"description\":\"ok\"}}}}}}";
        httpUtils.setResponse(response(responseBody(document, -1, JSON_UTF_8)));

        String result = service.importMcpConfig(request());

        assertTrue(result.contains("successful"));
        ArgumentCaptor<McpToolsRegisterDTO> captor = ArgumentCaptor.forClass(McpToolsRegisterDTO.class);
        verify(mcpService).registerMcpTools(captor.capture());
        JsonObject mcpConfig = JsonParser.parseString(captor.getValue().getMcpConfig()).getAsJsonObject();
        // the $ref entry is skipped, the inline parameter keeps its generated description
        assertEquals(1, mcpConfig.getAsJsonArray("parameters").size());
        JsonObject param = mcpConfig.getAsJsonArray("parameters").get(0).getAsJsonObject();
        assertEquals("q", param.get("name").getAsString());
        assertEquals("q", param.get("description").getAsString());
    }

    @Test
    public void importMcpConfigShouldDefaultMissingNamespaceId() throws IOException {
        httpUtils.setResponse(response(responseBody(MCP_SWAGGER_JSON,
                MCP_SWAGGER_JSON.getBytes(StandardCharsets.UTF_8).length, JSON_UTF_8)));

        service.importMcpConfig(request());

        ArgumentCaptor<McpToolsRegisterDTO> captor = ArgumentCaptor.forClass(McpToolsRegisterDTO.class);
        verify(mcpService).registerMcpTools(captor.capture());
        assertEquals(SYS_DEFAULT_NAMESPACE_ID, captor.getValue().getNamespaceId());
        assertEquals(SYS_DEFAULT_NAMESPACE_ID,
                captor.getValue().getMetaDataRegisterDTO().getNamespaceId());
    }

    @Test
    public void importMcpConfigShouldResolveRelativeServerUrlAgainstDocumentUrl() throws IOException {
        String json = "{\"openapi\":\"3.0.0\",\"info\":{\"title\":\"test\",\"version\":\"1.0\"},"
                + "\"servers\":[{\"url\":\"/api/v3\"}],\"paths\":{\"/pets\":{\"get\":{"
                + "\"operationId\":\"listPets\",\"parameters\":[],\"responses\":{\"200\":{\"description\":\"ok\"}}}}}}";
        httpUtils.setResponse(response(responseBody(json, json.getBytes(StandardCharsets.UTF_8).length, JSON_UTF_8)));

        service.importMcpConfig(request());

        ArgumentCaptor<McpToolsRegisterDTO> captor = ArgumentCaptor.forClass(McpToolsRegisterDTO.class);
        verify(mcpService).registerMcpTools(captor.capture());
        assertEquals("8.8.8.8", captor.getValue().getMetaDataRegisterDTO().getHost());
        // no explicit port in the resolved https URL: the protocol default, never -1
        assertEquals(443, captor.getValue().getMetaDataRegisterDTO().getPort());
    }

    @Test
    public void importMcpConfigShouldRejectServerEntryWithoutUrl() throws IOException {
        String json = "{\"openapi\":\"3.0.0\",\"info\":{\"title\":\"test\",\"version\":\"1.0\"},"
                + "\"servers\":[{\"description\":\"no url here\"}],\"paths\":{\"/pets\":{\"get\":{"
                + "\"operationId\":\"listPets\",\"parameters\":[],\"responses\":{\"200\":{\"description\":\"ok\"}}}}}}";
        httpUtils.setResponse(response(responseBody(json, json.getBytes(StandardCharsets.UTF_8).length, JSON_UTF_8)));

        // kept unwrapped so the controller answers 400 instead of the pre-fix NPE-driven 500
        assertThrows(IllegalArgumentException.class, () -> service.importMcpConfig(request()));
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    public void importMcpConfigShouldPreserveEachOperation(final boolean reverse) throws IOException {
        JsonObject document = JsonParser.parseString(MCP_MULTI_OPERATION_JSON).getAsJsonObject();
        if (reverse) {
            JsonObject paths = document.getAsJsonObject("paths");
            JsonObject itemMethods = new JsonObject();
            itemMethods.add("delete", paths.getAsJsonObject("/catalog/items/{itemId}").get("delete"));
            itemMethods.add("get", paths.getAsJsonObject("/catalog/items/{itemId}").get("get"));
            JsonObject reordered = new JsonObject();
            reordered.add("/catalog/items/{itemId}", itemMethods);
            reordered.add("/catalog/items", paths.get("/catalog/items"));
            document.add("paths", reordered);
        }
        String json = document.toString();
        httpUtils.setResponse(response(responseBody(json, json.getBytes(StandardCharsets.UTF_8).length, JSON_UTF_8)));

        service.importMcpConfig(request());

        ArgumentCaptor<McpToolsRegisterDTO> captor = ArgumentCaptor.forClass(McpToolsRegisterDTO.class);
        verify(mcpService, times(3)).registerMcpTools(captor.capture());
        Set<String> names = new HashSet<>();
        for (McpToolsRegisterDTO dto : captor.getAllValues()) {
            JsonObject generated = JsonParser.parseString(dto.getMcpConfig()).getAsJsonObject();
            String name = generated.get("name").getAsString();
            names.add(name);
            String path = "listItems".equals(name) ? "/catalog/items" : "/catalog/items/{itemId}";
            final String method = "deleteItem".equals(name) ? "delete" : "get";
            String parameterName = "listItems".equals(name) ? "page" : "itemId";
            JsonObject expectedPositions = new JsonObject();
            expectedPositions.addProperty(parameterName, "listItems".equals(name) ? "query" : "path");
            JsonObject config = JsonParser.parseString(generated.get("requestConfig").getAsString()).getAsJsonObject();
            JsonObject template = config.getAsJsonObject("requestTemplate");
            assertEquals(path, dto.getMetaDataRegisterDTO().getPath(), name);
            assertEquals(path, template.get("url").getAsString(), name);
            assertEquals(method, template.get("method").getAsString(), name);
            assertEquals(expectedPositions, config.get("argsPosition"), name);
            assertEquals(expectedPositions, template.get("argsPosition"), name);
            assertEquals(parameterName, generated.getAsJsonArray("parameters").get(0).getAsJsonObject().get("name").getAsString());
        }
        assertEquals(Set.of("listItems", "getItem", "deleteItem"), names);
    }

    @ParameterizedTest
    @ValueSource(ints = {8080, 8081, 9090, 9091})
    public void shouldUseValidatedTransportForAllSwaggerEntryPoints(final int port) throws IOException {
        SwaggerImportRequest request = request();
        request.setSwaggerUrl("http://8.8.8.8:" + port + "/v3/api-docs");
        httpUtils.setResponse(response(responseBody(SWAGGER_JSON, -1, JSON_UTF_8)));
        service.importSwagger(request);
        assertEquals(SWAGGER_JSON, docManager.getDocJson());
        httpUtils.setResponse(response(responseBody(MCP_SWAGGER_JSON, -1, JSON_UTF_8)));
        service.importMcpConfig(request);
        httpUtils.setResponse(response(responseBody(SWAGGER_JSON, -1, JSON_UTF_8)));
        assertTrue(service.testConnection(request.getSwaggerUrl()));
        assertEquals(3, httpUtils.requests);
        assertEquals(Collections.singletonList(InetAddress.getByName("8.8.8.8")), httpUtils.dns.lookup("8.8.8.8"));
    }

    @Test
    public void shouldApplyConfiguredPolicyToAllSwaggerEntryPoints() {
        properties.setDeniedPorts(Set.of(8080));
        SwaggerImportRequest request = request();
        request.setSwaggerUrl("http://8.8.8.8:8080/v3/api-docs");
        assertThrows(IllegalArgumentException.class, () -> service.importSwagger(request));
        assertThrows(IllegalArgumentException.class, () -> service.importMcpConfig(request));
        assertFalse(service.testConnection(request.getSwaggerUrl()));
        assertEquals(0, httpUtils.requests);
    }

    private SwaggerImportRequest request() {
        SwaggerImportRequest request = new SwaggerImportRequest();
        request.setSwaggerUrl(SWAGGER_URL);
        request.setProjectName("test");
        return request;
    }

    private static Response response(final ResponseBody body) {
        return new Response.Builder()
                .request(new Request.Builder().url(SWAGGER_URL).build())
                .protocol(Protocol.HTTP_1_1)
                .code(200)
                .message("OK")
                .body(body)
                .build();
    }

    private static ResponseBody responseBody(final String body, final long contentLength, final MediaType mediaType) {
        return responseBody(body, contentLength, mediaType, StandardCharsets.UTF_8);
    }

    private static ResponseBody responseBody(final String body, final long contentLength, final MediaType mediaType,
                                             final Charset charset) {
        return responseBody(body.getBytes(charset), contentLength, mediaType);
    }

    private static ResponseBody responseBody(final byte[] bytes, final long contentLength, final MediaType mediaType) {
        return new ResponseBody() {

            @Override
            public MediaType contentType() {
                return mediaType;
            }

            @Override
            public long contentLength() {
                return contentLength;
            }

            @Override
            public BufferedSource source() {
                return new Buffer().write(bytes);
            }
        };
    }

    @Test
    @SuppressWarnings("unchecked")
    public void buildShenyuMcpToolKeepsEveryHttpMethodOfTheSamePath() throws Exception {
        OpenAPI openapi = new OpenAPI();
        openapi.setPaths(new Paths());
        PathItem pathItem = new PathItem();
        pathItem.setGet(new Operation().operationId("listUsers"));
        pathItem.setPost(new Operation().operationId("createUser"));
        openapi.getPaths().addPathItem("/users", pathItem);

        java.lang.reflect.Method build = SwaggerImportServiceImpl.class.getDeclaredMethod("buildShenyuMcpTool", OpenAPI.class);
        build.setAccessible(true);
        Map<String, java.util.List<Map<String, ShenyuMcpTool>>> result =
                (Map<String, java.util.List<Map<String, ShenyuMcpTool>>>) build.invoke(service, openapi);

        java.util.List<Map<String, ShenyuMcpTool>> tools = result.values().iterator().next();
        assertEquals(2, tools.size(), "both operations of the same path must become MCP tools");
        java.util.Set<String> httpMethods = tools.stream()
                .flatMap(toolMap -> toolMap.values().stream())
                .map(ShenyuMcpTool::getMethod)
                .collect(java.util.stream.Collectors.toSet());
        assertEquals(new java.util.HashSet<>(Arrays.asList("get", "post")), httpMethods);
    }

    @Test
    @ResourceLock(Resources.LOCALE)
    public void buildShenyuMcpToolKeepsTheHttpMethodUnderTurkishLocale() {
        OpenAPI openapi = new OpenAPI();
        openapi.setPaths(new Paths());
        PathItem pathItem = new PathItem();
        pathItem.setOptions(new Operation().operationId("preflight"));
        openapi.getPaths().addPathItem("/users", pathItem);
        Locale original = Locale.getDefault();
        Locale display = Locale.getDefault(Locale.Category.DISPLAY);
        Locale format = Locale.getDefault(Locale.Category.FORMAT);
        try {
            Locale.setDefault(Locale.forLanguageTag("tr-TR"));
            Map<String, java.util.List<Map<String, ShenyuMcpTool>>> result =
                    ReflectionTestUtils.invokeMethod(service, "buildShenyuMcpTool", openapi);
            ShenyuMcpTool tool = result.get("users").get(0).get("/users");

            assertEquals("options", tool.getMethod(),
                    "the proxy client rejects a method name that is not ASCII; OPTIONS is the one with an I");
        } finally {
            Locale.setDefault(original);
            Locale.setDefault(Locale.Category.DISPLAY, display);
            Locale.setDefault(Locale.Category.FORMAT, format);
        }
    }


    private static final class RecordingDocManager implements DocManager {

        private String docJson;

        private UpstreamInstance instance;

        @Override
        public void addDocInfo(final UpstreamInstance instance, final String docJson, final String oldMd5,
                               final Consumer<DocInfo> callback) {
            this.docJson = docJson;
            this.instance = instance;
        }

        private String getDocJson() {
            return docJson;
        }
    }

    private static final class StubHttpUtils extends HttpUtils {

        private Response response;

        private Dns dns;

        private int requests;

        private void setResponse(final Response response) {
            this.response = response;
        }

        @Override
        public Response requestForValidatedResponse(final String url, final Dns validatedDns) {
            dns = validatedDns;
            requests++;
            return response;
        }
    }
}
