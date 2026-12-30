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

import com.google.gson.JsonSyntaxException;
import com.google.gson.JsonObject;
import com.google.gson.JsonElement;
import com.google.gson.JsonParser;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.Operation;
import io.swagger.v3.oas.models.PathItem;
import io.swagger.v3.oas.models.Paths;
import io.swagger.v3.oas.models.parameters.Parameter;
import io.swagger.v3.parser.OpenAPIV3Parser;
import io.swagger.v3.parser.converter.SwaggerConverter;
import io.swagger.v3.parser.core.models.SwaggerParseResult;
import okhttp3.Response;
import okhttp3.Dns;
import org.apache.commons.lang3.StringUtils;

import org.apache.shenyu.admin.model.bean.UpstreamInstance;
import org.apache.shenyu.admin.config.properties.SwaggerImportProperties;
import org.apache.shenyu.admin.model.dto.SwaggerImportRequest;
import org.apache.shenyu.admin.service.SwaggerImportService;
import org.apache.shenyu.admin.service.manager.DocManager;
import org.apache.shenyu.admin.service.register.ShenyuClientRegisterMcpServiceImpl;
import org.apache.shenyu.admin.utils.HttpUtils;
import org.apache.shenyu.admin.utils.SwaggerImportLogSanitizer;
import org.apache.shenyu.admin.utils.UrlSecurityUtils;
import org.apache.shenyu.register.mcp.common.dto.ShenyuMcpRequestConfig;
import org.apache.shenyu.register.mcp.common.dto.ShenyuMcpTool;
import org.apache.shenyu.register.mcp.generator.McpToolsRegisterDTOGenerator;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.register.common.dto.McpToolsRegisterDTO;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Service;

import javax.annotation.Resource;
import java.io.IOException;
import java.net.MalformedURLException;
import java.net.URL;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.stream.Collectors;

import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;

/**
 * Implementation of the {@link org.apache.shenyu.admin.service.SwaggerImportService}.
 */
@Service
public class SwaggerImportServiceImpl implements SwaggerImportService {
    
    private static final Logger LOG = LoggerFactory.getLogger(SwaggerImportServiceImpl.class);

    private final DocManager docManager;

    private final HttpUtils httpUtils;

    private final SwaggerImportProperties swaggerImportProperties;

    @Value("${shenyu.swagger.max-body-size:10485760}")
    private long maxSwaggerBodySize;

    @Resource
    private ShenyuClientRegisterMcpServiceImpl shenyuClientRegisterMcpService;

    public SwaggerImportServiceImpl(final DocManager docManager, final HttpUtils httpUtils) {
        this(docManager, httpUtils, new SwaggerImportProperties());
    }

    @Autowired
    public SwaggerImportServiceImpl(final DocManager docManager, final HttpUtils httpUtils, final SwaggerImportProperties swaggerImportProperties) {
        this.docManager = docManager;
        this.httpUtils = httpUtils;
        this.swaggerImportProperties = swaggerImportProperties;
    }
    
    @Override
    public String importSwagger(final SwaggerImportRequest request) {
        LOG.info("Start importing Swagger document: {}", SwaggerImportLogSanitizer.describe(request.getProjectName(), request.getNamespaceId(), request.getSwaggerUrl()));
        
        try {
            // 1. Validate URL
            Dns validatedDns = validateSwaggerUrl(request.getSwaggerUrl());
            
            // 2. Get swagger document
            String swaggerJson = fetchSwaggerDoc(request.getSwaggerUrl(), validatedDns);
            
            // 3. Validate Swagger content and version
            validateSwaggerContent(swaggerJson);
            
            // 4. Create virtual instance
            UpstreamInstance instance = createVirtualInstance(request);
            
            // 5. Parse and save document
            docManager.addDocInfo(instance, swaggerJson, null, docInfo -> {
                LOG.info("Successfully imported swagger document: {} with MD5: {}", 
                    request.getProjectName(), docInfo.getDocMd5());
            });
            
            return "Import successful, supports Swagger 2.0 and OpenAPI 3.0 formats";
            
        } catch (IllegalArgumentException e) {
            // Keep bad user input unwrapped so the controller can return HTTP 400.
            LOG.error("Failed to import swagger document: {}", request.getProjectName(), e);
            throw e;
        } catch (Exception e) {
            LOG.error("Failed to import swagger document: {}", request.getProjectName(), e);
            throw new RuntimeException("Import failed: " + e.getMessage(), e);
        }
    }

    @Override
    public String importMcpConfig(final SwaggerImportRequest request) {
        LOG.info("Start importing Mcp config: {}", SwaggerImportLogSanitizer.describe(request.getProjectName(), request.getNamespaceId(), request.getSwaggerUrl()));

        try {
            Dns validatedDns = validateSwaggerUrl(request.getSwaggerUrl());

            String swaggerJson = fetchSwaggerDoc(request.getSwaggerUrl(), validatedDns);

            String namespaceId = StringUtils.defaultIfEmpty(request.getNamespaceId(), SYS_DEFAULT_NAMESPACE_ID);
            List<McpToolsRegisterDTO> mcpToolsRegisterDTOList = buildMcpToolRegisterDTO(swaggerJson, namespaceId, request.getSwaggerUrl());

            mcpToolsRegisterDTOList.forEach(mcpToolsRegisterDTO -> {
                shenyuClientRegisterMcpService.registerMcpTools(mcpToolsRegisterDTO);
            });

            return "Import mcp server config successful, supports Swagger 2.0 and OpenAPI 3.0 formats";
        } catch (IllegalArgumentException e) {
            // Keep bad user input unwrapped so the controller can return HTTP 400.
            LOG.error("Failed to import mcp config: {}", request.getProjectName(), e);
            throw e;
        } catch (IOException e) {
            LOG.error("Failed to import mcp config: {}", request.getProjectName(), e);
            throw new RuntimeException("Import mcp server config failed: " + e.getMessage(), e);
        }

    }

    private List<McpToolsRegisterDTO> buildMcpToolRegisterDTO(final String swaggerJson, final String namespaceId, final String swaggerUrl) {
        ArrayList<McpToolsRegisterDTO> mcpToolsRegisterDTOList = new ArrayList<>();
        JsonObject openApiJsonObject = parseSwaggerDocument(swaggerJson);
        OpenAPI openapi = parseOpenApi(openApiJsonObject, swaggerJson);
        Map<String, List<Map<String, ShenyuMcpTool>>> mcpToolMap = buildShenyuMcpTool(openapi);
        // the document was fetched from this URL, so it parses; do it once instead of per operation
        URL baseUrl = parseBaseUrl(swaggerUrl);
        mcpToolMap.forEach((selectorName, mcpToolList) -> {
            mcpToolList.forEach(shenyuMcpToolMap -> {
                shenyuMcpToolMap.forEach((url, shenyuMcpTool) -> {
                    McpToolsRegisterDTO mcpToolsRegisterDTO = McpToolsRegisterDTOGenerator.generateRegisterDTO(shenyuMcpTool, openApiJsonObject, url, namespaceId);

                    mcpToolsRegisterDTO.setMetaDataRegisterDTO(buildMetaDataRegisterDTO(openapi, selectorName, shenyuMcpTool, url, namespaceId, baseUrl));
                    mcpToolsRegisterDTOList.add(mcpToolsRegisterDTO);
                });
            });
        });
        return mcpToolsRegisterDTOList;
    }

    private URL parseBaseUrl(final String swaggerUrl) {
        try {
            return new URL(swaggerUrl);
        } catch (MalformedURLException e) {
            LOG.error("invalid swagger url: {}", swaggerUrl);
            throw new IllegalArgumentException("Invalid swagger url: " + swaggerUrl);
        }
    }

    private JsonObject parseSwaggerDocument(final String swaggerJson) {
        JsonElement document;
        try {
            document = JsonParser.parseString(swaggerJson);
        } catch (JsonSyntaxException e) {
            // malformed JSON is bad user input, not a server error; keep the
            // 400 contract that importMcpConfig relies on
            throw new IllegalArgumentException("Invalid or unsupported Swagger/OpenAPI document");
        }
        if (!document.isJsonObject()) {
            throw new IllegalArgumentException("Invalid or unsupported Swagger/OpenAPI document");
        }
        return document.getAsJsonObject();
    }

    private OpenAPI parseOpenApi(final JsonObject document, final String swaggerJson) {
        SwaggerParseResult parseResult;
        JsonElement swaggerVersion = document.get("swagger");
        if (Objects.nonNull(swaggerVersion) && swaggerVersion.isJsonPrimitive() && "2.0".equals(swaggerVersion.getAsString())) {
            parseResult = new SwaggerConverter().readContents(swaggerJson, null, null);
        } else {
            parseResult = new OpenAPIV3Parser().readContents(swaggerJson, null, null);
        }
        if (Objects.isNull(parseResult) || Objects.isNull(parseResult.getOpenAPI())) {
            throw new IllegalArgumentException("Invalid or unsupported Swagger/OpenAPI document");
        }
        return parseResult.getOpenAPI();
    }

    private Map<String, List<Map<String, ShenyuMcpTool>>> buildShenyuMcpTool(final OpenAPI openapi) {
        if (Objects.isNull(openapi) || Objects.isNull(openapi.getPaths())) {
            return Collections.emptyMap();
        }
        Map<String, List<Map<String, ShenyuMcpTool>>> result = new HashMap<>();
        Paths paths = openapi.getPaths();

        for (Map.Entry<String, PathItem> entry : paths.entrySet()) {
            String fullPath = entry.getKey();
            PathItem pathItem = entry.getValue();

            String[] segments = fullPath.split("/");
            String mainPath = Arrays.stream(segments)
                    .filter(s -> !s.isEmpty())
                    .findFirst()
                    .orElse("default");

            List<Map<String, ShenyuMcpTool>> maps = result.computeIfAbsent(mainPath, k -> new ArrayList<>());

            Map<PathItem.HttpMethod, Operation> operationsMap = pathItem.readOperationsMap();
            for (Map.Entry<PathItem.HttpMethod, Operation> opEntry : operationsMap.entrySet()) {

                Operation operation = opEntry.getValue();

                ShenyuMcpTool tool = new ShenyuMcpTool();
                tool.setOperation(operation);
                ShenyuMcpRequestConfig shenyuMcpRequestConfig = new ShenyuMcpRequestConfig();
                shenyuMcpRequestConfig.setBodyToJson("false");
                tool.setRequestConfig(shenyuMcpRequestConfig);
                tool.setToolName(operation.getOperationId());
                tool.setEnable(true);
                PathItem.HttpMethod httpMethod = opEntry.getKey();
                // The gateway reads the method back with HttpMethod.valueOf, which knows ASCII names only
                tool.setMethod(httpMethod.name().toLowerCase(Locale.ROOT));

                // one entry per operation: a shared path-keyed map would keep only the last HTTP method
                Map<String, ShenyuMcpTool> toolMap = new HashMap<>();
                toolMap.put(fullPath, tool);
                maps.add(toolMap);
            }
        }
        return result;
    }

    private MetaDataRegisterDTO buildMetaDataRegisterDTO(final OpenAPI openapi, final String selectorName,
                                                         final ShenyuMcpTool shenyuMcpTool, final String contentPath,
                                                         final String namespaceId, final URL baseUrl) {
        if (Objects.isNull(openapi.getServers()) || openapi.getServers().isEmpty()) {
            throw new IllegalArgumentException("OpenAPI document is missing the top-level 'servers' field, which is required for MCP import. "
                + "Please add a servers section, e.g.: servers: [{ url: 'http://localhost:8080' }]");
        }
        String urlString = openapi.getServers().get(0).getUrl();
        // a server entry without a url (or with an explicit null) is spec-legal but leaves
        // nothing to resolve; new URL(base, null) would throw NPE and escape as a 500
        if (StringUtils.isBlank(urlString)) {
            throw new IllegalArgumentException("OpenAPI 'servers' entry is missing its url: entry 0 of the document fetched from " + baseUrl);
        }
        URL url;
        try {
            // Relative server URLs (e.g. petstore3's "/api/v3") mean "same origin as the
            // served document": resolve them against the swagger URL instead of failing.
            url = new URL(baseUrl, urlString);
        } catch (MalformedURLException e) {
            LOG.error("url error: {}", urlString);
            throw new IllegalArgumentException("Invalid OpenAPI 'servers' url: " + urlString + " (resolved against " + baseUrl + ")");
        }
        String host = url.getHost();
        // keep createVirtualInstance's normalization: a URL without an explicit port must not
        // register metadata with port -1 (the motivating petstore3 case resolves exactly there)
        int port = url.getPort() == -1 ? ("https".equals(url.getProtocol()) ? 443 : 80) : url.getPort();
        Operation operation = shenyuMcpTool.getOperation();
        String parameterTypes = Objects.isNull(operation.getParameters())
                ? ""
                : operation.getParameters()
                        .stream()
                        .map(Parameter::getIn)
                        .collect(Collectors.joining(","));

        return MetaDataRegisterDTO.builder()
                .appName(openapi.getInfo().getTitle())
                .serviceName(selectorName)
                .methodName(shenyuMcpTool.getToolName())
                .contextPath(selectorName)
                .path(contentPath)
                .port(port)
                .host(host)
                .ruleName(shenyuMcpTool.getToolName())
                .pathDesc(operation.getDescription())
                .parameterTypes(parameterTypes)
                .rpcType(RpcTypeEnum.MCP.getName())
                .namespaceId(namespaceId)
                .build();
    }

    @Override
    public boolean testConnection(final String swaggerUrl) {
        try {
            Dns validatedDns = validateSwaggerUrl(swaggerUrl);
            try (Response response = httpUtils.requestForValidatedResponse(swaggerUrl, validatedDns)) {
                return response.code() == 200;
            }
        } catch (Exception e) {
            LOG.warn("Failed to test Swagger URL connection: {}", SwaggerImportLogSanitizer.redactUrl(swaggerUrl), e);
            return false;
        }
    }
    
    private Dns validateSwaggerUrl(final String swaggerUrl) {
        return UrlSecurityUtils.validatedDns(swaggerUrl, swaggerImportProperties, Dns.SYSTEM);
    }
    
    private String fetchSwaggerDoc(final String swaggerUrl, final Dns validatedDns) throws IOException {
        try (Response response = httpUtils.requestForValidatedResponse(swaggerUrl, validatedDns)) {
            
            if (response.code() != 200) {
                throw new RuntimeException("Failed to get Swagger document, HTTP status code: " + response.code());
            }

            return HttpUtils.readLimitedResponseBody(response.body(), maxSwaggerBodySize);
        }
    }



    private void validateSwaggerContent(final String swaggerJson) {
        try {
            JsonObject docRoot = GsonUtils.getInstance().fromJson(swaggerJson, JsonObject.class);
            
            // Detect version
            boolean isV2 = docRoot.has("swagger") && docRoot.get("swagger").getAsString().startsWith("2.");
            boolean isV3 = docRoot.has("openapi") && docRoot.get("openapi").getAsString().startsWith("3.");
            
            if (!isV2 && !isV3) {
                throw new IllegalArgumentException("Unsupported Swagger version, only Swagger 2.0 and OpenAPI 3.0 formats are supported");
            }
            
            LOG.info("Detected Swagger version: {}", isV2 ? "2.0" : "3.0");
            
        } catch (Exception e) {
            throw new IllegalArgumentException("Invalid Swagger JSON format: " + e.getMessage());
        }
    }
    
    private UpstreamInstance createVirtualInstance(final SwaggerImportRequest request) {
        UpstreamInstance instance = new UpstreamInstance();
        instance.setContextPath(normalizeContextPath(request.getProjectName()));
        
        // Try to parse IP and port from URL
        try {
            URL url = new URL(request.getSwaggerUrl());
            instance.setScheme(url.getProtocol());
            instance.setIp(url.getHost());
            instance.setPort(url.getPort() == -1 ? (url.getProtocol().equals("https") ? 443 : 80) : url.getPort());
        } catch (Exception e) {
            instance.setIp("unknown");
            instance.setPort(80);
        }
        
        return instance;
    }

    /**
     * The project name is used as the context path of the virtual upstream instance, so it must
     * start with a slash. Downstream registration derives the application name from the context
     * path by removing the leading slash; a missing slash drops the first character instead.
     */
    private static String normalizeContextPath(final String projectName) {
        if (Objects.isNull(projectName) || projectName.startsWith("/")) {
            return projectName;
        }
        return "/" + projectName;
    }
} 
