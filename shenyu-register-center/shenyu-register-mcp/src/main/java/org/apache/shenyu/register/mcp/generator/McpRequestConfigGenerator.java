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

package org.apache.shenyu.register.mcp.generator;

import com.google.gson.JsonArray;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import org.apache.shenyu.register.mcp.common.constants.OpenApiConstants;
import org.apache.shenyu.register.mcp.common.constants.RequestTemplateConstants;
import org.apache.shenyu.register.mcp.common.dto.ShenyuMcpRequestConfig;

import java.util.Objects;


/**
 * the mcpRequestConfig generator.
 */
public class McpRequestConfigGenerator {

    public static JsonObject generateRequestConfig(final JsonObject openApiJson, final ShenyuMcpRequestConfig shenyuMcpRequestConfig) {

        JsonObject paths = openApiJson.get(OpenApiConstants.OPEN_API_PATH_KEY).getAsJsonObject();
        String path = null;
        for (String methodKey : paths.keySet()) {
            path = methodKey;
            break;
        }
        JsonObject method = paths.get(path).getAsJsonObject();
        String methodType = null;
        for (String methodKey : method.keySet()) {
            methodType = methodKey;
            break;
        }
        return generateRequestConfig(path, methodType, method.getAsJsonObject(methodType), shenyuMcpRequestConfig);
    }

    /**
     * Generate a request template for the selected operation without consulting other document entries.
     *
     * @param path the operation path
     * @param method the HTTP method
     * @param operation the selected OpenAPI operation
     * @param shenyuMcpRequestConfig the configured request options
     * @return the request configuration
     */
    static JsonObject generateRequestConfig(final String path, final String method, final JsonObject operation,
                                           final ShenyuMcpRequestConfig shenyuMcpRequestConfig) {
        JsonObject root = new JsonObject();
        JsonObject requestTemplate = new JsonObject();
        root.add(RequestTemplateConstants.REQUEST_TEMPLATE_KEY, requestTemplate);
        requestTemplate.addProperty(RequestTemplateConstants.URL_KEY, path);
        requestTemplate.addProperty(RequestTemplateConstants.METHOD_KEY, method);

        // argsPosition
        JsonObject argsPosition = new JsonObject();
        // some generators emit an explicit "parameters": null; getAsJsonArray then returns
        // a JsonNull (not null) and iterating it throws ClassCastException, so read tolerantly
        JsonArray parameters = operation.has(OpenApiConstants.OPEN_API_PATH_OPERATION_METHOD_PARAMETERS_KEY)
                && !operation.get(OpenApiConstants.OPEN_API_PATH_OPERATION_METHOD_PARAMETERS_KEY).isJsonNull()
                ? operation.getAsJsonArray(OpenApiConstants.OPEN_API_PATH_OPERATION_METHOD_PARAMETERS_KEY)
                : null;
        if (Objects.nonNull(parameters)) {
            for (JsonElement parameter : parameters) {
                JsonObject paramObj = parameter.getAsJsonObject();

                if (paramObj.has(OpenApiConstants.OPEN_API_PATH_OPERATION_METHOD_PARAMETERS_NAME_KEY)
                        && paramObj.has(OpenApiConstants.OPEN_API_OPERATION_PATH_METHOD_PARAMETERS_IN_KEY)) {

                    String name = paramObj.get(OpenApiConstants.OPEN_API_PATH_OPERATION_METHOD_PARAMETERS_NAME_KEY).getAsString();
                    String inValue = paramObj.get(OpenApiConstants.OPEN_API_OPERATION_PATH_METHOD_PARAMETERS_IN_KEY).getAsString();

                    argsPosition.addProperty(name, inValue);
                }
            }
        }
        // Keep root-level argsPosition as canonical format used by gateway parser.
        root.add(RequestTemplateConstants.ARGS_POSITION_KEY, argsPosition.deepCopy());
        // Keep requestTemplate-level argsPosition for backward compatibility.
        requestTemplate.add(RequestTemplateConstants.ARGS_POSITION_KEY, argsPosition);

        // argsToJsonBody
        requestTemplate.addProperty(RequestTemplateConstants.BODY_JSON_KEY, shenyuMcpRequestConfig.getBodyToJson());

        // header
        JsonArray headers = new JsonArray();
        shenyuMcpRequestConfig.getHeaders().forEach((key, value) -> {
            JsonObject headerJson = new JsonObject();
            headerJson.addProperty("key", key);
            headerJson.addProperty("value", value);
            headers.add(headerJson);
        });
        requestTemplate.add(RequestTemplateConstants.HEADERS_KEY, headers);

        return root;
    }
}
