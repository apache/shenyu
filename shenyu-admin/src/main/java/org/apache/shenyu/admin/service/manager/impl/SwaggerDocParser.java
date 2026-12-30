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

import com.google.common.collect.Sets;
import com.google.gson.JsonArray;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.reflect.TypeToken;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.commons.lang3.math.NumberUtils;
import org.apache.shenyu.admin.model.bean.CustomCode;
import org.apache.shenyu.admin.model.bean.DocInfo;
import org.apache.shenyu.admin.model.bean.DocItem;
import org.apache.shenyu.admin.model.bean.DocModule;
import org.apache.shenyu.admin.model.bean.DocParameter;
import org.apache.shenyu.admin.service.manager.DocParser;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.enums.SwaggerVersion;
import org.apache.shenyu.common.utils.GsonUtils;

import java.net.URI;
import java.net.URL;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.HashSet;
import java.util.Comparator;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

/**
 * Parse the JSON content of swagger.
 */
public class SwaggerDocParser implements DocParser {

    private static final Set<String> PATH_ITEM_OPERATION_KEYS = Set.of("get", "put", "post", "delete", "options", "head", "patch", "trace");

    private static final String DESCRIPTION = "description";

    private static final String OBJECT = "object";

    // The synthetic group's ID distinguishes it from a same-named operation parameter.
    private static final String REQUEST_BODY_GROUP_LABEL = "Request body";

    private static final String PROPERTIES = "properties";

    private static final String REQUIRED = "required";

    private static final String SCHEMA = "schema";

    private static final String SCHEMA_REFERENCE = "$ref";

    private static final String PARAMETERS = "parameters";

    private static final String SWAGGER_PARAMETER_PREFIX = "/parameters/";

    private static final Pattern INVALID_POINTER_ESCAPE = Pattern.compile("~(?![01])");

    private static final String SCHEMA_TYPE = "type";

    private static final String SCHEMA_MAX_LENGTH = "maxLength";

    private static final String PARAMETER_PATH_SEPARATOR = ".";

    private static final Set<String> SCALAR_PARAMETER_TYPES = Set.of("boolean", "integer", "number", "string");

    private static final Pattern SUCCESS_STATUS_CODE = Pattern.compile("2[0-9]{2}");

    // Schema names on the reference path currently being expanded, so mutually recursive $refs terminate.
    private final ThreadLocal<Set<String>> ancestorRefs = ThreadLocal.withInitial(HashSet::new);

    /**
     * parseJson.
     *
     * @param docRoot docRoot
     * @return DocInfo
     */
    @Override
    public DocInfo parseJson(final JsonObject docRoot) {
        // Detect Swagger version
        SwaggerVersion version = detectSwaggerVersion(docRoot);
        
        final String basePath = extractBasePath(docRoot, version);
        final String title = Optional.ofNullable(docRoot.getAsJsonObject("info")).map(jsonObject -> jsonObject.get("title").getAsString()).orElse(basePath);
        final List<DocItem> docItems = new ArrayList<>();

        JsonObject paths = docRoot.getAsJsonObject("paths");
        if (Objects.isNull(paths)) {
            paths = new JsonObject();
        }
        Set<String> pathNameSet = paths.keySet();
        for (String apiPath : pathNameSet) {
            JsonObject pathInfo = paths.getAsJsonObject(apiPath);
            Collection<String> httpMethodList = getHttpMethods(pathInfo);
            Optional<String> first = httpMethodList.stream().findFirst();
            if (first.isPresent()) {
                String method = first.get();
                JsonObject docInfo = pathInfo.getAsJsonObject(method);
                docInfo.addProperty("real_req_path", apiPath);
                docInfo.addProperty("basePath", basePath);
                DocItem docItem = buildDocItem(docInfo, docRoot, version);
                if (Objects.isNull(docItem)) {
                    continue;
                }
                if (docItem.isUploadRequest()) {
                    docItem.setHttpMethodList(Sets.newHashSet(method));
                } else {
                    docItem.setHttpMethodList(httpMethodList);
                }
                docItems.add(docItem);
            }
        }

        docItems.sort(Comparator.comparing(DocItem::getApiOrder).thenComparing(DocItem::getName));

        List<DocModule> docModuleList = docItems.stream()
            .collect(Collectors.groupingBy(DocItem::getModule))
            .entrySet()
            .stream()
            .map(entry -> {
                List<DocItem> docItemList = entry.getValue();
                DocModule docModule = new DocModule();
                docModule.setModule(entry.getKey());
                docModule.setDocItems(docItemList);
                docModule.setOrder(getMuduleOrder(docItemList));
                return docModule;
            })
            .sorted(Comparator.comparing(DocModule::getOrder))
            .collect(Collectors.toList());

        DocInfo docInfo = new DocInfo();
        docInfo.setTitle(title);
        docInfo.setDocModuleList(docModuleList);
        return docInfo;
    }

    private int getMuduleOrder(final List<DocItem> items) {
        if (CollectionUtils.isEmpty(items)) {
            return Integer.MAX_VALUE;
        }
        List<DocItem> docItemList = new ArrayList<>(items);
        docItemList.sort(Comparator.comparing(DocItem::getModuleOrder));
        return docItemList.get(0).getModuleOrder();
    }

    protected Collection<String> getHttpMethods(final JsonObject pathInfo) {
        return pathInfo.keySet().stream()
                .filter(PATH_ITEM_OPERATION_KEYS::contains)
                .sorted()
                .collect(Collectors.toList());
    }

    protected DocItem buildDocItem(final JsonObject docInfo, final JsonObject docRoot, final SwaggerVersion version) {
        String operationPath = docInfo.get("real_req_path").getAsString();
        String basePath = docInfo.get("basePath").getAsString();
        String apiName = basePath.endsWith(Constants.PATH_SEPARATOR) && operationPath.startsWith(Constants.PATH_SEPARATOR)
                ? basePath.substring(0, basePath.length() - 1) + operationPath : basePath + operationPath;

        DocItem docItem = new DocItem();
        docItem.setName(apiName);
        if (Objects.nonNull(docInfo.get("summary"))) {
            docItem.setSummary(docInfo.get("summary").getAsString());
        }
        if (Objects.nonNull(docInfo.get(DESCRIPTION))) {
            docItem.setDescription(docInfo.get(DESCRIPTION).getAsString());
        }
        docItem.setConsumes(readMediaTypes(docInfo, docRoot, version, "consumes"));
        docItem.setProduces(readMediaTypes(docInfo, docRoot, version, "produces"));

        if (Objects.nonNull(docInfo.get("multiple"))) {
            docItem.setMultiple(true);
        }
        if (Objects.nonNull(docInfo.get("apiResponse"))) {
            docItem.setBizCodeList(GsonUtils.getInstance().fromList(docInfo.get("apiResponse").getAsString(), CustomCode.class));
        }
        if (Objects.nonNull(docInfo.get("module_order"))) {
            docItem.setModuleOrder(NumberUtils.toInt(docInfo.get("module_order").getAsString(), 0));
        }
        if (Objects.nonNull(docInfo.get("api_order"))) {
            docItem.setApiOrder(NumberUtils.toInt(docInfo.get("api_order").getAsString(), 0));
        }
        String moduleName = this.buildModuleName(docInfo, docRoot, basePath);
        docItem.setModule(moduleName);
        this.buildRequestParameterList(docItem, docInfo, docRoot, version);
        List<DocParameter> responseParameterList = this.buildResponseParameterList(docInfo, docRoot, version);
        docItem.setResponseParameters(responseParameterList);
        return docItem;
    }

    private List<String> readMediaTypes(final JsonObject operation, final JsonObject document,
                                        final SwaggerVersion version, final String field) {
        // An explicit empty operation list clears the Swagger 2 document default.
        final JsonObject source = version == SwaggerVersion.V2 && !operation.has(field) ? document : operation;
        return GsonUtils.getGson().fromJson(source.getAsJsonArray(field), new TypeToken<List<String>>() {
        }.getType());
    }

    protected String buildModuleName(final JsonObject docInfo, final JsonObject docRoot, final String basePath) {
        JsonArray tags = docInfo.getAsJsonArray("tags");
        if (Objects.nonNull(tags) && !tags.isEmpty()) {
            return tags.get(0).getAsString();
        }
        return Optional.ofNullable(docRoot.getAsJsonObject("info")).map(jsonObject -> jsonObject.get("title").getAsString()).orElse(basePath);
    }

    protected void buildRequestParameterList(final DocItem docItem, final JsonObject docInfo,
                                           final JsonObject docRoot, final SwaggerVersion version) {
        Optional<JsonArray> parametersOptional = Optional.ofNullable(docInfo.getAsJsonArray(PARAMETERS));
        JsonArray parameters = parametersOptional.orElse(new JsonArray());
        List<DocParameter> docRequestParameterList = new ArrayList<>();
        Set<DocParameter> literalDottedParameters = new HashSet<>();
        List<DocParameter> docHeaderParameterList = new ArrayList<>();
        
        for (int i = 0; i < parameters.size(); i++) {
            JsonObject fieldJson = parameters.get(i).getAsJsonObject();
            if (version == SwaggerVersion.V2 && fieldJson.has(SCHEMA_REFERENCE)) {
                fieldJson = resolveSwaggerParameter(docRoot, fieldJson.get(SCHEMA_REFERENCE));
            }
            JsonObject schema = fieldJson.getAsJsonObject(SCHEMA);
            
            JsonElement schemaType = Objects.isNull(schema) ? null : schema.get(SCHEMA_TYPE);
            boolean hasStringType = Objects.nonNull(schemaType) && schemaType.isJsonPrimitive() && schemaType.getAsJsonPrimitive().isString();
            boolean hasInlineSchema = version == SwaggerVersion.V3 && hasStringType
                    && !schema.has(SCHEMA_REFERENCE) && SCALAR_PARAMETER_TYPES.contains(schemaType.getAsString());
            if (Objects.nonNull(schema) && !hasInlineSchema) {
                RefInfo refInfo = getRefInfo(schema, version);
                if (Objects.nonNull(refInfo)) {
                    List<DocParameter> parameterList = this.buildDocParameters(refInfo.ref, docRoot, true, version);
                    docRequestParameterList.addAll(parameterList);
                }
            } else {
                DocParameter docParameter = GsonUtils.getInstance().fromJson(fieldJson, DocParameter.class);
                if (hasInlineSchema) {
                    docParameter.setType(schemaType.getAsString());
                    if (schema.has(SCHEMA_MAX_LENGTH)) {
                        docParameter.setMaxLength(schema.get(SCHEMA_MAX_LENGTH).getAsString());
                    }
                }
                JsonElement inElement = fieldJson.get("in");
                if (Objects.nonNull(inElement) && "header".equals(inElement.getAsString())) {
                    docHeaderParameterList.add(docParameter);
                } else {
                    docRequestParameterList.add(docParameter);
                    // A scalar operation parameter uses its declared name on the wire.
                    if (hasInlineSchema && docParameter.getName().contains(PARAMETER_PATH_SEPARATOR)) {
                        literalDottedParameters.add(docParameter);
                    }
                }
            }
        }

        Map<String, List<DocParameter>> collect = docRequestParameterList.stream()
            .filter(docParameter -> docParameter.getName().contains(PARAMETER_PATH_SEPARATOR) && !literalDottedParameters.contains(docParameter))
            .map(docParameter -> {
                String name = docParameter.getName();
                int index = name.indexOf(PARAMETER_PATH_SEPARATOR);
                String module = name.substring(0, index);
                String newName = name.substring(index + PARAMETER_PATH_SEPARATOR.length());
                DocParameter ret = DocParameter.copy(docParameter);
                ret.setName(newName);
                ret.setModule(module);
                return ret;
            })
            .collect(Collectors.groupingBy(DocParameter::getModule));

        collect.forEach((key, value) -> {
            DocParameter moduleDoc = new DocParameter();
            moduleDoc.setName(key);
            moduleDoc.setType(OBJECT);
            moduleDoc.setRefs(value);
            docRequestParameterList.add(moduleDoc);
        });

        List<DocParameter> requestParameterList = docRequestParameterList.stream()
            .filter(docParameter -> !docParameter.getName().contains(PARAMETER_PATH_SEPARATOR) || literalDottedParameters.contains(docParameter))
            .collect(Collectors.toCollection(ArrayList::new));

        if (version == SwaggerVersion.V3) {
            readJsonObject(docInfo, "requestBody").flatMap(body -> buildJsonRequestBody(body, docRoot)).ifPresent(requestParameterList::add);
        }
        docItem.setRequestParameters(requestParameterList);
        docItem.setRequestHeaders(docHeaderParameterList);
    }

    private String swaggerParameterKey(final JsonElement reference) {
        if (!reference.isJsonPrimitive() || !reference.getAsString().startsWith("#")) {
            throw new IllegalArgumentException("Expected a local Swagger 2 parameter reference");
        }
        String pointer = URI.create(reference.getAsString()).getFragment();
        if (!pointer.startsWith(SWAGGER_PARAMETER_PREFIX)) {
            throw new IllegalArgumentException("Expected a Swagger 2 reference under #/parameters/");
        }
        String token = pointer.substring(SWAGGER_PARAMETER_PREFIX.length());
        if (token.contains(Constants.PATH_SEPARATOR) || INVALID_POINTER_ESCAPE.matcher(token).find()) {
            throw new IllegalArgumentException("Invalid Swagger 2 parameter pointer");
        }
        // Decode ~1 first so that ~01 denotes the literal text ~1.
        return token.replace("~1", Constants.PATH_SEPARATOR).replace("~0", "~");
    }

    private JsonObject resolveSwaggerParameter(final JsonObject document, final JsonElement reference) {
        String key = swaggerParameterKey(reference);
        JsonObject definitions = document.getAsJsonObject(PARAMETERS);
        JsonElement target = Objects.isNull(definitions) ? null : definitions.get(key);
        if (Objects.isNull(target) || !target.isJsonObject()) {
            throw new IllegalArgumentException("Unresolved Swagger 2 parameter reference: " + reference);
        }
        JsonObject parameter = target.getAsJsonObject();
        if (parameter.has(SCHEMA_REFERENCE) || !parameter.has("name") || parameter.get("name").isJsonNull()) {
            throw new IllegalArgumentException("Expected a named Swagger 2 parameter at " + reference);
        }
        // Referenced bodies must not enter recursive schema expansion.
        JsonElement location = parameter.get("in");
        if (Objects.isNull(location) || "body".equals(location.getAsString()) || parameter.has(SCHEMA)) {
            throw new IllegalArgumentException("Expected a non-body Swagger 2 parameter at " + reference);
        }
        return parameter;
    }

    private Optional<DocParameter> buildJsonRequestBody(final JsonObject requestBody, final JsonObject docRoot) {
        JsonObject schema = readJsonObject(requestBody, "content")
                .flatMap(content -> readJsonObject(content, "application/json"))
                .flatMap(mediaType -> readJsonObject(mediaType, SCHEMA))
                .orElse(null);
        if (Objects.isNull(schema)) {
            return Optional.empty();
        }
        schema = resolveRequestSchema(schema, docRoot);
        if (Objects.isNull(schema)) {
            return Optional.empty();
        }
        JsonElement type = schema.get(SCHEMA_TYPE);
        if (Objects.isNull(type) ? !schema.has(PROPERTIES) : !type.isJsonPrimitive() || !OBJECT.equals(type.getAsString())) {
            return Optional.empty();
        }
        DocParameter body = new DocParameter();
        body.setName(REQUEST_BODY_GROUP_LABEL);
        body.setType(OBJECT);
        JsonElement required = requestBody.get(REQUIRED);
        body.setRequired(Objects.nonNull(required) && required.isJsonPrimitive() && required.getAsJsonPrimitive().isBoolean() && required.getAsBoolean());
        body.setRefs(buildRequestBodyFields(schema, docRoot));
        return Optional.of(body);
    }

    private JsonObject resolveRequestSchema(final JsonObject schema, final JsonObject docRoot) {
        JsonElement ref = schema.get(SCHEMA_REFERENCE);
        if (Objects.isNull(ref)) {
            return schema;
        }
        if (!ref.isJsonPrimitive() || !ref.getAsJsonPrimitive().isString()) {
            return null;
        }
        String schemaName = getLocalOpenApiSchemaName(ref.getAsString());
        if (Objects.isNull(schemaName) || schemaName.isEmpty()) {
            return null;
        }
        JsonObject definitions = getSchemaDefinitions(docRoot, SwaggerVersion.V3);
        JsonElement model = Objects.isNull(definitions) ? null : definitions.get(schemaName);
        if (Objects.isNull(model) || !model.isJsonObject() || model.getAsJsonObject().has(SCHEMA_REFERENCE)) {
            return null;
        }
        return model.getAsJsonObject();
    }

    private boolean isReadOnly(final JsonObject schema) {
        JsonElement readOnly = schema.get("readOnly");
        return Objects.nonNull(readOnly) && readOnly.isJsonPrimitive() && readOnly.getAsJsonPrimitive().isBoolean() && readOnly.getAsBoolean();
    }

    private List<DocParameter> buildRequestBodyFields(final JsonObject schema, final JsonObject docRoot) {
        JsonObject properties = schema.getAsJsonObject(PROPERTIES);
        if (Objects.isNull(properties)) {
            return Collections.emptyList();
        }
        List<String> required = jsonArrayToStringList(schema.getAsJsonArray(REQUIRED));
        List<DocParameter> fields = new ArrayList<>();
        for (Map.Entry<String, JsonElement> property : properties.entrySet()) {
            if (property.getValue().isJsonObject()) {
                String name = property.getKey();
                buildRequestBodyField(name, property.getValue().getAsJsonObject(), required.contains(name), docRoot).ifPresent(fields::add);
            }
        }
        return fields;
    }

    private Optional<DocParameter> buildRequestBodyField(final String name, final JsonObject propertySchema, final boolean required, final JsonObject docRoot) {
        JsonObject field = resolveRequestSchema(propertySchema, docRoot);
        if (Objects.isNull(field) || isReadOnly(propertySchema) || isReadOnly(field)) {
            return Optional.empty();
        }
        JsonElement type = field.get(SCHEMA_TYPE);
        if (Objects.nonNull(type) && (!type.isJsonPrimitive() || !type.getAsJsonPrimitive().isString())) {
            return Optional.empty();
        }
        DocParameter parameter = new DocParameter();
        parameter.setName(name);
        parameter.setType(Objects.isNull(type) ? null : type.getAsString());
        parameter.setRequired(required);
        readPrimitiveString(field, DESCRIPTION).ifPresent(parameter::setDescription);
        readPrimitiveString(field, SCHEMA_MAX_LENGTH).ifPresent(parameter::setMaxLength);
        // OpenAPI 3.0 Reference Objects ignore sibling annotations.
        JsonObject exampleSource = readPrimitiveString(docRoot, "openapi").filter(version -> version.startsWith("3.0.")).isPresent()
                ? field : propertySchema;
        Optional.ofNullable(exampleSource.get("example"))
                .or(() -> Optional.ofNullable(field.get("example")))
                .filter(example -> !example.isJsonNull())
                .map(example -> example.isJsonPrimitive() ? example.getAsString() : example.toString())
                .ifPresent(parameter::setExample);
        readPrimitiveString(exampleSource, "x-example")
                .or(() -> readPrimitiveString(field, "x-example"))
                .ifPresent(parameter::setXExample);
        return Optional.of(parameter);
    }

    private Optional<JsonObject> readJsonObject(final JsonObject parent, final String name) {
        return Optional.ofNullable(parent.get(name)).filter(JsonElement::isJsonObject).map(JsonElement::getAsJsonObject);
    }

    private Optional<String> readPrimitiveString(final JsonObject field, final String name) {
        return Optional.ofNullable(field.get(name)).filter(JsonElement::isJsonPrimitive).map(JsonElement::getAsString);
    }

    protected List<DocParameter> buildResponseParameterList(final JsonObject docInfo, 
                                                          final JsonObject docRoot, 
                                                          final SwaggerVersion version) {
        RefInfo refInfo = getResponseRefInfo(docInfo, docRoot, version);
        List<DocParameter> respParameterList = Collections.emptyList();
        
        if (Objects.nonNull(refInfo)) {
            String responseRef = refInfo.ref;
            respParameterList = this.buildDocParameters(responseRef, docRoot, true, version);
            
            // If it returns an array
            if (refInfo.isArray) {
                DocParameter docParameter = new DocParameter();
                docParameter.setName("items");
                docParameter.setType("array");
                docParameter.setRefs(respParameterList);
                respParameterList = Collections.singletonList(docParameter);
            }
        }
        return respParameterList;
    }

    protected List<DocParameter> buildDocParameters(final String ref, final JsonObject docRoot, 
                                                   final boolean doSubRef, final SwaggerVersion version) {
        JsonObject schemaDefinitions = getSchemaDefinitions(docRoot, version);
        if (Objects.isNull(schemaDefinitions)) {
            return Collections.emptyList();
        }
        
        JsonElement responseObjectElement = schemaDefinitions.get(ref);
        if (Objects.isNull(responseObjectElement) || !responseObjectElement.isJsonObject()) {
            return Collections.emptyList();
        }
        JsonObject responseObject = responseObjectElement.getAsJsonObject();
        
        JsonObject properties = responseObject.getAsJsonObject(PROPERTIES);
        JsonArray requiredProperties = responseObject.getAsJsonArray(REQUIRED);
        List<String> requiredFieldList = this.jsonArrayToStringList(requiredProperties);
        List<DocParameter> docParameterList = new ArrayList<>();
        
        if (Objects.isNull(properties)) {
            return docParameterList;
        }
        final Set<String> path = this.ancestorRefs.get();
        final boolean addedToPath = path.add(ref);
        try {
            Set<String> fieldNames = properties.keySet();
            for (String fieldName : fieldNames) {
                JsonElement fieldElement = properties.get(fieldName);
                // An OpenAPI 3.1 property may legally be a boolean schema with no model to expand.
                if (Objects.isNull(fieldElement) || !fieldElement.isJsonObject()) {
                    continue;
                }
                JsonObject fieldInfo = fieldElement.getAsJsonObject();
                JsonObject convertibleInfo = fieldInfo.deepCopy();
                JsonElement typeMember = convertibleInfo.get(SCHEMA_TYPE);
                if (Objects.nonNull(typeMember) && !typeMember.isJsonPrimitive()) {
                    convertibleInfo.remove(SCHEMA_TYPE);
                }
                JsonElement requiredMember = convertibleInfo.get(REQUIRED);
                if (Objects.nonNull(requiredMember) && !requiredMember.isJsonPrimitive()) {
                    convertibleInfo.remove(REQUIRED);
                }
                DocParameter docParameter = GsonUtils.getInstance().fromJson(convertibleInfo, DocParameter.class);
                docParameter.setName(fieldName);
                docParameter.setRequired(requiredFieldList.contains(fieldName));

                if (Objects.nonNull(fieldInfo.get(SCHEMA_MAX_LENGTH))) {
                    docParameter.setMaxLength(fieldInfo.get(SCHEMA_MAX_LENGTH).getAsString());
                } else {
                    docParameter.setMaxLength("-");
                }
                JsonElement requiredElement = fieldInfo.get(REQUIRED);
                if (Objects.nonNull(requiredElement) && requiredElement.isJsonPrimitive()) {
                    docParameter.setRequired(Boolean.parseBoolean(requiredElement.getAsString()));
                }
                docParameterList.add(docParameter);
                RefInfo refInfo = this.getRefInfo(fieldInfo, version);
                if (Objects.nonNull(refInfo) && doSubRef) {
                    String subRef = refInfo.ref;
                    // Stop expanding a schema that is already on the current reference path, so a cycle
                    // such as A -> B -> A terminates the way a direct self reference A -> A already does.
                    boolean nextDoRef = !path.contains(subRef);
                    List<DocParameter> refs = buildDocParameters(subRef, docRoot, nextDoRef, version);
                    docParameter.setRefs(refs);
                }
            }
        } finally {
            if (addedToPath) {
                path.remove(ref);
            }
            if (path.isEmpty()) {
                this.ancestorRefs.remove();
            }
        }
        return docParameterList;
    }

    private List<String> jsonArrayToStringList(final JsonArray jsonArray) {
        if (Objects.isNull(jsonArray)) {
            return Collections.emptyList();
        }
        List<String> list = new ArrayList<>(jsonArray.size());
        for (JsonElement jsonElement : jsonArray) {
            if (jsonElement.isJsonNull()) {
                continue;
            }
            String objStr = jsonElement.getAsString();
            list.add(objStr);
        }
        return list;
    }

    /**
     * Simple object return, pure array return.
     *
     * @param docInfo docInfo
     * @param docRoot docRoot
     * @param version version
     * @return RefInfo
     */
    protected RefInfo getResponseRefInfo(final JsonObject docInfo, final JsonObject docRoot, final SwaggerVersion version) {
        JsonObject responses = docInfo.getAsJsonObject("responses");
        if (Objects.isNull(responses)) {
            return null;
        }
        return responses.entrySet().stream()
                .filter(entry -> SUCCESS_STATUS_CODE.matcher(entry.getKey()).matches() && entry.getValue().isJsonObject())
                .sorted(Map.Entry.comparingByKey())
                .map(entry -> getResponseSchemaRef(entry.getValue().getAsJsonObject(), docRoot, version))
                .filter(Objects::nonNull)
                .findFirst()
                .orElse(null);
    }

    private RefInfo getResponseSchemaRef(final JsonObject response, final JsonObject docRoot, final SwaggerVersion version) {
        if (version == SwaggerVersion.V2) {
            return getRefInfo(response.get(SCHEMA), docRoot, version);
        }
        return Optional.ofNullable(response.getAsJsonObject("content"))
                .flatMap(jsonObject -> Optional.ofNullable(jsonObject.getAsJsonObject("application/json")))
                .map(media -> getRefInfo(media.get(SCHEMA), docRoot, version))
                .orElse(null);
    }

    private RefInfo getRefInfo(final JsonElement schema, final JsonObject docRoot, final SwaggerVersion version) {
        RefInfo refInfo = getRefInfo(schema, version);
        if (Objects.isNull(refInfo)) {
            return null;
        }
        JsonObject schemaDefinitions = getSchemaDefinitions(docRoot, version);
        if (Objects.isNull(schemaDefinitions)) {
            return null;
        }
        // an OpenAPI 3.1 schema may legally be a boolean; a $ref to one is not
        // a supported model, so treat it as unresolvable instead of casting
        JsonElement target = schemaDefinitions.get(refInfo.ref);
        if (Objects.isNull(target) || !target.isJsonObject()) {
            return null;
        }
        return refInfo;
    }

    private RefInfo getRefInfo(final JsonElement schema, final SwaggerVersion version) {
        if (Objects.isNull(schema) || !schema.isJsonObject()) {
            return null;
        }
        JsonObject object = schema.getAsJsonObject();
        boolean isArray = "array".equals(stringMember(object, "type"));
        String ref = stringMember(isArray ? object.get("items") : schema, "$ref");
        if (StringUtils.isBlank(ref)) {
            return null;
        }
        
        // Parse reference path
        if (version == SwaggerVersion.V2) {
            // v2: #/definitions/ModelName
            if (ref.startsWith("#/definitions/")) {
                ref = ref.substring("#/definitions/".length());
            }
        } else {
            // v3: #/components/schemas/ModelName
            String schemaName = getLocalOpenApiSchemaName(ref);
            if (Objects.nonNull(schemaName)) {
                ref = schemaName;
            }
        }
        
        RefInfo refInfo = new RefInfo();
        refInfo.isArray = isArray;
        refInfo.ref = ref;
        return refInfo;
    }

    private String getLocalOpenApiSchemaName(final String ref) {
        String prefix = "#/components/schemas/";
        return ref.startsWith(prefix) ? ref.substring(prefix.length()) : null;
    }

    private static String stringMember(final JsonElement object, final String name) {
        if (Objects.isNull(object) || !object.isJsonObject()) {
            return null;
        }
        JsonElement member = object.getAsJsonObject().get(name);
        return Objects.nonNull(member) && member.isJsonPrimitive() && member.getAsJsonPrimitive().isString() ? member.getAsString() : null;
    }

    /**
     * Extract base path based on Swagger version.
     *
     * @param docRoot docRoot
     * @param version version
     * @return base path
     */
    private String extractBasePath(final JsonObject docRoot, final SwaggerVersion version) {
        if (version == SwaggerVersion.V2) {
            // Swagger 2.0: use basePath field
            return Optional.ofNullable(docRoot.get("basePath"))
                .map(JsonElement::getAsString)
                .orElse("/");
        } else {
            // OpenAPI 3.0: use servers[0].url
            return Optional.ofNullable(docRoot.getAsJsonArray("servers"))
                .filter(servers -> !servers.isEmpty())
                .map(servers -> servers.get(0).getAsJsonObject())
                .map(server -> server.get("url"))
                .map(JsonElement::getAsString)
                .map(this::extractPathFromUrl)
                .orElse("/");
        }
    }

    /**
     * Extract path from server URL.
     * For example: "https://api.example.com/v1" -> "/v1"
     *
     * @param url server URL
     * @return path part of URL
     */
    private String extractPathFromUrl(final String url) {
        if (Objects.isNull(url) || url.trim().isEmpty()) {
            return "/";
        }
        
        try {
            // Handle relative URLs
            if (url.startsWith("/")) {
                return url;
            }
            
            // Handle absolute URLs
            URL parsedUrl = new URL(url);
            String path = parsedUrl.getPath();
            return Objects.isNull(path) || path.trim().isEmpty() ? "/" : path;
        } catch (Exception e) {
            // If URL parsing fails, try to extract path manually
            int protocolIndex = url.indexOf("://");
            if (protocolIndex != -1) {
                String afterProtocol = url.substring(protocolIndex + 3);
                int pathIndex = afterProtocol.indexOf("/");
                if (pathIndex != -1) {
                    return afterProtocol.substring(pathIndex);
                }
            }
            return "/";
        }
    }

    /**
     * Detect Swagger version.
     *
     * @param docRoot docRoot
     * @return SwaggerVersion
     */
    private SwaggerVersion detectSwaggerVersion(final JsonObject docRoot) {
        // Check if openapi field exists (v3)
        if (docRoot.has("openapi")) {
            return SwaggerVersion.V3;
        }
        
        // Check if swagger field exists with value 2.0 (v2)
        if (docRoot.has("swagger")) {
            String swaggerVersion = docRoot.get("swagger").getAsString();
            if (swaggerVersion.startsWith("2.")) {
                return SwaggerVersion.V2;
            }
        }
        
        // Default to v3
        return SwaggerVersion.V3;
    }

    /**
     * Get schema definitions by version.
     *
     * @param docRoot docRoot
     * @param version version
     * @return JsonObject
     */
    private JsonObject getSchemaDefinitions(final JsonObject docRoot, final SwaggerVersion version) {
        if (version == SwaggerVersion.V2) {
            return docRoot.getAsJsonObject("definitions");
        } else {
            JsonObject components = docRoot.getAsJsonObject("components");
            if (Objects.isNull(components)) {
                return null;
            }
            return components.getAsJsonObject("schemas");
        }
    }

    private static class RefInfo {

        private boolean isArray;

        private String ref;
    }

}
