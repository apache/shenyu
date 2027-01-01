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

package org.apache.shenyu.sdk.spring.proxy;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.node.MissingNode;
import com.google.common.reflect.TypeToken;
import org.apache.shenyu.common.utils.JsonUtils;
import org.apache.shenyu.sdk.core.ShenyuRequest;
import org.apache.shenyu.sdk.core.ShenyuResponse;
import org.apache.shenyu.sdk.core.client.ShenyuSdkClient;
import org.apache.shenyu.sdk.core.common.RequestTemplate;
import org.apache.shenyu.sdk.spring.ShenyuClient;
import org.apache.shenyu.sdk.spring.factory.AnnotatedParameterProcessor;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatusCode;
import org.springframework.http.InvalidMediaTypeException;
import org.springframework.http.MediaType;
import org.springframework.util.ObjectUtils;
import org.springframework.util.StringUtils;
import org.springframework.web.client.HttpClientErrorException;

import java.io.IOException;
import java.lang.annotation.Annotation;
import java.lang.reflect.Method;
import java.lang.reflect.ParameterizedType;
import java.lang.reflect.Type;
import java.util.Map;
import java.util.Objects;

/**
 * ShenyuClientMethodHandler.
 */
public class ShenyuClientMethodHandler {

    private static final Logger log = LoggerFactory.getLogger(ShenyuClientMethodHandler.class);

    private static final char BYTE_ORDER_MARK = 0xFEFF;

    private final ShenyuClient shenyuClient;

    private final ShenyuSdkClient shenyuHttpClient;

    private final RequestTemplate requestTemplate;

    private final Map<Class<? extends Annotation>, AnnotatedParameterProcessor> annotatedArgumentProcessors;

    private final Type resolvedReturnType;

    public ShenyuClientMethodHandler(final ShenyuClient shenyuClient,
                                     final RequestTemplate requestTemplate,
                                     final ShenyuSdkClient shenyuHttpClient,
                                     final Map<Class<? extends Annotation>, AnnotatedParameterProcessor> annotatedArgumentProcessors) {
        this(shenyuClient, requestTemplate, shenyuHttpClient, annotatedArgumentProcessors, null);
    }

    ShenyuClientMethodHandler(final ShenyuClient shenyuClient,
                              final RequestTemplate requestTemplate,
                              final ShenyuSdkClient shenyuHttpClient,
                              final Map<Class<? extends Annotation>, AnnotatedParameterProcessor> annotatedArgumentProcessors,
                              final Class<?> apiClass) {
        this.shenyuClient = shenyuClient;
        this.requestTemplate = requestTemplate;
        this.shenyuHttpClient = shenyuHttpClient;
        this.annotatedArgumentProcessors = annotatedArgumentProcessors;
        this.resolvedReturnType = resolveReturnType(requestTemplate.getMethod(), apiClass);
    }

    private static Type resolveReturnType(final Method method, final Class<?> apiClass) {
        if (Objects.isNull(method)) {
            return null;
        }
        final Type declared = method.getGenericReturnType();
        // The same inherited method can bind T differently on each client interface.
        if (Objects.nonNull(apiClass) && method.getDeclaringClass() != apiClass) {
            return TypeToken.of(apiClass).resolveType(declared).getType();
        }
        return declared instanceof ParameterizedType ? declared : method.getReturnType();
    }

    /**
     * invoke.
     *
     * @param args args
     * @return {@link Object}
     * @throws IOException err
     */
    public Object invoke(final Object[] args) throws IOException {
        final ShenyuRequest shenyuRequest = targetProcessor(requestTemplate, args);
        final ShenyuResponse shenyuResponse = shenyuHttpClient.execute(shenyuRequest);
        final Class<?> returnType = shenyuRequest.getRequestTemplate().getReturnType();
        final Method method = requestTemplate.getMethod();
        // A custom contract can override the method's erased return class.
        return handlerResponse(shenyuResponse, Objects.nonNull(method) && method.getReturnType() == returnType ? resolvedReturnType : returnType);
    }

    private Object handlerResponse(final ShenyuResponse shenyuResponse, final Type returnType) {
        if (Objects.isNull(shenyuResponse)) {
            return null;
        }
        // the raw ShenyuResponse return type is an explicit escape hatch: hand the response back untouched
        if (ShenyuResponse.class == returnType) {
            return shenyuResponse;
        }
        final HttpStatusCode status = HttpStatusCode.valueOf(shenyuResponse.getStatus());
        if (!status.is2xxSuccessful()) {
            log.warn("handlerResponse http status warn shenyuResponse {}", JsonUtils.toJson(shenyuResponse));
            throw new HttpClientErrorException(status);
        }
        return decodeBody(shenyuResponse, returnType);
    }

    private Object decodeBody(final ShenyuResponse shenyuResponse, final Type returnType) {
        if (String.class == returnType && StringUtils.hasLength(shenyuResponse.getBody()) && hasPlainTextContentType(shenyuResponse)) {
            return shenyuResponse.getBody();
        }
        if (void.class == returnType || !StringUtils.hasText(shenyuResponse.getBody())) {
            return null;
        }
        if (String.class == returnType) {
            return decodeString(shenyuResponse.getBody());
        }
        if (returnType instanceof Class<?> rawType) {
            return JsonUtils.jsonToObject(shenyuResponse.getBody(), rawType);
        }
        return JsonUtils.jsonToObject(shenyuResponse.getBody(), returnType);
    }

    private String decodeString(final String body) {
        // OkHttp removes a byte order mark, the Apache client keeps it
        final String json = StringUtils.trimLeadingCharacter(body, BYTE_ORDER_MARK);
        final JsonNode node = JsonUtils.tryJsonToNode(json).orElseGet(MissingNode::getInstance);
        if (node.isTextual() || node.isNull()) {
            return node.textValue();
        }
        // the mapper keeps the digits of a number, such as 1.10, and drops the space around it
        return node.isValueNode() ? JsonUtils.jsonToObject(json, String.class) : body;
    }

    private boolean hasPlainTextContentType(final ShenyuResponse response) {
        if (Objects.isNull(response.getHeaders())) {
            return false;
        }
        return response.getHeaders().entrySet().stream()
                .filter(entry -> HttpHeaders.CONTENT_TYPE.equalsIgnoreCase(entry.getKey()))
                .map(Map.Entry::getValue)
                .filter(Objects::nonNull)
                .flatMap(values -> values.stream())
                .filter(StringUtils::hasText)
                .findFirst()
                .map(this::isPlainText)
                .orElse(false);
    }

    private boolean isPlainText(final String contentType) {
        try {
            return MediaType.TEXT_PLAIN.equalsTypeAndSubtype(MediaType.parseMediaType(contentType));
        } catch (InvalidMediaTypeException ignored) {
            return false;
        }
    }

    private ShenyuRequest targetProcessor(final RequestTemplate requestTemplate, final Object[] args) {
        final RequestTemplate requestTemplateFrom = RequestTemplate.from(requestTemplate);
        ShenyuRequest request = requestTemplateFrom.request();
        for (RequestTemplate.ParamMetadata paramMetadata : requestTemplateFrom.getParamMetadataList()) {
            final Annotation[] paramAnnotations = paramMetadata.getParamAnnotations();
            for (Annotation paramAnnotation : paramAnnotations) {
                final AnnotatedParameterProcessor processor = annotatedArgumentProcessors.get(paramAnnotation.annotationType());
                if (ObjectUtils.isEmpty(processor)) {
                    continue;
                }
                processor.processArgument(request, paramAnnotation, args[paramMetadata.getParamIndexOnMethod()]);
            }
        }
        return request;
    }
}
