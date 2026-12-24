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

package org.apache.shenyu.sdk.spring.annotation;

import static com.google.common.base.Strings.emptyToNull;
import java.lang.annotation.Annotation;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.sdk.core.ShenyuRequest;
import org.apache.shenyu.sdk.core.common.RequestTemplate;
import static org.apache.shenyu.sdk.core.util.Util.checkState;
import org.apache.shenyu.sdk.spring.factory.AnnotatedParameterProcessor;
import org.springframework.http.HttpHeaders;
import org.springframework.util.CollectionUtils;
import org.springframework.web.bind.annotation.RequestHeader;
import org.springframework.web.bind.annotation.ValueConstants;

/**
 * {@link RequestHeader} parameter processor.
 *
 * <p>A named scalar (for example a string, number, boolean or enum) produces one
 * header value using {@link String#valueOf(Object)}. A collection or array,
 * including a primitive array, produces one value per element in iteration or
 * array order.
 *
 * <p>Expansion stops after one level. A nested collection, array or map is
 * converted to a single string, and an {@link Optional} is not unwrapped. Pass
 * their scalar values explicitly when that string representation is unsuitable.
 *
 * <p>A top-level map or Spring
 * {@link org.springframework.http.HttpHeaders} uses its string keys as header
 * names and supports string values or collections of strings.
 */
public class RequestHeaderParameterProcessor implements AnnotatedParameterProcessor {

    private static final Class<RequestHeader> ANNOTATION = RequestHeader.class;

    @Override
    public Class<? extends Annotation> getAnnotationType() {
        return ANNOTATION;
    }

    @Override
    public boolean processArgument(final ShenyuRequest shenyuRequest, final Annotation annotation, final Object arg) {
        final RequestHeader requestHeader = ANNOTATION.cast(annotation);
        final String name = StringUtils.defaultIfBlank(requestHeader.value(), requestHeader.name());
        RequestTemplate requestTemplate = shenyuRequest.getRequestTemplate();
        checkState(arg instanceof Map<?, ?> || Objects.nonNull(emptyToNull(name)),
                "RequestHeader.value() was empty on parameter %s", requestTemplate.getMethod().getName());
        Map<String, Collection<String>> headers = shenyuRequest.getHeaders();
        if (arg instanceof HttpHeaders httpHeaders) {
            httpHeaders.forEach((key, values) -> headers.put(key, new ArrayList<>(values)));
            shenyuRequest.setHeaders(headers);
        } else if (arg instanceof Map) {
            ((Map<?, ?>) arg).forEach((key, value) -> {
                if (key instanceof String && value instanceof Collection) {
                    headers.put((String) key, (Collection) value);
                    shenyuRequest.setHeaders(headers);
                } else if (key instanceof String && value instanceof String) {
                    headers.compute((String) key, (header, old) -> {
                        Collection<String> merged = new ArrayList<>(CollectionUtils.isEmpty(old) ? Collections.emptyList() : old);
                        merged.add((String) value);
                        return merged;
                    });
                    shenyuRequest.setHeaders(headers);
                }
            });
        } else {
            final Collection<?> values = headerValues(requestHeader, arg);
            if (!values.isEmpty()) {
                final Collection<String> merged = new ArrayList<>(Optional.ofNullable(headers.get(name)).orElseGet(Collections::emptyList));
                values.forEach(value -> merged.add(String.valueOf(value)));
                headers.put(name, merged);
            }
        }
        return true;
    }

    private Collection<?> headerValues(final RequestHeader requestHeader, final Object arg) {
        if (Objects.isNull(arg) && (!requestHeader.required() || !ValueConstants.DEFAULT_NONE.equals(requestHeader.defaultValue()))) {
            return Collections.emptyList();
        }
        if (arg instanceof Collection<?> values) {
            return values;
        }
        if (Objects.nonNull(arg) && arg.getClass().isArray()) {
            return CollectionUtils.arrayToList(arg);
        }
        return Collections.singletonList(arg);
    }

}
