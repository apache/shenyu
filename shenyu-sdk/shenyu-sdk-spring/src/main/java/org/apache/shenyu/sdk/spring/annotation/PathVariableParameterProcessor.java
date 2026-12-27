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

import org.apache.commons.lang3.RegExUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.sdk.core.ShenyuRequest;
import org.apache.shenyu.sdk.core.common.RequestTemplate;
import static org.apache.shenyu.sdk.core.util.Util.checkState;
import org.apache.shenyu.sdk.spring.factory.AnnotatedParameterProcessor;
import org.springframework.beans.BeanUtils;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.util.UriUtils;

import java.lang.annotation.Annotation;
import java.nio.charset.StandardCharsets;
import java.util.Map;
import java.util.Objects;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * {@link PathVariable} parameter processor.
 *
 * <p>A string, a number and any other simple value type is converted with {@link String#valueOf(Object)}, also as a
 * value of a map argument.
 *
 * <p>Encoding contract for path variable values, the same rule as OpenFeign 13.6 {@code UriUtils.encodeInternal}:
 * <ul>
 *     <li>every valid percent escape ({@code %} followed by two hex digits) is sent as written, so a value the caller
 *     already encoded is not encoded twice;</li>
 *     <li>all other text is percent-encoded once as a path, including a {@code %} that does not start a valid escape
 *     ({@code 100%} is sent as {@code 100%25});</li>
 *     <li>{@code /} is kept, as with OpenFeign's default {@code decodeSlash=true}, so a value containing {@code /} adds
 *     path segments, while an encoded {@code %2F} stays inside one segment.</li>
 * </ul>
 * As a consequence a literal {@code %} followed by two hex digits cannot be sent as data: {@code 50%20off} reaches the
 * server as {@code 50 off}. Pass {@code 50%2520off} to send the literal text. Query values are different:
 * {@link RequestParamParameterProcessor} encodes every {@code %}.
 */
public class PathVariableParameterProcessor implements AnnotatedParameterProcessor {

    private static final Class<PathVariable> ANNOTATION = PathVariable.class;

    private static final Pattern PERCENT_ESCAPE = Pattern.compile("%[0-9A-Fa-f]{2}");

    @Override
    public Class<? extends Annotation> getAnnotationType() {
        return ANNOTATION;
    }

    @Override
    public boolean processArgument(final ShenyuRequest shenyuRequest, final Annotation annotation, final Object arg) {
        String name = StringUtils.defaultIfBlank(ANNOTATION.cast(annotation).value(), ANNOTATION.cast(annotation).name());
        RequestTemplate requestTemplate = shenyuRequest.getRequestTemplate();
        checkState(isScalar(arg) && StringUtils.isNotBlank(name) || arg instanceof Map,
            "PathVariable must be a scalar such as a string or a number, or a Map of scalars, and needs a name when it is a scalar at the method %s.", requestTemplate.getMethod());

        if (!(arg instanceof Map)) {
            String varName = "{" + name + "}";
            String varNameRegex = "\\{" + name + "\\}";
            if (shenyuRequest.getUrl().contains(varName)) {
                shenyuRequest.setUrl(RegExUtils.replaceAll(shenyuRequest.getUrl(), varNameRegex,
                        Matcher.quoteReplacement(encodePathVariable(String.valueOf(arg)))));
            }
            return true;
        }
        String url = shenyuRequest.getUrl();
        for (Map.Entry<?, ?> entry : ((Map<?, ?>) arg).entrySet()) {
            final Object key = entry.getKey();
            final Object value = entry.getValue();
            if (key instanceof String && isScalar(value)) {
                String varName = "{" + key + "}";
                String varNameRegex = "\\{" + key + "\\}";
                if (url.contains(varName)) {
                    url = RegExUtils.replaceAll(url, varNameRegex,
                            Matcher.quoteReplacement(encodePathVariable(String.valueOf(value))));
                }
            }
        }
        shenyuRequest.setUrl(url);
        return true;
    }

    private static boolean isScalar(final Object value) {
        return Objects.nonNull(value) && BeanUtils.isSimpleValueType(value.getClass());
    }

    private static String encodePathVariable(final String raw) {
        // see the class javadoc: valid escapes pass through, the text between them is encoded as a path (keeping '/')
        Matcher escape = PERCENT_ESCAPE.matcher(raw);
        StringBuilder encoded = new StringBuilder(raw.length());
        int start = 0;
        while (escape.find()) {
            encoded.append(UriUtils.encodePath(raw.substring(start, escape.start()), StandardCharsets.UTF_8)).append(escape.group());
            start = escape.end();
        }
        return encoded.append(UriUtils.encodePath(raw.substring(start), StandardCharsets.UTF_8)).toString();
    }
}
