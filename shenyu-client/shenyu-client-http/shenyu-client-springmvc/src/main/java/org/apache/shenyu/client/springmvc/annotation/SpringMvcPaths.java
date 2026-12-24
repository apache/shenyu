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

package org.apache.shenyu.client.springmvc.annotation;

import org.apache.commons.lang3.StringUtils;
import org.springframework.lang.Nullable;
import org.springframework.web.bind.annotation.RequestMapping;

import java.util.Arrays;
import java.util.List;
import java.util.Objects;

/**
 * Resolves the paths registered by the Spring MVC client.
 */
public final class SpringMvcPaths {

    private SpringMvcPaths() {
    }

    /**
     * An explicit gateway path takes precedence over the controller's merged MVC mapping.
     *
     * @param client optional registration policy
     * @param mapping optional Spring MVC mapping
     * @return distinct non-blank paths in declaration order
     */
    public static List<String> resolve(@Nullable final ShenyuSpringMvcClient client, @Nullable final RequestMapping mapping) {
        if (Objects.nonNull(client)) {
            List<String> overrides = paths(client.path());
            if (!overrides.isEmpty()) {
                return overrides;
            }
        }
        return Objects.isNull(mapping) ? List.of() : paths(mapping.path());
    }

    private static List<String> paths(final String[] paths) {
        return Arrays.stream(paths).filter(StringUtils::isNotBlank).distinct().toList();
    }
}
