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

package org.apache.shenyu.admin.config;

import org.apache.shenyu.admin.AbstractConfigurationTest;
import org.apache.shenyu.common.utils.JsonUtils;
import org.junit.jupiter.api.Test;
import org.springframework.mock.web.MockFilterChain;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.web.servlet.config.annotation.CorsRegistry;
import jakarta.servlet.http.HttpServletRequest;

import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * Test cases for WebConfig.
 */
public final class WebConfigurationTest extends AbstractConfigurationTest {

    @Test
    public void testAddCorsMappings() {
        CorsRegistry registry = new CorsRegistry();
        WebConfiguration webConfiguration = new WebConfiguration();
        webConfiguration.addCorsMappings(registry);
        assertEquals(getCorsConfigurationsString(registry), getCorsConfigurationsString(corsRegistryJSONStringExtendBuild()));
    }

    @Test
    public void testConfigurePathMatchKeepsTrailingSlashCompatibility() throws Exception {
        final MockFilterChain chain = new MockFilterChain();
        final MockHttpServletRequest request = new MockHttpServletRequest("POST", "/plugin/");
        new WebConfiguration().trailingSlashFilter().doFilter(request, new MockHttpServletResponse(), chain);
        assertEquals("/plugin", ((HttpServletRequest) chain.getRequest()).getRequestURI());
    }

    private CorsRegistry corsRegistryJSONStringExtendBuild() {
        CorsRegistry registry = new CorsRegistry();
        registry.addMapping("/**")
                .allowedHeaders("Access-Control-Allow-Origin",
                        "*",
                        "Access-Control-Allow-Methods",
                        "POST, GET, OPTIONS, PUT, DELETE",
                        "Access-Control-Allow-Headers",
                        "Origin, X-Requested-With, Content-Type, Accept")
                .allowedOrigins("*")
                .allowedMethods("*");
        return registry;
    }

    private String getCorsConfigurationsString(final CorsRegistry registry) {
        return JsonUtils.toJson(ReflectionTestUtils.invokeMethod(registry, "getCorsConfigurations"));
    }
}
