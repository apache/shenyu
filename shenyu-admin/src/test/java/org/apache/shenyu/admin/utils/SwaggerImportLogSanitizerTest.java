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

package org.apache.shenyu.admin.utils;

import org.apache.shenyu.admin.model.dto.SwaggerImportRequest;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test for {@link SwaggerImportLogSanitizer}.
 */
class SwaggerImportLogSanitizerTest {

    @Test
    void testRedactUrlDropsUserInfoAndRedactsQueryAndFragment() {
        String redacted = SwaggerImportLogSanitizer.redactUrl(
                "https://user:super-secret@swagger.example.com:8443/docs/openapi.json?token=abc123&sig=xyz#fragment-secret");

        assertEquals("https://swagger.example.com:8443/docs/openapi.json?<redacted>#<redacted>", redacted);
        assertFalse(redacted.contains("user"));
        assertFalse(redacted.contains("super-secret"));
        assertFalse(redacted.contains("abc123"));
        assertFalse(redacted.contains("fragment-secret"));
    }

    @Test
    void testRedactUrlKeepsPlainUrl() {
        assertEquals("https://8.8.8.8/swagger.json", SwaggerImportLogSanitizer.redactUrl("https://8.8.8.8/swagger.json"));
        assertEquals("https://swagger.example.com:8443/v3/api-docs",
                SwaggerImportLogSanitizer.redactUrl("https://swagger.example.com:8443/v3/api-docs"));
    }

    @Test
    void testRedactUrlKeepsHostWithUnderscoreAndDropsUserInfo() {
        assertEquals("http://swagger_api:8080/v3/api-docs",
                SwaggerImportLogSanitizer.redactUrl("http://swagger_api:8080/v3/api-docs"));
        assertEquals("http://swagger_api:8080/v3/api-docs?<redacted>",
                SwaggerImportLogSanitizer.redactUrl("http://user:super-secret@swagger_api:8080/v3/api-docs?token=abc123"));
    }

    @Test
    void testRedactUrlStripsMatrixParametersFromPath() {
        String redacted = SwaggerImportLogSanitizer.redactUrl(
                "https://example.com/docs;jsessionid=SECRET/openapi.json;v=2?token=abc123");

        assertEquals("https://example.com/docs/openapi.json?<redacted>", redacted);
        assertFalse(redacted.contains("SECRET"));
        assertFalse(redacted.contains("jsessionid"));
    }

    @Test
    void testRedactUrlHidesUnparseableUrl() {
        assertEquals(SwaggerImportLogSanitizer.REDACTED,
                SwaggerImportLogSanitizer.redactUrl("https://example.com/docs?bad=|token=[secret"));
        assertEquals(SwaggerImportLogSanitizer.REDACTED, SwaggerImportLogSanitizer.redactUrl("not a url"));
    }

    @Test
    void testRequestToStringAndDescribeNeverContainCredentialsOrDescription() {
        SwaggerImportRequest request = new SwaggerImportRequest();
        request.setSwaggerUrl("https://user:super-secret@swagger.example.com/docs?token=abc123#frag");
        request.setProjectName("demo");
        request.setNamespaceId("namespace-1");
        request.setProjectDescription("confidential description");

        String text = request.toString();
        assertTrue(text.contains("https://swagger.example.com/docs?<redacted>#<redacted>"));
        assertTrue(text.contains("demo"));
        assertTrue(text.contains("namespace-1"));
        assertFalse(text.contains("user"));
        assertFalse(text.contains("super-secret"));
        assertFalse(text.contains("abc123"));
        assertFalse(text.contains("confidential description"));

        String described = SwaggerImportLogSanitizer.describe(request.getProjectName(), request.getNamespaceId(), request.getSwaggerUrl());
        assertEquals("projectName='demo', namespaceId='namespace-1', "
                + "swaggerUrl='https://swagger.example.com/docs?<redacted>#<redacted>'", described);
    }

    @Test
    void testDescribeAndToStringStripControlCharacters() {
        SwaggerImportRequest request = new SwaggerImportRequest();
        request.setSwaggerUrl("http://swagger_api:8080/v3/api-docs");
        request.setProjectName("demo\nINFO forged");
        request.setNamespaceId("namespace-1\r\nINFO forged");

        String text = request.toString();
        String described = SwaggerImportLogSanitizer.describe(request.getProjectName(), request.getNamespaceId(), request.getSwaggerUrl());
        assertFalse(text.contains("\n"));
        assertFalse(text.contains("\r"));
        assertFalse(described.contains("\n"));
        assertFalse(described.contains("\r"));
        assertTrue(described.startsWith("projectName='demo_INFO forged', namespaceId='namespace-1__INFO forged'"));
    }
}
