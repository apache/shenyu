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

package org.apache.shenyu.e2e.testcase.logging.elasticsearch;

import com.fasterxml.jackson.core.JsonProcessingException;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import org.junit.jupiter.api.Test;

import java.net.URI;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

class ElasticSearchLogConsumptionTest {

    private static final ObjectMapper MAPPER = new ObjectMapper();

    private static final URI ENDPOINT = URI.create("/anything/elasticsearch?e2e=current-request");

    @Test
    void ignoresEarlierRequestsWithADifferentQuery() {
        assertTrue(DividePluginCases.findRequestLog(
                List.of(log("/anything/elasticsearch?e2e=old-request")), ENDPOINT).isEmpty());
    }

    @Test
    void findsOnlyTheExactPathAndQueryForThisRequest() {
        var documents = List.of(
                log("/anything/elasticsearch?e2e=current-request-more"),
                log("/another/anything/elasticsearch?e2e=current-request"),
                log(ENDPOINT.toString()));
        var matched = DividePluginCases.findRequestLog(documents, ENDPOINT).orElseThrow();
        assertEquals("http://gateway" + ENDPOINT, matched.path("requestUri").asText());
    }

    @Test
    void acceptsAnAbsoluteGatewayUri() {
        var matched = DividePluginCases.findRequestLog(
                List.of(document("{\"requestUri\":\"http://gateway" + ENDPOINT + "\"}")), ENDPOINT).orElseThrow();
        assertEquals("http://gateway" + ENDPOINT, matched.path("requestUri").asText());
    }

    @Test
    void skipsDocumentsWithoutAUsableRequestUriBeforeTheCurrentRequest() {
        var documents = List.of(
                document("{}"),
                document("{\"requestUri\":null}"),
                document("{\"requestUri\":\" \"}"),
                document("{\"requestUri\":\"/invalid uri\"}"),
                log(ENDPOINT.toString()));
        var matched = DividePluginCases.findRequestLog(documents, ENDPOINT).orElseThrow();
        assertEquals("http://gateway" + ENDPOINT, matched.path("requestUri").asText());
    }

    private static JsonNode log(final String endpoint) {
        return document("{\"requestUri\":\"http://gateway" + endpoint + "\"}");
    }

    private static JsonNode document(final String json) {
        try {
            return MAPPER.readTree(json);
        } catch (JsonProcessingException e) {
            throw new IllegalArgumentException(json, e);
        }
    }
}
