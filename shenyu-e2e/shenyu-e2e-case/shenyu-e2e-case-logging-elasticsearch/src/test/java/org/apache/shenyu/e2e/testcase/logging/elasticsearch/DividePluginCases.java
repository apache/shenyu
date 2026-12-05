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

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.google.common.collect.Lists;
import io.restassured.builder.ResponseSpecBuilder;
import io.restassured.http.Method;
import org.apache.shenyu.e2e.engine.scenario.ShenYuScenarioProvider;
import org.apache.shenyu.e2e.engine.scenario.specification.ScenarioSpec;
import org.apache.shenyu.e2e.engine.scenario.specification.ShenYuAfterEachSpec;
import org.apache.shenyu.e2e.engine.scenario.specification.ShenYuBeforeEachSpec;
import org.apache.shenyu.e2e.engine.scenario.specification.ShenYuBeforeEachSpec.ShenYuBeforeEachSpecBuilder;
import org.apache.shenyu.e2e.engine.scenario.specification.ShenYuCaseSpec;
import org.apache.shenyu.e2e.engine.scenario.specification.ShenYuScenarioSpec;
import org.apache.shenyu.e2e.model.MatchMode;
import org.apache.shenyu.e2e.model.Plugin;
import org.apache.shenyu.e2e.model.data.Condition;

import java.io.IOException;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.Optional;
import java.util.UUID;

import static org.apache.shenyu.e2e.engine.scenario.function.HttpCheckers.notExists;
import static org.apache.shenyu.e2e.template.ResourceDataTemplate.newBindingData;
import static org.apache.shenyu.e2e.template.ResourceDataTemplate.newConditions;
import static org.apache.shenyu.e2e.template.ResourceDataTemplate.newDivideRuleHandle;
import static org.apache.shenyu.e2e.template.ResourceDataTemplate.newRuleBuilder;
import static org.apache.shenyu.e2e.template.ResourceDataTemplate.newSelectorBuilder;
import static org.apache.shenyu.e2e.template.ResourceDataTemplate.newUpstreamsBuilder;
import static org.awaitility.Awaitility.await;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.equalTo;

public class DividePluginCases implements ShenYuScenarioProvider {

    /**
     * Alias created by the Elasticsearch logging plugin; it points at the daily index.
     */
    static final String INDEX = "shenyu-access-logging";

    private static final String ROUTE = "/anything/elasticsearch";

    private static final String UPSTREAM = "httpbin.org";

    private static final ObjectMapper MAPPER = new ObjectMapper();

    private static final HttpClient HTTP_CLIENT = HttpClient.newBuilder()
            .connectTimeout(Duration.ofSeconds(10))
            .build();

    /**
     * The Elasticsearch REST endpoint exposed to the host by the compose file.
     */
    private static final String ELASTICSEARCH_URL = System.getProperty(
            "shenyu.e2e.elasticsearch.url", "http://localhost:39200");

    // A fresh alias may not exist until the plugin flushes its first access log.
    private static final Duration LOG_QUERY_TIMEOUT = Duration.ofSeconds(90);

    @Override
    public List<ScenarioSpec> get() {
        return Lists.newArrayList(
                testDivideHello(),
                testElasticSearchHello()
        );
    }

    private ShenYuScenarioSpec testDivideHello() {
        return ShenYuScenarioSpec.builder()
                .name("route a request to the HTTP fixture")
                .beforeEachSpec(fixtureRoute().build())
                .caseSpec(ShenYuCaseSpec.builder()
                        .add(request -> request.request(Method.GET, ROUTE).then()
                                .statusCode(200).body("method", equalTo("GET")))
                        .build())
                .afterEachSpec(ShenYuAfterEachSpec.builder().deleteWaiting(notExists(ROUTE)).build())
                .build();
    }

    private ShenYuBeforeEachSpecBuilder fixtureRoute() {
        return ShenYuBeforeEachSpec.builder()
                .addSelectorAndRule(
                        newSelectorBuilder("elasticsearch-fixture", Plugin.DIVIDE)
                                .handle(newUpstreamsBuilder(UPSTREAM))
                                .conditionList(newConditions(Condition.ParamType.URI, Condition.Operator.EQUAL, ROUTE))
                                .build(),
                        newBindingData("elasticsearch-fixture", Plugin.DIVIDE.getAlias(), UPSTREAM),
                        newRuleBuilder("elasticsearch-fixture")
                                .handle(newDivideRuleHandle())
                                .conditionList(newConditions(Condition.ParamType.URI, Condition.Operator.EQUAL, ROUTE))
                                .build())
                .checker(notExists(ROUTE))
                .waiting(Method.GET, ROUTE, new ResponseSpecBuilder()
                        .expectStatusCode(200).expectBody("method", equalTo("GET")).build());
    }

    /**
     * Finds the access log of exactly one request, ignoring other requests and unusable documents.
     *
     * <p>The gateway may log either an absolute or an origin-form request URI, so only the raw path
     * and query are compared.</p>
     *
     * @param documents the {@code _source} documents returned by Elasticsearch
     * @param endpoint  the request path and query this test sent
     * @return the matching document, if any
     */
    static Optional<JsonNode> findRequestLog(final Iterable<JsonNode> documents, final URI endpoint) {
        for (JsonNode document : documents) {
            String uri = document.path("requestUri").textValue();
            if (Objects.isNull(uri) || uri.isBlank()) {
                continue;
            }
            try {
                URI requestUri = URI.create(uri);
                if (Objects.equals(endpoint.getRawPath(), requestUri.getRawPath())
                        && Objects.equals(endpoint.getRawQuery(), requestUri.getRawQuery())) {
                    return Optional.of(document);
                }
            } catch (IllegalArgumentException ignored) {
                // A malformed URI cannot be the request this test sent; keep scanning.
            }
        }
        return Optional.empty();
    }

    private ShenYuScenarioSpec testElasticSearchHello() {
        return ShenYuScenarioSpec.builder()
                .name("testElasticSearchHello")
                .beforeEachSpec(
                        fixtureRoute()
                                .addSelectorAndRule(
                                        newSelectorBuilder("selector", Plugin.LOGGING_ELASTIC_SEARCH)
                                                .name("1")
                                                .matchMode(MatchMode.OR)
                                                .conditionList(newConditions(Condition.ParamType.URI, Condition.Operator.EQUAL, ROUTE))
                                                .build(),
                                        newRuleBuilder("rule")
                                                .name("1")
                                                .matchMode(MatchMode.OR)
                                                .conditionList(newConditions(Condition.ParamType.URI, Condition.Operator.EQUAL, ROUTE))
                                                .build()
                                )
                                .build()
                )
                .caseSpec(
                        ShenYuCaseSpec.builder()
                                .add(request -> {
                                    String requestId = UUID.randomUUID().toString();
                                    URI endpoint = URI.create(ROUTE + "?e2e=" + requestId);
                                    // The upstream echo is environment-dependent (public httpbin or the
                                    // local fixture), so only the gateway result is asserted here; the
                                    // Elasticsearch document below proves the full request URI.
                                    request.request(Method.GET, endpoint.toString()).then()
                                            .statusCode(200).body("method", equalTo("GET"));
                                    JsonNode log = awaitRequestLog(endpoint);
                                    assertThat(log.path("requestMethod").asText(), equalTo(Method.GET.name()));
                                    assertThat(log.path("status").asInt(), equalTo(200));
                                }).build()
                )
                .afterEachSpec(ShenYuAfterEachSpec.builder().deleteWaiting(notExists(ROUTE)).build())
                .build();
    }

    /**
     * Polls Elasticsearch until the access log of the request described by {@code endpoint} appears.
     *
     * @param endpoint the request path and query this test sent
     * @return the matching access-log document
     */
    private static JsonNode awaitRequestLog(final URI endpoint) {
        return await().alias("Elasticsearch access log for " + endpoint)
                .pollInSameThread().pollInterval(Duration.ofMillis(500)).atMost(LOG_QUERY_TIMEOUT)
                .until(() -> queryRecentLogs(endpoint), Optional::isPresent)
                .orElseThrow(() -> new IllegalStateException("No Elasticsearch access log for " + endpoint));
    }

    private static Optional<JsonNode> queryRecentLogs(final URI endpoint) throws IOException, InterruptedException {
        String query = "{\"size\":200,\"sort\":[{\"timeLocal\":{\"order\":\"desc\"}}]}";
        HttpRequest request = HttpRequest.newBuilder(URI.create(ELASTICSEARCH_URL + "/" + INDEX + "/_search"))
                .header("Content-Type", "application/json")
                .timeout(Duration.ofSeconds(10))
                .POST(HttpRequest.BodyPublishers.ofString(query))
                .build();
        HttpResponse<String> response = HTTP_CLIENT.send(request, HttpResponse.BodyHandlers.ofString());
        if (response.statusCode() != 200) {
            return Optional.empty();
        }
        JsonNode hits = MAPPER.readTree(response.body()).path("hits").path("hits");
        List<JsonNode> documents = new ArrayList<>();
        hits.forEach(hit -> documents.add(hit.path("_source")));
        return findRequestLog(documents, endpoint);
    }
}
