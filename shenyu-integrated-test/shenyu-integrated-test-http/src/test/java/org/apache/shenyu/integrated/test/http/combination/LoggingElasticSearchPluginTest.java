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

package org.apache.shenyu.integrated.test.http.combination;

import co.elastic.clients.elasticsearch.ElasticsearchClient;
import co.elastic.clients.elasticsearch.core.SearchResponse;
import co.elastic.clients.json.jackson.JacksonJsonpMapper;
import co.elastic.clients.transport.ElasticsearchTransport;
import co.elastic.clients.transport.rest5_client.Rest5ClientTransport;
import co.elastic.clients.transport.rest5_client.low_level.Rest5Client;
import org.apache.hc.core5.http.HttpHost;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.enums.OperatorEnum;
import org.apache.shenyu.common.enums.ParamTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.integratedtest.common.AbstractPluginDataInit;
import org.apache.shenyu.integratedtest.common.helper.HttpHelper;
import org.apache.shenyu.plugin.logging.common.entity.ShenyuRequestLog;
import org.apache.shenyu.web.controller.LocalPluginController.RuleLocalData;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import java.io.IOException;
import java.net.URI;
import java.time.Duration;
import java.util.Collections;
import java.util.List;
import java.util.UUID;

import static org.awaitility.Awaitility.await;
import static org.hamcrest.CoreMatchers.containsString;
import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.CoreMatchers.notNullValue;
import static org.hamcrest.MatcherAssert.assertThat;

public class LoggingElasticSearchPluginTest extends AbstractPluginDataInit {

    private static final String LOGGING_ELASTIC_SEARCH_PATH = "/http/post/hi";

    private static final String LOG_INDEX = "shenyu-access-logging";

    private static final int ELASTICSEARCH_PORT = 9200;

    private static final Duration ELASTICSEARCH_TIMEOUT = Duration.ofSeconds(120);

    @BeforeAll
    public static void setup() throws IOException {
        String pluginResult = initPlugin(PluginEnum.LOGGING_ELASTIC_SEARCH.getName(),
                "{\"host\":\"shenyu-elasticsearch\",\"port\":\"" + ELASTICSEARCH_PORT + "\"}");
        assertThat(pluginResult, is("success"));
        String selectorAndRulesResult = initSelectorAndRules(PluginEnum.LOGGING_ELASTIC_SEARCH.getName(),
                "", buildSelectorConditionList(), buildRuleLocalDataList());
        assertThat(selectorAndRulesResult, is("success"));
    }

    @Test
    public void testElasticSearchPlugin() throws Exception {
        try (ElasticsearchTransport transport = new Rest5ClientTransport(
                Rest5Client.builder(new HttpHost("localhost", ELASTICSEARCH_PORT)).build(), new JacksonJsonpMapper())) {
            ElasticsearchClient client = new ElasticsearchClient(transport);
            await().atMost(ELASTICSEARCH_TIMEOUT).ignoreExceptionsInstanceOf(IOException.class).until(() -> client.ping().value());

            String marker = UUID.randomUUID().toString();
            String requestPath = LOGGING_ELASTIC_SEARCH_PATH + "?name=" + marker;
            String result = HttpHelper.INSTANCE.postGateway(requestPath, String.class);
            assertThat(result, containsString("[post method result]:hi! " + marker + "!"));

            URI expected = URI.create(requestPath);
            // The same path may already have logs from earlier requests. Wait for this request's document.
            await().pollInterval(Duration.ofMillis(500)).atMost(ELASTICSEARCH_TIMEOUT).untilAsserted(() -> {
                SearchResponse<ShenyuRequestLog> response = client.search(search -> search
                        .index(LOG_INDEX).ignoreUnavailable(true).size(1)
                        .query(query -> query.wildcard(wildcard -> wildcard.field("requestUri.keyword").value("*" + marker))),
                        ShenyuRequestLog.class);
                assertThat("No access log for " + requestPath, response.hits().hits().isEmpty(), is(false));
                ShenyuRequestLog log = response.hits().hits().get(0).source();
                assertThat(log, notNullValue());
                URI logged = URI.create(log.getRequestUri());
                assertThat(logged.getRawPath(), is(expected.getRawPath()));
                assertThat(logged.getRawQuery(), is(expected.getRawQuery()));
                assertThat(log.getPath(), is(LOGGING_ELASTIC_SEARCH_PATH));
                assertThat(log.getRequestMethod(), is("POST"));
                assertThat(log.getStatus(), is(200));
            });
        }
    }

    private static List<ConditionData> buildSelectorConditionList() {
        ConditionData conditionData = new ConditionData();
        conditionData.setParamType(ParamTypeEnum.URI.getName());
        conditionData.setOperator(OperatorEnum.STARTS_WITH.getAlias());
        conditionData.setParamValue(LOGGING_ELASTIC_SEARCH_PATH);
        return Collections.singletonList(conditionData);
    }

    private static List<RuleLocalData> buildRuleLocalDataList() {
        final RuleLocalData ruleLocalData = new RuleLocalData();
        ConditionData conditionData = new ConditionData();
        conditionData.setParamType(ParamTypeEnum.URI.getName());
        conditionData.setOperator(OperatorEnum.EQ.getAlias());
        conditionData.setParamValue(LOGGING_ELASTIC_SEARCH_PATH);
        ruleLocalData.setConditionDataList(Collections.singletonList(conditionData));
        return Collections.singletonList(ruleLocalData);
    }

    @AfterAll
    public static void clean() throws IOException {
        cleanPluginData(PluginEnum.LOGGING_ELASTIC_SEARCH.getName());
    }
}
