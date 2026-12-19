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
import co.elastic.clients.elasticsearch._types.SortOrder;
import co.elastic.clients.elasticsearch.core.SearchResponse;
import co.elastic.clients.json.jackson.JacksonJsonpMapper;
import co.elastic.clients.transport.ElasticsearchTransport;
import co.elastic.clients.transport.rest_client.RestClientTransport;
import okhttp3.MediaType;
import okhttp3.OkHttpClient;
import okhttp3.Request;
import okhttp3.RequestBody;
import okhttp3.Response;
import org.apache.http.HttpHost;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.enums.OperatorEnum;
import org.apache.shenyu.common.enums.ParamTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.integrated.test.http.helper.Await;
import org.apache.shenyu.integratedtest.common.AbstractPluginDataInit;
import org.apache.shenyu.integratedtest.common.helper.HttpHelper;
import org.apache.shenyu.plugin.logging.common.entity.ShenyuRequestLog;
import org.apache.shenyu.web.controller.LocalPluginController.RuleLocalData;
import org.elasticsearch.client.RestClient;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.IOException;
import java.time.Duration;
import java.util.Collections;
import java.util.List;
import java.util.Objects;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.assertNotNull;

public class LoggingElasticSearchPluginTest extends AbstractPluginDataInit {

    private static final String LOGGING_ELASTIC_SEARCH_PATH = "/http/post/hi";

    /**
     * The number of access logs the search reads. The document of the request under test is the
     * most recent one, so a small number is enough to hold it.
     */
    private static final int ACCESS_LOG_SEARCH_SIZE = 10;

    private static RestClient restClient;

    private static ElasticsearchTransport transport;

    private static ElasticsearchClient client;

    private static final Logger LOG = LoggerFactory.getLogger(LoggingElasticSearchPluginTest.class);

    @BeforeAll
    public static void setup() throws IOException {
        String pluginResult = initPlugin(PluginEnum.LOGGING_ELASTIC_SEARCH.getName(), "{\"host\":\"shenyu-elasticsearch\", \"port\": \"9200\"}");
        assertThat(pluginResult, is("success"));
        String selectorAndRulesResult = initSelectorAndRules(PluginEnum.LOGGING_ELASTIC_SEARCH.getName(),
                "", buildSelectorConditionList(), buildRuleLocalDataList());
        assertThat(selectorAndRulesResult, is("success"));
        restClient = RestClient
                .builder(new HttpHost("localhost", 9200))
                .build();
        transport = new RestClientTransport(restClient, new JacksonJsonpMapper());
        client = new ElasticsearchClient(transport);
        OkHttpClient client = new OkHttpClient();
        // Elasticsearch starts asynchronously, and a request that reaches it too early is
        // refused instead of being served. A fixed sleep assumes a machine that is fast enough,
        // and fails on a loaded one.
        Await.untilTrue(() -> isElasticSearchReachable(client), Duration.ofSeconds(120));
        MediaType mediaType = MediaType.parse("application/json");
        RequestBody body = RequestBody.create(mediaType, "{\"number_of_replicas\":0}");
        Request request = new Request.Builder()
                .url("http://localhost:9200/_settings")
                .put(body)
                .addHeader("Content-Type", "application/json")
                .addHeader("cache-control", "no-cache")
                .build();
        Response response = client.newCall(request).execute();
        LOG.info("response {},", response.body().string());
        Request balanceRequest = new Request.Builder()
                .url("http://localhost:9200/_cluster/reroute?retry_failed=true")
                .post(null)
                .addHeader("cache-control", "no-cache")
                .build();
        Response balanceResponse = client.newCall(balanceRequest).execute();
        LOG.info("balanceResponse {},", balanceResponse.body().string());
    }

    @Test
    public void testElasticSearchPlugin() throws Exception {
        String result = HttpHelper.INSTANCE.postGateway(LOGGING_ELASTIC_SEARCH_PATH, String.class);
        assertNotNull(result);
        // The gateway writes the access log to Elasticsearch asynchronously, and Elasticsearch
        // only makes a written document visible after its own refresh interval. A fixed sleep
        // assumes a machine that is fast enough, and fails on a loaded one.
        Await.untilTrue(() -> isAccessLogVisible(), Duration.ofSeconds(120));
    }

    /**
     * Tells whether the access log of this request is visible to this client.
     *
     * <p>The index alone does not answer the question: the index exists from the first document
     * it ever held, and stays. The document of this request is what the test proves, and it
     * becomes visible only after Elasticsearch refreshed the index.</p>
     *
     * <p>A search without a query returns the ten oldest documents of the index, so the document
     * of this request would fall out of the result once the index holds more documents than that.
     * The search therefore matches on the request path and orders by the log time, so the document
     * of this request is the first one the search returns.</p>
     *
     * <p>The client raises an exception while Elasticsearch is not reachable yet, which is the
     * state the test waits for, so the exception answers the question as well.</p>
     *
     * @return true when the document of this request is visible
     */
    private boolean isAccessLogVisible() {
        try {
            final SearchResponse<ShenyuRequestLog> searchResponse = client.search(
                    a -> a.index("shenyu-access-logging")
                            .query(q -> q.match(m -> m.field("method").query(LOGGING_ELASTIC_SEARCH_PATH)))
                            .sort(s -> s.field(f -> f.field("timeLocal").order(SortOrder.Desc)))
                            .size(ACCESS_LOG_SEARCH_SIZE),
                    ShenyuRequestLog.class);
            return searchResponse.hits().hits().stream()
                    .map(hit -> hit.source())
                    .filter(Objects::nonNull)
                    .anyMatch(log -> LOGGING_ELASTIC_SEARCH_PATH.equals(log.getMethod()));
        } catch (IOException | RuntimeException e) {
            LOG.info("The access log is not visible yet: {}", e.getMessage());
            return false;
        }
    }

    /**
     * Tells whether Elasticsearch is reachable.
     *
     * <p>A request that reaches Elasticsearch before it started is refused, which is the state
     * the test waits for, so the exception answers the question as well.</p>
     *
     * @param client the client to reach Elasticsearch with
     * @return true when Elasticsearch answered
     */
    private static boolean isElasticSearchReachable(final OkHttpClient client) {
        final Request request = new Request.Builder()
                .url("http://localhost:9200/_cat/health?v")
                .build();
        try (Response response = client.newCall(request).execute()) {
            return response.isSuccessful();
        } catch (IOException e) {
            LOG.info("Elasticsearch is not reachable yet: {}", e.getMessage());
            return false;
        }
    }

    private static List<ConditionData> buildSelectorConditionList() {
        ConditionData conditionData = new ConditionData();
        conditionData.setParamType(ParamTypeEnum.URI.getName());
        conditionData.setOperator(OperatorEnum.STARTS_WITH.getAlias());
        conditionData.setParamValue("/http/post/hi");
        return Collections.singletonList(conditionData);
    }

    private static List<RuleLocalData> buildRuleLocalDataList() {
        final RuleLocalData ruleLocalData = new RuleLocalData();
        ConditionData conditionData = new ConditionData();
        conditionData.setParamType(ParamTypeEnum.URI.getName());
        conditionData.setOperator(OperatorEnum.EQ.getAlias());
        conditionData.setParamValue("/http/post/hi");
        ruleLocalData.setConditionDataList(Collections.singletonList(conditionData));
        return Collections.singletonList(ruleLocalData);
    }

    @AfterAll
    public static void clean() throws IOException {
        restClient.close();
        transport.close();
        cleanPluginData(PluginEnum.LOGGING_ELASTIC_SEARCH.getName());
    }
}
