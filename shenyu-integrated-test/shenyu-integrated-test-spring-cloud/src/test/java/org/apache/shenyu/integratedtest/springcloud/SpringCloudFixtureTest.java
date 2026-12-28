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

package org.apache.shenyu.integratedtest.springcloud;

import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.convert.rule.impl.DivideRuleHandle;
import org.apache.shenyu.common.dto.convert.selector.DivideUpstream;
import org.apache.shenyu.common.enums.MatchModeEnum;
import org.apache.shenyu.common.enums.OperatorEnum;
import org.apache.shenyu.common.enums.ParamTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.integratedtest.common.AbstractPluginDataInit;
import org.apache.shenyu.web.controller.LocalPluginController.RuleLocalData;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;

import java.io.IOException;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.time.Duration;
import java.util.List;
import java.util.Objects;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;

abstract class SpringCloudFixtureTest extends AbstractPluginDataInit {

    private static final String DIVIDE = PluginEnum.DIVIDE.getName();

    @BeforeAll
    static void configureFixtureRoute() throws IOException {
        final DivideUpstream upstream = registeredFixture();
        assertEquals("success", initPlugin(DIVIDE, "{}"));

        final ConditionData path = new ConditionData();
        path.setParamType(ParamTypeEnum.URI.getName());
        path.setOperator(OperatorEnum.STARTS_WITH.getAlias());
        path.setParamValue("/springcloud/");
        final List<ConditionData> conditions = List.of(path);

        final RuleLocalData rule = new RuleLocalData();
        rule.setRuleName("springcloud-fixture");
        rule.setMatchMode(MatchModeEnum.AND.getCode());
        rule.setConditionDataList(conditions);
        rule.setRuleHandler(GsonUtils.getInstance().toJson(new DivideRuleHandle()));
        final String selector = GsonUtils.getInstance().toJson(List.of(upstream));
        assertEquals("success", initSelectorAndRules(DIVIDE, selector, conditions, List.of(rule)));
    }

    @AfterAll
    static void cleanFixtureRoute() throws IOException {
        cleanPluginData(DIVIDE);
    }

    private static DivideUpstream registeredFixture() {
        final String eurekaUrl = System.getenv().getOrDefault("SHENYU_IT_EUREKA_URL", "http://localhost:8761/eureka");
        final URI applicationUri = URI.create(eurekaUrl.replaceFirst("/$", "") + "/apps/SPRINGCLOUD-TEST");
        final HttpRequest request = HttpRequest.newBuilder(applicationUri)
                .header("Accept", "application/json")
                .timeout(Duration.ofSeconds(2))
                .build();
        final HttpClient client = HttpClient.newHttpClient();
        return await().alias("Eureka UP instance at " + applicationUri)
                .atMost(Duration.ofSeconds(20)).pollInterval(Duration.ofMillis(500))
                .ignoreExceptionsInstanceOf(IOException.class)
                .until(() -> findUpstream(client.send(request, HttpResponse.BodyHandlers.ofString())), Objects::nonNull);
    }

    private static DivideUpstream findUpstream(final HttpResponse<String> response) {
        if (response.statusCode() != 200) {
            return null;
        }
        final JsonObject application = JsonParser.parseString(response.body()).getAsJsonObject().getAsJsonObject("application");
        if (Objects.isNull(application) || !application.has("instance")) {
            return null;
        }
        for (JsonElement element : application.getAsJsonArray("instance")) {
            final JsonObject instance = element.getAsJsonObject();
            if ("UP".equals(instance.get("status").getAsString())) {
                final String address = instance.get("ipAddr").getAsString();
                final int port = instance.getAsJsonObject("port").get("$").getAsInt();
                return DivideUpstream.builder().protocol("http://").upstreamHost(address)
                        .upstreamUrl(address + ":" + port).status(true).weight(1).build();
            }
        }
        return null;
    }
}
