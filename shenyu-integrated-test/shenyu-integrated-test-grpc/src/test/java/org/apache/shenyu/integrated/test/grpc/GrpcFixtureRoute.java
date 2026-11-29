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

package org.apache.shenyu.integrated.test.grpc;

import com.google.gson.JsonArray;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.common.enums.OperatorEnum;
import org.apache.shenyu.common.enums.ParamTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.integratedtest.common.AbstractPluginDataInit;
import org.apache.shenyu.integratedtest.common.helper.HttpHelper;
import org.apache.shenyu.web.controller.LocalPluginController.RuleLocalData;

import java.io.IOException;
import java.time.Duration;
import java.util.List;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

final class GrpcFixtureRoute {

    private static final String PATH = "/grpc/echo";

    private GrpcFixtureRoute() {
    }

    static void install() throws IOException {
        ConditionData path = new ConditionData();
        path.setParamType(ParamTypeEnum.URI.getName());
        path.setOperator(OperatorEnum.EQ.getAlias());
        path.setParamValue(PATH);
        List<ConditionData> conditions = List.of(path);

        RuleLocalData rule = new RuleLocalData();
        rule.setRuleName("grpc-fixture-echo");
        rule.setMatchMode(0);
        rule.setConditionDataList(conditions);
        rule.setRuleHandler("{}");

        String upstream = "[{\"upstreamHost\":\"grpc-fixture\",\"upstreamUrl\":\"grpc-fixture:38080\","
                + "\"protocol\":\"grpc://\",\"weight\":50,\"status\":true}]";
        assertEquals("success", AbstractPluginDataInit.initSelectorAndRules(PluginEnum.GRPC.getName(), upstream, conditions, List.of(rule)));
        MetaData metadata = MetaData.builder().id("grpc-fixture-echo").appName("grpc-fixture").contextPath("/grpc")
                .path(PATH).rpcType("grpc").serviceName("echo.EchoService").methodName("echo").parameterTypes("echo.EchoRequest")
                .rpcExt("{\"timeout\":5000,\"methodType\":\"UNARY\"}").enabled(true).build();
        assertEquals("success", HttpHelper.INSTANCE.postGateway("/shenyu/meta/saveOrUpdate", metadata, String.class));
    }

    static void assertEcho() {
        JsonObject payload = new JsonObject();
        JsonObject message = new JsonObject();
        message.addProperty("message", "hello rpc");
        JsonArray messages = new JsonArray();
        messages.add(message);
        payload.add("data", messages);

        await().alias("gRPC resolver can reach the fixture")
                .atMost(Duration.ofSeconds(15)).pollInterval(Duration.ofMillis(200))
                .untilAsserted(() -> {
                    JsonElement response = HttpHelper.INSTANCE.postGateway(PATH, payload, JsonElement.class);
                    assertTrue(response.isJsonArray(), response.toString());
                    assertEquals("ReceivedHELLO", response.getAsJsonArray().get(0).getAsJsonObject().get("message").getAsString());
                });
    }
}
