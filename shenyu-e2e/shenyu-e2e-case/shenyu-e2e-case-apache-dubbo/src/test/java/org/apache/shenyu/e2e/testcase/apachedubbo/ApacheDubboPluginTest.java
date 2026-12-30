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

package org.apache.shenyu.e2e.testcase.apachedubbo;

import org.apache.shenyu.e2e.client.WaitDataSync;
import org.apache.shenyu.e2e.client.admin.AdminClient;
import org.apache.shenyu.e2e.client.gateway.GatewayClient;
import org.apache.shenyu.e2e.constant.Constants;
import org.apache.shenyu.e2e.engine.annotation.ShenYuScenario;
import org.apache.shenyu.e2e.engine.annotation.ShenYuTest;
import org.apache.shenyu.e2e.engine.scenario.function.ConfigSyncHelper;
import org.apache.shenyu.e2e.engine.scenario.specification.CaseSpec;
import org.apache.shenyu.e2e.enums.ServiceTypeEnum;
import org.apache.shenyu.e2e.model.Plugin;
import org.apache.shenyu.e2e.model.data.Condition;
import org.apache.shenyu.e2e.model.data.MetaData;
import org.apache.shenyu.e2e.model.handle.DubboRuleHandle;
import org.junit.jupiter.api.BeforeEach;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.time.Duration;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import static org.apache.shenyu.e2e.template.ResourceDataTemplate.newConditions;
import static org.apache.shenyu.e2e.template.ResourceDataTemplate.newRuleBuilder;
import static org.apache.shenyu.e2e.template.ResourceDataTemplate.newSelectorBuilder;
import static org.awaitility.Awaitility.await;
import static org.hamcrest.Matchers.equalTo;

@ShenYuTest(environments = {
        @ShenYuTest.Environment(
                serviceName = "shenyu-e2e-admin",
                service = @ShenYuTest.ServiceConfigure(moduleName = "shenyu-e2e",
                        baseUrl = "http://localhost:31095",
                        type = ServiceTypeEnum.SHENYU_ADMIN,
                        parameters = {
                                @ShenYuTest.Parameter(key = "username", value = "admin"),
                                @ShenYuTest.Parameter(key = "password", value = "123456")
                        }
                )
        ),
        @ShenYuTest.Environment(
                serviceName = "shenyu-e2e-gateway",
                service = @ShenYuTest.ServiceConfigure(moduleName = "shenyu-e2e",
                        baseUrl = "http://localhost:31195",
                        type = ServiceTypeEnum.SHENYU_GATEWAY
                )
        )
})
public class ApacheDubboPluginTest {
    
    private static final Logger LOG = LoggerFactory.getLogger(ApacheDubboPluginTest.class);
    
    @BeforeEach
    public void setup(final AdminClient adminClient, final GatewayClient gatewayClient) throws Exception {
        adminClient.login();
        LOG.info("start dubbo plugin");
        Map<String, String> reqBody = new HashMap<>();
        reqBody.put("pluginId", "6");
        reqBody.put("name", "dubbo");
        reqBody.put("enabled", "true");
        reqBody.put("role", "Proxy");
        reqBody.put("sort", "310");
        reqBody.put("namespaceId", Constants.SYS_DEFAULT_NAMESPACE_NAMESPACE_ID);
        reqBody.put("config", "{\"corethreads\":\"0\",\"multiSelectorHandle\":\"1\",\"queues\":\"0\","
                + "\"threadpool\":\"shared\",\"threads\":2147483647,\"register\":\"zookeeper://shenyu-zookeeper:2181\"}");
        adminClient.changePluginStatus("1801816010882822184", reqBody);
        WaitDataSync.waitGatewayPluginUse(gatewayClient, "org.apache.shenyu.plugin.apache.dubbo.ApacheDubboPlugin");
        createFixtureRoute(adminClient, gatewayClient);
        LOG.info("start dubbo plugin success!");
    }

    private void createFixtureRoute(final AdminClient admin, final GatewayClient gateway) {
        final String name = "dubbo-fixture";
        final String path = "/dubbo/findAll";
        final var conditions = newConditions(Condition.ParamType.URI, Condition.Operator.EQUAL, path);
        final var selector = admin.create(newSelectorBuilder(name, Plugin.DUBBO).conditionList(conditions).build());
        final var rule = newRuleBuilder(name).conditionList(conditions)
                .handle(DubboRuleHandle.builder().loadBalance("random").timeout(3000).retries(0).build()).build();
        rule.setSelectorId(selector.getId());
        final String ruleId = admin.create(rule).getId();
        admin.createMetaData(MetaData.builder().appName("test-dubbo-service").contextPath("/dubbo").path(path).rpcType("dubbo")
                .serviceName("org.apache.shenyu.examples.dubbo.api.service.DubboTestService").methodName("findAll")
                .rpcExt("{\"protocol\":\"dubbo\",\"version\":\"v0.0.2\",\"timeout\":10000,\"retries\":0}").enabled(true).build());
        ConfigSyncHelper.awaitCreated(gateway, List.of(selector.getId()), List.of(ruleId));
        await().alias("Dubbo fixture discovered via ZooKeeper").atMost(Duration.ofSeconds(60))
                .untilAsserted(() -> gateway.getHttpRequesterSupplier().get().get(path).then()
                        .statusCode(200).body("name", equalTo("hello world shenyu Apache, findAll")));
    }
    
    @ShenYuScenario(provider = ApacheDubboPluginCases.class)
    void testDubbo(final GatewayClient gateway, final CaseSpec spec) {
        spec.getVerifiers().forEach(verifier -> verifier.verify(gateway.getHttpRequesterSupplier().get()));
    }
}

